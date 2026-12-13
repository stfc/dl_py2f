#  Copyright (C) 2025 The authors of DL_PY2F
#
#  This file is part of DL_PY2F.
#
#  DL_PY2F is free software: you can redistribute it and/or modify
#  it under the terms of the GNU Lesser General Public License as
#  published by the Free Software Foundation, either version 3 of the
#  License, or (at your option) any later version.
#
#  DL_PY2F is distributed in the hope that it will be useful,
#  but WITHOUT ANY WARRANTY; without even the implied warranty of
#  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
#  GNU Lesser General Public License for more details.
#
#  You should have received a copy of the GNU Lesser General Public
#  License along with DL_PY2F. If not, see
#  <https://www.gnu.org/licenses/>.
# you.lu@stfc.ac.uk
__email__ = 'you.lu@stfc.ac.uk'
__author__ = f'You Lu <{__email__}>'
import gzip, os, re, struct, sys, utils
from importlib.resources import files
from ctypes    import addressof, CDLL, memset, RTLD_GLOBAL, sizeof
from ctypes    import c_bool, c_char_p, c_double, c_float, c_int, c_long, c_void_p, POINTER, Structure
from ctypes    import c_byte, c_char, c_short, c_size_t, c_uint, c_ubyte, c_ulong, c_void_p, c_wchar
from _ctypes   import _SimpleCData
from numpy     import array, char, copyto, dtype, empty, full, generic, iinfo, ndarray, ndindex, float16
from math      import ceil, prod
from itertools import product
from inspect   import stack
from os        import path, sep, walk
from weakref   import WeakValueDictionary
from time      import time
from .         import libpath
from .utils    import colours as _clr
_accessor_cache = {}
_DL_CACHE = WeakValueDictionary()
_GNU_DESC_SPEC  = { 'esize_pos'    : 2,
                    'dim_start'    : 6,
                    'dim_stride'   : 3,
                    'lb_off'       : 0,
                    'stride_off'   : -1,
                    'span_pos'     : 4,
                    'nread_base'   : 5,
                    'nread_per_dim': 3,
                    'shape_fn'     : lambda d, s, dd, k: d[s+k*dd+1] - d[s+k*dd] + 1 }
_LLVM_DESC_SPEC = { 'esize_pos'    : 1,
                    'dim_start'    : 3,
                    'dim_stride'   : 3,
                    'lb_off'       : 0,
                    'stride_off'   : 2,
                    'nread_base'   : 3,
                    'nread_per_dim': 3,
                    'shape_fn'     : lambda d, s, dd, k: d[s+k*dd+1] }
_INTEL_DESC_SPEC= { 'esize_pos'    : 1,
                    'ndims_pos'    : 4,
                    'dim_start'    : 6,
                    'dim_stride'   : 3,
                    'lb_off'       : 2,
                    'stride_off'   : 1,
                    'nread_base'   : 6,
                    'nread_per_dim': 3,
                    'shape_fn'     : lambda d, s, dd, k: d[s+k*dd] }
_NV_DESC_SPEC   = { 'lbase_pos'    : 9,
                    'dim_start'    : 12,
                    'dim_stride'   : 6,
                    'lb_off'       : 0,
                    'stride_off'   : 4,
                    'span_pos'     : 5,
                    'nread_base'   : 12,
                    'nread_per_dim': 6,
                    'shape_fn'     : lambda d, s, dd, k: d[s+k*dd+1] }
class c_complex8(Structure):
    _fields_ = [('re', c_double), ('im', c_double)]
    @property
    def value(self):
        return complex(self.re, self.im)
class c_complex4(Structure):
    _fields_ = [('re', c_float), ('im', c_float)]
    @property
    def value(self):
        return complex(self.re, self.im)
selectcases = { float      : c_double,
                c_double   : c_double,
                c_float    : c_float,
                int        : c_int,
                c_int      : c_int,
                c_long     : c_long,
                str        : c_char_p,
               'CHARACTER1': c_char_p,
               'COMPLEX4'  : c_complex4,
               'COMPLEX8'  : c_complex8,
               'INTEGER1'  : c_byte,
               'INTEGER2'  : c_short,
               'INTEGER4'  : c_int,
               'INTEGER8'  : c_long,
               'REAL4'     : c_float,
               'REAL8'     : c_double,
               'LOGICAL1'  : c_bool,
               'LOGICAL2'  : c_bool,
               'LOGICAL4'  : c_bool,
               'LOGICAL8'  : c_bool,
              }
truevalues = { 'gnu'  :  1,
               'llvm' :  1,
               'intel': -1,
               'nv'   : -1,
             }
typestrs = { c_double  : 'f8',
             c_float   : 'f4',
             c_long    : 'i8',
             c_int     : 'i4',
             c_complex4: 'c8',
             c_complex8: 'c16',
           }
def getTypestr(entry):
    if entry.get('_is_char'):
        return f'S{entry["_length"]}'
    return typestrs.get(entry['_type']) or f'i{entry["_nbytes"]}'
def getElement(entity, index, lbound, name):
    if len(index) != len(lbound) or any(not 0 <= i-l < n for i, l, n in zip(index, lbound, entity.shape[::-1])):
        raise RuntimeError(f' >>> DL_PY2F ERROR: Index {index} of "{name}" is out of bounds.')
    element = entity[tuple(i-l for i, l in zip(index, lbound))[::-1]]
    return element.item() if isinstance(element, generic) else element
class _DL_AttributeError(RuntimeError, AttributeError):
    pass
class _DL_DT_Scalar:
    __slots__ = ('_parent', '_meta')
    def __init__(self, parent, meta):
        self._parent = parent
        self._meta   = meta
    def instantiate(self):
        addr        = self._parent.__address__ + self._meta['_offset']
        typename    = self._meta['_typename']
        dict_dt     = self._parent._derived_types[typename]
        caller_base = (self._parent._caller + '%' + self._meta['_name'] if self._parent._caller else self._meta['_name'])
        inst = DL_DT(addr,
                     dict_dt,
                     self._parent._derived_types,
                     caller=caller_base,
                     caller_type=typename,
                     return_ctype=self._parent._return_ctype,
                     debug=self._parent._debug,
                     is_const=self._parent._is_const)
        setattr(inst, '_derived_type', typename)
        return inst
class _DL_DT_Pointer:
    __slots__ = ('_parent', '_meta')
    def __init__(self, parent, meta):
        self._parent = parent
        self._meta   = meta
    def instantiate(self):
        offset   = self._meta['_offset']
        typename = self._meta['_typename']
        dict_dt  = self._parent._derived_types[typename]
        addr = c_ulong.from_address(self._parent.__address__ + offset).value
        if addr == 0:
            return
        if self._parent.lib_dl_py2f.associated(c_ulong(addr)):
            return
        caller      = self._parent._caller
        name_member = self._meta['_name']
        caller_base = (caller + '%' + name_member) if caller else name_member
        is_linked_list = False
        if caller:
            base = caller.split('%')[-1].split('(')[0]
            is_linked_list = (base == name_member)
            if is_linked_list and self._parent._debug:
                print(f' >>> NB: {_clr._bE}{caller_base}{_clr.CLR_} is a {_clr._bW}scalar linked list!{_clr.CLR_}')
        if self._parent.lib_dl_py2f.associated(c_ulong(addr)):
            if self._parent._debug:
                print(f' >>> WARNING: {_clr._R}{caller_base}{_clr.CLR_} at {_clr._uW}{hex(addr)}{_clr.CLR_} is likely to be a wild pointer!')
            return
        inst = DL_DT(addr,
                    dict_dt,
                    self._parent._derived_types,
                    caller=caller_base,
                    caller_type=typename,
                    return_ctype=self._parent._return_ctype,
                    debug=self._parent._debug,
                    is_const=self._parent._is_const)
        setattr(inst, '_derived_type', typename)
        if getattr(inst, '_return_immediately', False):
            if is_linked_list:
                self._parent._return_immediately = True
            else:
                if self._parent._debug:
                    print(f' >>> WARNING: {_clr._R}{caller_base}{_clr.CLR_} is likely to be an unassociated pointer to a linked list! (type: {_clr._Y}{typename}{_clr.CLR_})')
            return inst
        return inst
class _DL_DT_Array:
    __slots__ = ('_parent', '_meta', '_shape', '_typename', '_array')
    def __init__(self, parent, meta):
        self._parent   = parent
        self._meta     = meta
        self._shape    = tuple(meta['_shape'][::-1])
        self._typename = meta['_typename']
        self._array = None
    def __getitem__(self, ind):
        if not isinstance(ind, tuple):
            ind = (ind,)
        dims = self._shape
        if len(ind) != len(dims)    \
        or any(isinstance(x, slice) \
               or x is Ellipsis     \
               or x is None         \
               for x in ind):
            return _DL_DT_ArrayView(self, ind)
        norm = []
        for i, dim in zip(ind, dims):
            if isinstance(i, int):
                if i < 0:
                    i = dim + i
                if i < 0 or i >= dim:
                    raise IndexError(f'Index {i} out of bounds for dimension size {dim}')
            norm.append(i)
        ind = tuple(norm)
        return self.__getitem_int__(ind)
    def __getitem_int__(self, ind):
        if not isinstance(ind, tuple):
            ind = (ind,)
        dims = self._shape
        if len(ind) != len(dims):
            raise IndexError(f'Index {ind} has {len(ind)} dims, but array has {len(dims)} dims')
        norm = []
        for i, dim in zip(ind, dims):
            if isinstance(i, int):
                if i < 0:
                    i = dim + i
                if i < 0 or i >= dim:
                    raise IndexError(f'Index {i} out of bounds for dimension size {dim}')
            norm.append(i)
        ind = tuple(norm)
        flat = ind[0]
        for i, d in zip(ind[1:], dims[1:]):
            flat = flat*d + i
        offset     = self._meta['_offset']
        size_chunk = self._meta['_size_chunk']
        if self._meta['_kind'] == 'array_deferred':
            base, _, shape, ldesc = DL_DT._read_deferred(self._parent.__address__ + offset, self._parent._desc_spec, self._meta['_ndims'])
            if base == 0 or tuple(shape[::-1]) != dims:
                raise RuntimeError(f' >>> DL_PY2F ERROR: Deferred array "{self._meta["_name"]}" has been deallocated or reallocated since it was read.')
        else:
            base = self._parent.__address__ + offset
        addr = base + (sum(i*s for i, s in zip(ind[::-1], ldesc[8::3])) if self._meta['_kind'] == 'array_deferred' else flat*size_chunk)
        dict_dt = self._parent._derived_types[self._typename]
        base_name = self._meta['_name']
        if self._parent._caller:
            caller_base = self._parent._caller + '%' + base_name
        else:
            caller_base = base_name
        if self._parent._debug:
            caller = caller_base + '(' + ','.join(str(i+1) for i in ind[::-1]) + ')'
        else:
            caller = caller_base
        inst = DL_DT(addr,
                    dict_dt,
                    self._parent._derived_types,
                    caller=caller,
                    caller_type=self._typename,
                    return_ctype=self._parent._return_ctype,
                    debug=self._parent._debug,
                    is_const=self._parent._is_const)
        setattr(inst, '_derived_type', self._typename)
        return inst
    def __iter__(self):
        for i in range(len(self)):
            yield self[i]
    def __len__(self):
        return self._shape[0] if self._shape[0] else 0
    @property
    def __array__(self):
        if self._array is not None:
            return self._array
        abuff = empty(self._shape, dtype=object)
        for ind in ndindex(*self._shape):
            abuff[ind] = self[ind]
        self._array = abuff
        return abuff
    @property
    def __shape__(self):
        return self._shape
    @property
    def size(self):
        n = 1
        for d in self._shape:
            n *= d
        return n
    @property
    def shape(self):
        return self._shape
    @property
    def ndim(self):
        return len(self._shape)
    @property
    def dtype(self):
        return dtype(object)
    @property
    def T(self):
        return self.__array__.T
class _DL_DT_ArrayView:
    __slots__ = ('_parent', '_meta', '_slices', '_shape', '_is_scalar')
    def __init__(self, parent, slices):
        self._parent = parent
        self._meta   = parent._meta
        self._slices = self._normalise_slices(slices, parent._shape)
        shape = []
        shape_parent = parent._shape
        i_parent = 0
        for slc in self._slices:
            if slc is None:
                shape.append(1)
            elif isinstance(slc, slice):
                dim = shape_parent[i_parent]
                start, stop, step = slc.indices(dim)
                if step == 0:
                    raise ValueError("Slice step cannot be zero")
                length = max(0, ceil((stop-start)/step))
                shape.append(length)
                i_parent += 1
            elif isinstance(slc, int):
                i_parent += 1
            else:
                raise TypeError(f"Unsupported index type {type(slc)}")
        self._shape = tuple(shape)
        if len(self._shape) == 0:
            self._is_scalar = True
        elif len(self._shape) == 1 and self._shape[0] == 1:
            self._is_scalar = True
        else:
            self._is_scalar = False
    def _normalise_slices(self, slices, shape):
        ndims_parent = len(shape)
        if Ellipsis in slices:
            ind   = slices.index(Ellipsis)
            left  = slices[:ind]
            right = slices[ind+1:]
            def _consumes_dim(s):
                return s is not None and s is not Ellipsis
            used = sum(1 for s in left+right if _consumes_dim(s))
            missing = ndims_parent - used
            slices = left + (slice(None),)*missing + right
        if len(slices) < len(shape):
            slices = slices + (slice(None),) * (len(shape)-len(slices))
        norm = []
        i_parent = 0
        for slc in slices:
            if slc is None:
                norm.append(None)
                continue
            if i_parent >= ndims_parent:
                raise IndexError("Too many indices for array")
            dim = shape[i_parent]
            if isinstance(slc, int):
                if slc < 0:
                    slc = dim + slc
                if slc < 0 or slc >= dim:
                    raise IndexError(f'Index {slc} out of bounds for dimension size {dim}')
                norm.append(slc)
                i_parent += 1
            elif isinstance(slc, slice):
                norm.append(slc)
                i_parent += 1
            else:
                raise TypeError(f"Unsupported index type {type(slc)}")
        while i_parent < ndims_parent:
            norm.append(slice(None))
            i_parent += 1
        return tuple(norm)
    def __getattr__(self, attr):
        if attr.startswith('_'):
            return super().__getattribute__(attr)
        lbuff = [ getattr(self.__getitem_int__(ind), attr) for ind in ndindex(*self._shape) ]
        if self._is_scalar:
            return lbuff[0]
        abuff = array(lbuff)
        abuff = abuff.reshape(self._shape + abuff.shape[1:])
        abuff.flags.writeable = False
        return abuff
    def __setattr__(self, attr, value):
        if attr in [ '_parent', '_meta', '_slices', '_shape' ,'_is_scalar' ]:
            return object.__setattr__(self, attr, value)
        for ind in ndindex(*self._shape):
            setattr(self.__getitem_int__(ind), attr, value)
    def __getitem__(self, ind):
        if isinstance(ind, tuple):
            norm = []
            for i, dim in zip(ind, self._shape):
                if isinstance(i, int) and i < 0:
                    i = dim + i
                if isinstance(i, int) and (i < 0 or i >= dim):
                    raise IndexError(f'Index {i} out of bounds for dimension size {dim}')
                norm.append(i)
            ind = tuple(norm)
            return _DL_DT_ArrayView(self, ind)
        if isinstance(ind, slice):
            return _DL_DT_ArrayView(self, (ind,))
        if isinstance(ind, int):
            if ind < 0:
                ind = self._shape[0] + ind
            if ind < 0 or ind >= self._shape[0]:
                raise IndexError(f'Index {ind} out of bounds for dimension size {self._shape[0]}')
        return self.__getitem_int__(ind)
    def __getitem_int__(self, ind):
        if isinstance(ind, int):
            if ind < 0:
                ind = self._shape[0] + ind
            if ind < 0 or ind >= self._shape[0]:
                raise IndexError(f'Index {ind} out of bounds for dimension size {self._shape[0]}')
        parent = self._parent
        shape_parent = parent._shape
        i_parent = 0
        indices = []
        inds = iter(ind if isinstance(ind, tuple) else (ind,))
        for slc in self._slices:
            if slc is None:
                next(inds, 0)
                continue
            dim = shape_parent[i_parent]
            if isinstance(slc, slice):
                start, stop, step = slc.indices(dim)
                indices.append(start + next(inds, 0)*step)
                i_parent += 1
            elif isinstance(slc, int):
                indices.append(slc)
                i_parent += 1
            else:
                raise TypeError(f"Unsupported slice type {type(slc)}")
        return parent.__getitem_int__(tuple(indices))
    def __iter__(self):
        for i in range(len(self)):
            yield self[i]
    def __len__(self):
        return self._shape[0] if self._shape[0] else 0
    @property
    def __array__(self):
        abuff = empty(self._shape, dtype=object)
        for ind in ndindex(*self._shape):
            abuff[ind] = self[ind]
        return abuff
    @property
    def __shape__(self):
        return self._shape
    @property
    def size(self):
        n = 1
        for d in self._shape:
            n *= d
        return n
    @property
    def shape(self):
        return self._shape
    @property
    def ndim(self):
        return len(self._shape)
    @property
    def dtype(self):
        return dtype(object)
    @property
    def T(self):
        return self.__array__.T
class DL_DT(_SimpleCData):
    _type_ = 'O'
    class _wrapper():
        __slots__ = ('__array_interface__',)
    def __new__(cls,
                address      :int,
                dict_dt      :dict,
                derived_types:dict,
                caller       :str  = '',
                caller_type  :str  = '',
                return_ctype :bool = False,
                debug        :bool = False,
                is_const     :bool = False):
        key = (address, id(dict_dt), return_ctype, is_const)
        obj = _DL_CACHE.get(key)
        if obj is not None:
            return obj
        inst = _SimpleCData.__new__(type(cls.__name__, (cls,), {}))
        _DL_CACHE[key] = inst
        return inst
    def __repr__(self):
        return f'<dl_f2py.DL_DT object at {self.__address__}>'
    @property
    def value(self):
        return self.__dict__['value'] if 'value' in self.__dict__ else self.__getattr__('value')
    @property
    def lib_dl_py2f(self):
        try:
            return self._lib_dl_py2f
        except:
            self._lib_dl_py2f = utils.modutils.getLinkedLib('dl_py2f', files(__package__), is_linked=True) \
                             or utils.modutils.getLinkedLib('dl_py2f', libpath.libpath, is_linked=True)
            return self._lib_dl_py2f
    @staticmethod
    def _read_deferred(addr, spec, ndims):
        ndims_pos = spec.get('ndims_pos')
        if ndims_pos is not None:
            _peek = max(ndims_pos + 1, spec['nread_base'])
            _desc_peek = [c_long.from_address(addr + i*8).value for i in range(_peek)]
            if _desc_peek[0]:
                ndims = _desc_peek[ndims_pos]
        nread = spec['nread_base'] + ndims * spec['nread_per_dim']
        desc = [c_long.from_address(addr + i*8).value for i in range(nread)]
        if not desc[0]:
            return 0, 0, (), []
        base  = desc[0]
        esize = desc[spec['esize_pos']] if 'esize_pos' in spec else 0
        ds    = spec['dim_start']
        dd    = spec['dim_stride']
        shape_fn = spec['shape_fn']
        shape = tuple(shape_fn(desc, ds, dd, k) for k in range(ndims))
        lbuff = [base, 0, esize, 0, 0, 0]
        lb_off = spec.get('lb_off', 0)
        for k in range(ndims):
            lb = desc[ds + k*dd + lb_off]
            lbuff.extend([lb, lb + shape[k] - 1, desc[ds + k*dd + spec['stride_off']]*(desc[spec['span_pos']] if 'span_pos' in spec else 1)])
        if 'lbase_pos' in spec:
            base += (desc[spec['lbase_pos']] - 1)*desc[spec['span_pos']] + sum(l*s for l, s in zip(lbuff[6::3], lbuff[8::3]))
        return base, esize, shape, lbuff
    def __init__(self,
                 address      :int,
                 dict_dt      :dict,
                 derived_types:dict,
                 caller       :str  = '',
                 caller_type  :str  = '',
                 return_ctype :bool = False,
                 debug        :bool = False,
                 is_const     :bool = False):
        if type(dict_dt) is not dict or not dict_dt.get('_is_derived', False):
            raise RuntimeError(' >>> DL_PY2F ERROR: Argument dict_dt must be a dict containing information of data structure of a Fortran derived type.')
        self.__dict__.clear()
        self._dict_dt       = dict_dt
        self._derived_types = derived_types
        self._desc_spec     = dict_dt.get('_desc_spec', _GNU_DESC_SPEC)
        self._caller        = caller
        self._return_ctype  = return_ctype
        self._debug         = debug
        self._is_const      = is_const
        self._children      = {} 
        setattr(self, '__address__', address)
        icount = 0
        for k, v in dict_dt.items():
            if not isinstance(v, dict) or '_offset' not in v:
                continue
            icount += 1
            if '_ndims' in v:
                if v.get('_is_derived', False):
                    if v.get('_is_deferred', False):
                        offset = v['_offset']
                        ndims = v['_ndims']
                        address, _es, shape, lbuff = self._read_deferred(self.__address__+offset, self._desc_spec, ndims)
                        if not lbuff or not lbuff[0] or any(x < 0 for x in shape):
                            self.__dict__[k] = None
                            continue
                        _is_allocated = True
                        if 'esize_pos' in self._desc_spec and lbuff[2] != v['_size_chunk']:
                            _is_allocated = False
                            if debug:
                                print(f'{_clr._bR}\n >>> WARNING: = In {_clr.CLR_}{_clr._bY}{caller}{_clr.CLR_}{_clr._bR}, there may be something wrong with derived-type array {_clr._bY}{k}{_clr.CLR_}{_clr._bR}!{_clr.CLR_}')
                                print(f'{_clr._bR}              Shape: {shape}{_clr.CLR_}')
                            self.__dict__[k] = None
                            continue
                        if not _is_allocated:
                            shape = ()
                        dims = [ range(x) for x in shape[::-1] ]
                        indices = list(product(*dims))
                        indices.reverse()
                        is_linked_list = caller.split('%')[-1].split('(')[0] == k
                        is_allocated = True
                        if is_linked_list:
                            if debug:
                                print(f' >>> NB: {_clr._bE}{caller}%{k}{_clr.CLR_} is an {_clr._bW}array of linked list of a deferred shape{_clr.CLR_}! (type: {_clr._W_i}{v["_type"]}{_clr.CLR_})!')
                            for i, _ in enumerate(indices):
                                addr_base = address + (len(indices)-i-1)*v['_size_chunk']
                                llbuff = [ c_long.from_address(addr_base).value for i in range(5+ndims*3) ]
                                if llbuff[2] != v['_size_chunk']:
                                    is_allocated = False
                                    break
                                for j, ind in enumerate(indices):
                                    addr = addr_base + (len(indices)-j-1)*v['_size_chunk']
                                    llbuff = [ c_long.from_address(addr).value for i in range(5+ndims*3) ]
                                    if llbuff[2] != v['_size_chunk']:
                                        is_allocated = False
                                        break
                                if not is_allocated:
                                    break
                        if not is_allocated:
                              if debug:
                                  print(f' >>> NB: {_clr._bW}{caller+"%"+k}{_clr.CLR_} is {_clr._R_i}NOT ALLOCATED!{_clr.CLR_}')
                              value = None
                              continue
                        self._children[k] = { '_kind'      : 'array_deferred',
                                              '_name'      :  k,
                                              '_meta'      :  v,
                                              '_typename'  :  v['_type'],
                                              '_offset'    :  v['_offset'],
                                              '_shape'     :  shape,
                                              '_strides'   :  lbuff[8::3],
                                              '_lbound'    :  lbuff[6::3],
                                              '_size_chunk':  v.get('_size_chunk'),
                                              '_dim'       :  v.get('_dim'),
                                              '_ndims'     :  v.get('_ndims', 0),
                                              '_is_pointer':  v.get('_is_pointer', False)}
                        continue
                    else:
                        shape = tuple(v['_dim']) 
                        self._children[k] = { '_kind'      : 'array_fixed',
                                              '_name'      :  k,
                                              '_meta'      :  v,
                                              '_typename'  :  v['_type'],
                                              '_offset'    :  v['_offset'],
                                              '_shape'     :  shape,
                                              '_size_chunk':  v.get('_size_chunk'),
                                              '_ndims'     :  v.get('_ndims', 0),
                                              '_is_pointer':  v.get('_is_pointer', False)}
                        continue
                else:
                    if v.get('_is_deferred', False):
                        offset = v['_offset']
                        ndims = v['_ndims']
                        address, _es, shape, lbuff = self._read_deferred(self.__address__+offset, self._desc_spec, ndims)
                        if not lbuff or not lbuff[0] or any(x < 0 for x in shape):
                            self.__dict__[k] = None
                            continue
                        typestr = getTypestr(v)
                        if 'esize_pos' in self._desc_spec and lbuff[2] != dtype(typestr).itemsize:
                            _is_allocated = False
                            if debug:
                                print(f'{_clr._bR}\n >>> WARNING: In {_clr.CLR_}{_clr._bY}{caller}{_clr.CLR_}{_clr._bR}, there may be something wrong with {v["_type"].__name__} array {_clr.CLR_}{_clr._bY}{k}!{_clr.CLR_}')
                                print(f'              Size is {_clr._bR}{lbuff[2]}{_clr.CLR_} which is supposed to be {_clr._bG}{dtype(typestr).itemsize}{_clr.CLR_}')
                            self.__dict__[k] = None
                            continue
                        abuff = self._wrapper()
                        readonly = is_const or any(s != dtype(typestr).itemsize*prod(shape[:i]) and shape[i] > 1 for i, s in enumerate(lbuff[8::3]))
                        abuff.__array_interface__ = {'shape':shape[::-1], 'strides':tuple(lbuff[8::3][::-1]), 'data':(address, readonly), 'typestr': f'<{typestr}'}
                        try:
                            aview = array(abuff, copy=False)
                            self.__dict__[k] = aview
                        except:
                            continue
                    else:
                        try:
                            abuff = self._wrapper()
                            abuff.__array_interface__ = {'shape':v['_dim'][::-1], 'data':(self.__address__+v['_offset'], is_const), 'typestr': f'<{getTypestr(v)}'}
                            aview = array(abuff, copy=False)
                            self.__dict__[k] = aview
                        except:
                            continue
            else:
                if v['_type'] in derived_types:
                    if v.get('_is_pointer', False):
                        is_linked_list = caller.split('%')[-1].split('(')[0] == k
                        if is_linked_list and debug:
                            print(f' >>> NB: {_clr._bE}{caller}%{k}{_clr.CLR_} is a {_clr._bW}scalar linked list!{_clr.CLR_}')
                        address = c_ulong.from_address(self.__address__+v['_offset']).value
                        if address:
                            if self.lib_dl_py2f.associated(c_ulong(address)):
                                if debug:
                                    print(f' >>> WARNING: {_clr._R}{caller}%{_clr.CLR_}{_clr._bR}{k}{_clr.CLR_} at ({_clr._uW}{hex(address)}{_clr.CLR_}) might be a wild pointer!')
                                value = None
                                self.__dict__[k] = value
                                continue
                            else:
                                try:
                                    self._children[k] = { '_kind'      : 'pointer',
                                                          '_name'      :  k,
                                                          '_meta'      :  v,
                                                          '_typename'  :  v['_type'],
                                                          '_offset'    :  v['_offset'],
                                                          '_size_chunk':  v.get('_size_chunk'),
                                                          '_dim'       :  v.get('_dim'),
                                                          '_ndims'     :  v.get('_ndims', 0),
                                                          '_is_pointer':  v.get('_is_pointer', False)}
                                    continue
                                except RecursionError:
                                    value = None
                                    self._return_immediately = True
                                    return
                        else:
                            value = None
                            self.__dict__[k] = value
                    else:
                        self._children[k] = { '_kind'      : 'scalar',
                                              '_name'      :  k,
                                              '_meta'      :  v,
                                              '_typename'  :  v['_type'],
                                              '_offset'    :  v['_offset'],
                                              '_size_chunk':  v.get('_size_chunk'),
                                              '_dim'       :  v.get('_dim'),
                                              '_ndims'     :  v.get('_ndims', 0),
                                              '_is_pointer':  v.get('_is_pointer', False)}
                        continue
                    self.__dict__[k] = value
                else:
                    if v.get('_is_char', False):
                        if v.get('_is_deferred_char', False) or v.get('_is_deferred', False) and not v.get('_is_pointer', False):
                            sbuff_getter = sbuff_setter = f"raise RuntimeError(f' >>> DL_PY2F ERROR: Deferred-length character \"{k}\" of {{self}} is not supported.')"
                            setter_args  = f'self._DL_DT_{k}'
                        else:
                            setattr(self, f'_DL_DT_CA_{k}', self.__address__+v['_offset'])
                            setattr(self, f'_DL_DT_CL_{k}', v['_length'])
                            sbuff_getter = f'return self._getStr(self._DL_DT_CA_{k}, self._DL_DT_CL_{k}, is_pointer={v.get("_is_pointer", False)}, debug={debug})'
                            sbuff_setter = f'self._setStr(self._DL_DT_CA_{k}, self._DL_DT_CL_{k}, value, is_pointer={v.get("_is_pointer", False)}, debug={debug}); return 0'
                            setter_args = f'{self.__address__+v["_offset"]}, {v["_length"]}'
                    else:
                        if v.get('_is_pointer', False):
                            ctype = selectcases[f'INTEGER{v["_nbytes"]}'] if v['_type'] is c_bool else v['_type']
                            sbuff_getter = f'return self._getPtr(self._DL_DT_P_{k}, {(ctype if return_ctype else v["_type"]).__name__}, name="{k}", return_ctype={return_ctype}, debug={debug})'
                            setattr(self, f'_DL_DT_P_{k}', self.__address__+v['_offset'])
                            sbuff_setter = f'self._setPtr(self._DL_DT_P_{k}, {v["_type"].__name__}, value, name="{k}", debug={debug}); return 0'
                            if v['_type'] is c_bool:
                                sbuff_setter = f'self._setPtr(self._DL_DT_P_{k}, {ctype.__name__}, {truevalues[dict_dt["_compiler"]]} if value else 0, name="{k}", debug={debug}); return 0'
                            setter_args = f'self._DL_DT_{k}'
                        else:
                            sbuff_getter = ''
                            sbuff_setter = ''
                            if v['_type'] == '_tb_procedure':
                                continue
                            addr = self.__address__ + v['_offset']
                            value = v['_type'].from_address(self.__address__+v['_offset'])
                            setter_args = f'self._DL_DT_{k}'
                            if v.get('_is_proc'):
                                sbuff_setter = f"raise RuntimeError(f' >>> DL_PY2F ERROR: Member \"{k}\" of {{self}} cannot be changed.')"
                            if v['_type'] is c_bool:
                                value = selectcases[f'INTEGER{v["_nbytes"]}'].from_address(addr)
                                sbuff_getter = '' if return_ctype else f'return bool(self._DL_DT_{k}.value & 255)'
                                sbuff_setter = f'DL_DL.setInt(self._DL_DT_{k}, {truevalues[dict_dt["_compiler"]]} if value else 0); return 0'
                            setattr(self, '_DL_DT_'+k, value)
                    if return_ctype:
                        sbuff = f'''
def _fget(self):
    {sbuff_getter}
    return {f"type(self._DL_DT_{k}).from_buffer_copy(self._DL_DT_{k})" if is_const else f"self._DL_DT_{k}"}
'''
                    else:
                        sbuff = f'''
def _fget(self):
    {sbuff_getter}
    return self._DL_DT_{k}.value
'''
                    dbuff = {}
                    exec(sbuff, globals(), dbuff)
                    sbuff = f'''
def _fset(self, value):
    {sbuff_setter}
    setters[type(self._DL_DT_{k})]({setter_args}, value)
'''
                    exec(sbuff, globals(), dbuff)
                    setattr(self, '_get_DL_DT_'+k, dbuff['_fget'])
                    setattr(self, '_set_DL_DT_'+k, dbuff['_fset'])
                    setattr(self.__class__, k, property(fget=getattr(self, '_get_DL_DT_'+k),
                                                        fset=getattr(self, '_set_DL_DT_'+k)))
    def printBytes(self, dict_dt={}, name='', addr=0, increment=4, size_extra=0):
        if dict_dt:
            if dict_dt.get('_is_char', False):
                increment = 1
            print()
            if name:
                print(f' Name: {name}')
            print(' Type:', dict_dt['_type'])
            addr = self.__address__ + dict_dt['_offset']
            print(' Addr:', addr)
            print(' Incr:', increment, 'Bytes')
            if 'ndims' in dict_dt:
                ndims = dict_dt['_ndims']
                if dict_dt.get('_is_deferred', False):
                    size = 40+ndims*24
            else:
                if dict_dt.get('_is_char', False):
                    size = dict_dt.get('_length', 1)
                else:
                    if dict_dt.get('_is_pointer', False):
                        size = 8
                    else:
                        size = 0
        else:
            if not addr:
                print('\n >>> ERROR: `addr` must be defined when dict is not given!')
                return
            size = 0
        for i in range(0, size+size_extra, increment):
            print(f'\n No. {int(i/4)}: Offset {i} Bytes', flush=True)
            ibuff  = c_int   .from_address(addr+i)
            lbuff  = c_long  .from_address(addr+i)
            ulbuff = c_ulong .from_address(addr+i)
            cbuff  = c_char  .from_address(addr+i)
            bbuff  = c_ubyte .from_address(addr+i)
            fbuff  = c_float .from_address(addr+i)
            dbuff  = c_double.from_address(addr+i)
            vbuff  = c_void_p.from_address(addr+i)
            wbuff  = c_wchar .from_address(addr+i)
            print(' '+'-'*70, flush=True)
            print('    address  =', addr+i)
            print('    c_int    =',  ibuff.value)
            print('    c_long   =',  lbuff.value)
            print('    c_ulong  =', ulbuff.value)
            print('    c_char   =',  cbuff.value)
            print('    c_ubyte  =',  bbuff.value)
            print('    c_float  =',  fbuff.value)
            print('    c_double =',  dbuff.value)
            print('    c_void_p =',  vbuff.value, flush=True)
            print(' '+'-'*70, flush=True)
    def _getStr(self, addr, length, is_pointer=False, debug=False):
        if is_pointer:
            addr = c_ulong.from_address(addr).value
            if not addr:
                return None
        sbuff = ''
        for i in range(0, length, 1):
            sbuff += c_char.from_address(addr+i).value.decode()
        return sbuff
    def _setStr(self, addr, length, value, is_pointer=False, debug=False):
        if is_pointer:
            addr = c_ulong.from_address(addr).value
            if not addr:
                raise RuntimeError(f' >>> DL_PY2F ERROR: Character pointer in {self} is not allocated/associated.')
        DL_DL.setChar(addr, length, value)
    def _getPtr(self, addr, ctype, name='', return_ctype=False, debug=False):
        addr_target = c_ulong.from_address(addr).value
        if debug:
            self.printBytes(name=name, addr=addr, size_extra=8)
        if addr_target:
            value = ctype.from_address(addr_target)
            if return_ctype:
                return value
            else:
                return value.value
    def _setPtr(self, addr, ctype, value, name='', debug=False):
        attr = self._getPtr(addr, ctype, return_ctype=True, debug=debug)
        if attr is None:
            raise RuntimeError(f' >>> DL_PY2F ERROR: Pointer "{name}" in {self} is not allocated/associated.')
        setters[type(attr)](attr, value)
    def setValue(self, name, value):
        setattr(self, name.strip().lower(), value)
    def __iter__(self):
        return self
    def __getitem__(self, index):
        if hasattr(self, '__array__'):
            return self.__array__[index]
        else:
            raise TypeError(f'{self.__repr__()} is not subscriptable')
    def __getattr__(self, name):
        meta = self._children.get(name)
        if meta is None:
            raise AttributeError(name)
        kind = meta['_kind']
        if kind == 'scalar':
            inst = _DL_DT_Scalar(self, meta)
            obj = inst.instantiate()
            self.__dict__[name] = obj
            return obj
        if kind == 'pointer':
            inst = _DL_DT_Pointer(self, meta)
            obj = inst.instantiate()
            self.__dict__[name] = obj
            return obj
        if kind in [ 'array_fixed', 'array_deferred' ]:
            inst = _DL_DT_Array(self, meta)
            self.__dict__[name] = inst
            return inst
        raise AttributeError(f'Unknown lazy kind {kind}')
    def __setitem__(self, index, value, **args):
        raise RuntimeError(f' >>> DL_PY2F ERROR: Elements in array {self} cannot be replaced.')
    def __setattr__(self, name, value):
        if self.__dict__.get('_is_const') and not name.startswith('_'):
            raise RuntimeError(f' >>> DL_PY2F ERROR: Member "{name}" of parameter {self} cannot be changed.')
        if isinstance(self.__dict__.get(name), ndarray):
            DL_DL.setArray(self.__dict__[name], truevalues[self._dict_dt['_compiler']]*array(value, dtype=bool) if self._dict_dt[name]['_type'] is c_bool else value)
        elif name.startswith('_') or isinstance(getattr(type(self), name, None), property):
            super().__setattr__(name, value)
        elif name in self.__dict__ and self.__dict__[name] is None:
            raise RuntimeError(f' >>> DL_PY2F ERROR: Member "{name}" of {self} is not allocated/associated.')
        elif name in self._dict_dt:
            raise AttributeError(f' >>> DL_PY2F ERROR: Member "{name}" of {self} cannot be assigned.')
        else:
            raise _DL_AttributeError(f' >>> DL_PY2F ERROR: {self} has no member "{name}".')
    def __len__(self):
        try:
            return self.__array__.size
        except:
            raise AttributeError(f'{self.__repr__()} is scalar and has no length')
    @property
    def __shape__(self):
        if hasattr(self, '__array__'):
            return self.__array__.shape
        else:
            raise AttributeError(f'{self.__repr__()} is scalar and has no shape')
    @property
    def _return_immediately(self):
        try:
            return self.__return_immediately
        except:
            return False
    @_return_immediately.setter
    def _return_immediately(self, val:bool):
        self.__return_immediately = val
class DL_DL(CDLL):
    __modules = []
    class _DL_MOD(dict):
        def __init__(self, dl_dl, *args, **kwargs):
            object.__setattr__(self, '__dl_dl__', dl_dl)
            self.update(*args)
        def __getattr__(self, attr):
            if attr.startswith('_'):
                raise AttributeError(attr)
            attr = attr.lower()
            if dict.get(self, '_name', '__modules__') == '__modules__':
                if not dict.__contains__(self, attr):
                    for d in self.__dl_dl__.moddir:
                        if path.isfile(path.join(d, attr+'.mod')):
                            self.update({attr:self.__dl_dl__.parseModule(path.join(d, attr+'.mod'))})
                            break
                    else:
                        self._complete()
                try:
                    return dict.__getitem__(self, attr)
                except KeyError:
                    raise AttributeError(attr)
            return self.__dl_dl__.getValue(attr, module=self['_name'], return_ctype=self.__dl_dl__.return_ctype, debug=False)
        def __setattr__(self, attr, val):
            self.__dl_dl__.setValue(attr.lower(), val, module=self['_name'], debug=False)
        def __getitem__(self, key):
            if dict.get(self, '_name') == '__modules__' and not dict.__contains__(self, key):
                try:
                    return vars(self).get(key) or self.__getattr__(key)
                except AttributeError:
                    raise KeyError(key)
            return dict.__getitem__(self, key)
        def get(self, key, default=None):
            try:
                return self[key]
            except KeyError:
                return default
        def _complete(self):
            if dict.get(self, '_name') == '__modules__' and self.__dl_dl__._to_parse_all:
                for d in self.__dl_dl__.moddir:
                    self.__dl_dl__.parseAllModules(d, caller='modules')
            return self
        def __contains__(self, key):
            return dict.__contains__(self._complete(), key)
        def __iter__(self):
            return dict.__iter__(self._complete())
        def __len__(self):
            return dict.__len__(self._complete())
        def keys(self):
            return dict.keys(self._complete())
        def items(self):
            return dict.items(self._complete())
        def values(self):
            return dict.values(self._complete())
    def __new__(cls, fullpath_to_lib, mode=RTLD_GLOBAL, debug=False):
        inst = CDLL.__new__(cls)
        inst.__init__(fullpath_to_lib, mode=mode)
        inst._fullpath_to_lib = fullpath_to_lib
        inst._global = CDLL(None)
        inst._derived_types = {}
        inst._instances_derived_types = {}
        return inst
    def __getattr__(self, name):
        if name in [ '_moddir', '_modules', '_lib_dl_py2f' ]:
            return object.__getattribute__(self, name)
        try:
            if name.startswith('__') and name.endswith('__'):
                raise AttributeError(name)
            func = self.__getitem__(name)
            setattr(self, name, func)
            return func
        except:
            return object.__getattribute__(self, name)
    @property
    def lib_dl_py2f(self):
        try:
            return self._lib_dl_py2f
        except:
            self._lib_dl_py2f = utils.modutils.getLinkedLib('dl_py2f', files(__package__), is_linked=True) \
                             or utils.modutils.getLinkedLib('dl_py2f', libpath.libpath, is_linked=True)
            return self._lib_dl_py2f
    @property
    def moddir(self):
        try:
            return self._moddir
        except:
            print('\n >>> DL_PY2F ERROR: A directory containing Fortran module files has not been defined.\n')
            return []
    @moddir.setter
    def moddir(self, val):
        try:
            self._moddir
        except:
            self._moddir = []
        if os.path.isdir(val.strip()):
            if not val.strip() in self._moddir:
                self._moddir += [ val.strip() ]
                self._to_parse_all = True
        else:
            print(f'\n >>> DL_PY2F ERROR: Directory {val.strip()} does not exist.')
    @property
    def return_ctype(self):
        try:
            return self._return_ctype
        except:
            return False
    @return_ctype.setter
    def return_ctype(self, val:bool):
        self._return_ctype = val
    @property
    def symbols(self):
        self.lib_dl_py2f.getSymbols.argtypes = [ c_void_p, c_char_p ]
        self.lib_dl_py2f.getSymbols.restype = c_char_p
        bbuff = self.lib_dl_py2f.getSymbols(self.lib_dl_py2f.dl_f2py(), self._fullpath_to_lib.strip().encode())
        lbuff = bbuff.decode().split(';')
        return [ s for s in lbuff if s and ('_MOD___copy_'       not in s
                                        and '_MOD___deallocate_' not in s
                                        and '_MOD___def_init_'   not in s
                                        and '_MOD___vtab_'       not in s
                                        and '_MOD___final_'      not in s) ]
    def searchSymbol(self, *keywords):
        symbols_all = self.symbols
        return [ s for s in symbols_all if all([ k.strip().lower() in s.strip().lower() for k in keywords ]) ]
    @property
    def modulenames(self):
        symbols_all = self.symbols
        lbuff = [ s.split('_MOD_')[0].lstrip('__') for s in symbols_all if '_MOD_' in s and not s.startswith('_F.') ]
        return sorted(list(set(lbuff)))
    @property
    def _to_parse_all(self):
        try:
            return self.__to_parse_all
        except:
            return True
    @_to_parse_all.setter
    def _to_parse_all(self, val):
         self.__to_parse_all = val
    @property
    def modules(self):
        if not hasattr(self, '_modules'):
            self._modules = self._DL_MOD(self, {'_name': '__modules__'})
        return self._modules
    @modules.setter
    def modules(self, val):
        try:
            overlap = set(dict.keys(self._modules)) & (val.keys())
            if len(overlap):
                print(f'\n >>> WARNING: The following module instances will be overwritten:\n             ', ', '.join(overlap))
            self._modules.update(val)
        except:
            if not hasattr(self, '_modules'):
                self._modules = self._DL_MOD(self, {'_name': '__modules__'})
            self._modules.update(val)
    @property
    def nsymbols(self):
        return len(self.symbols)
    def getModuleSymbols(self, module):
        symbols_all = self.symbols
        return [ s for s in symbols_all if module.strip().lower() in s.lower() ]
    def getAddress(self, symbol):
        try:
            return addressof(c_byte.in_dll(self._global, symbol))
        except ValueError:
            return addressof(c_byte.in_dll(self, symbol))
    def getSymbolOfModule(self, symbol, module):
        if module:
            _target = symbol.strip().lower()
            try:
                dbuff = self.modules[module].get(_target, {})
            except KeyError:
                dbuff = {}
            lbuff = [ p.format(m.strip().lower(), _target) for m in [ module, dbuff.get('_module', module) ] for p in [ '__{}_MOD_{}', '{}_mp_{}_', '_QM{}E{}', '_QM{}EC{}' ] ]
            for _pat in lbuff[:4] + [ dbuff.get('_block_symbol', '') ] + lbuff[4:]:
                try:
                    self.getAddress(_pat)
                    return _pat
                except:
                    pass
            if dbuff.get('_is_const'):
                return None
            raise _DL_AttributeError(f' >>> DL_PY2F ERROR: Module {module} does not have symbol "{symbol}".')
        else:
            return symbol
    def getValue(self, symbol, ctype=None, shape=(), module='', return_ctype=False, debug=False):
        module = module.strip().lower()
        if module:
            symbol = symbol.strip().lower()
        symbol_original = symbol
        lbuff = [ s.strip() for s in symbol.split('%') ]
        symbol, _, index = lbuff[0].replace(' ', '').partition('(')
        if ':' in index:
            raise RuntimeError(f' >>> DL_PY2F ERROR: Section or substring "{symbol_original}" is not supported.')
        index = tuple(int(i) for i in index.rstrip(')').split(',')) if index else ()
        fullname_symbol = self.getSymbolOfModule(symbol, module)
        try:
            mod = self.modules[module] if module else {}
        except KeyError:
            mod = {}
        dbuff        = mod.get(symbol)
        derived_type = self._instances_derived_types.get(module, {}).get(symbol)
        ctype        = selectcases.get(ctype, ctype)
        if dbuff is None:
            if module and (ctype is None or not shape):
                raise _DL_AttributeError(f' >>> DL_PY2F ERROR: Module {module} does not have "{symbol}" in {mod.get("_filename", module+".mod")}.')
            ctype = ctype or c_int
            entity = (c_byte if ctype == c_char_p else ctype).from_address(self.getAddress(fullname_symbol))
            if shape:
                abuff = DL_DT._wrapper()
                abuff.__array_interface__ = {'shape':shape[::-1], 'data':(addressof(entity), False), 'typestr': f'<{typestrs[ctype]}'}
                return array(abuff, copy=False)
            return entity if return_ctype else entity.value
        if not dbuff.get('_is_var') and not dbuff.get('_is_const'):
            raise RuntimeError(f' >>> DL_PY2F ERROR: "{symbol}" of module {module} is neither a variable nor a parameter.')
        if index and not dbuff.get('_ndims'):
            raise RuntimeError(f' >>> DL_PY2F ERROR: "{symbol}" of module {module} is not an array.')
        lbound = dbuff.get('_lbound', (1,)*dbuff.get('_ndims', 0))
        if dbuff.get('_is_const'):
            val = dbuff.get('_value', None)
            if val is not None:
                if index:
                    return getElement(val, index, lbound, symbol)
                if return_ctype:
                    ct = dbuff.get('_type', ctype)
                    if isinstance(ct, type) and isinstance(val, (bool, int, float, complex)):
                        if ct is c_bool:
                            return selectcases[f'INTEGER{dbuff["_nbytes"]}'](truevalues[mod['_compiler']] if val else 0)
                        return ct(val.real, val.imag) if isinstance(val, complex) else ct(val)
                return val
            if fullname_symbol is None:
                raise RuntimeError(f' >>> DL_PY2F ERROR: Parameter "{symbol}" of module {module} has no value in {mod["_filename"]}.')
            if not derived_type:
                if dbuff.get('_ndims') and not dbuff.get('_dim'):
                    raise RuntimeError(f' >>> DL_PY2F ERROR: Shape of array "{symbol}" of module {module} is not known.')
                _addr = self.getAddress(fullname_symbol) + dbuff.get('_block_offset', 0)
                if dbuff.get('_is_char') and not dbuff.get('_dim'):
                    return (c_char * dbuff['_length']).from_address(_addr).raw.decode()
                if dbuff.get('_dim'):
                    abuff = DL_DT._wrapper()
                    abuff.__array_interface__ = {'shape':dbuff['_dim'][::-1], 'data':(_addr, True), 'typestr': f'<{getTypestr(dbuff)}'}
                    entity = array(abuff, copy=False)
                    return getElement(entity, index, lbound, symbol) if index else entity
                ctype  = selectcases[f'INTEGER{dbuff["_nbytes"]}'] if dbuff['_type'] is c_bool and return_ctype else dbuff['_type']
                entity = ctype.from_address(_addr)
                return entity.value if not return_ctype else ctype.from_buffer_copy(entity)
        base_addr = self.getAddress(dbuff.get('_block_symbol', fullname_symbol)) + dbuff.get('_block_offset', 0)
        if (dbuff.get('_is_pointer') or dbuff.get('_is_deferred')) and not c_ulong.from_address(base_addr).value:
            return None
        if dbuff.get('_is_proc'):
            entity = c_void_p.from_address(base_addr)
            return entity if return_ctype else entity.value
        if derived_type:
            if '_type_module' in dbuff:
                self.modules[dbuff['_type_module']]
            derived_types = self._derived_types[dbuff.get('_type_module', module)]
            dict_dt       = derived_types[derived_type]
            if dbuff.get('_ndims'):
                entity = getattr(DL_DT(base_addr,
                                       {'_is_derived': True, '_desc_spec': dict_dt.get('_desc_spec', _GNU_DESC_SPEC), symbol: dict(dbuff, _offset=0, _is_derived=True, _type=derived_type, _size_chunk=dict_dt['_size_chunk'])},
                                       derived_types,
                                       caller=fullname_symbol,
                                       return_ctype=return_ctype,
                                       debug=debug,
                                       is_const=dbuff.get('_is_const', False)), symbol)
                if index:
                    entity = getElement(entity, index, entity._meta.get('_lbound', lbound), symbol)
            else:
                entity = DL_DT(c_ulong.from_address(base_addr).value if dbuff.get('_is_pointer') else base_addr,
                               dict_dt,
                               derived_types,
                               caller=fullname_symbol,
                               caller_type=derived_type,
                               return_ctype=return_ctype,
                               debug=debug,
                               is_const=dbuff.get('_is_const', False))
            if len(lbuff) > 1:
                accessor_key = (module, symbol_original)
                accessor = _accessor_cache.get(accessor_key)
                if accessor is None:
                    path = []
                    for attr in lbuff[1:]:
                        attr = attr.strip()
                        if '(' in attr and ')' in attr:
                            name = attr.split('(')[0].strip()
                            index = tuple(int(i) for i in attr.split('(')[1].split(')')[0].split(','))
                            path.append(('indexed', name, index))
                        else:
                            path.append(('attr', attr))
                    def _accessor(obj, _path=tuple(path)):
                        res = obj
                        for kind, *spec in _path:
                            if kind == 'attr':
                                res = getattr(res, spec[0])
                            elif kind == 'indexed':
                                name, ind = spec
                                lb = DL_DT._read_deferred(res.__address__+res._dict_dt[name]['_offset'], res._desc_spec, res._dict_dt[name]['_ndims'])[3][6::3] if res._dict_dt[name].get('_is_deferred') else res._dict_dt[name].get('_lbound', (1,)*res._dict_dt[name].get('_ndims', 0))
                                res = getElement(getattr(res, name), ind, lb, name)
                        return res
                    _accessor_cache[accessor_key] = _accessor
                    accessor = _accessor
                entity = accessor(entity)
            return entity
        if len(lbuff) > 1:
            raise RuntimeError(f' >>> DL_PY2F ERROR: "{symbol}" of module {module} is not of a derived type.')
        if not isinstance(dbuff.get('_type'), type):
            raise RuntimeError(f' >>> DL_PY2F ERROR: Type of "{symbol}" of module {module} is not supported.')
        ctype = dbuff['_type']
        if dbuff.get('_is_char') and (dbuff.get('_is_deferred_char') or dbuff.get('_length') is None):
            raise RuntimeError(f' >>> DL_PY2F ERROR: Deferred-length character "{symbol}" of module {module} is not supported.')
        if dbuff.get('_ndims') or dbuff.get('_dim'):
            typestr  = getTypestr(dbuff)
            strides  = None
            readonly = False
            if dbuff.get('_is_deferred'):
                addr, esize, shape, ldesc = DL_DT._read_deferred(base_addr, dbuff['_desc_spec'], dbuff['_ndims'])
                if not addr:
                    return None
                if esize and esize != dtype(typestr).itemsize:
                    raise RuntimeError(f' >>> DL_PY2F ERROR: Element size {esize} of array "{symbol}" of module {module} does not match its type {typestr}.')
                strides  = tuple(ldesc[8::3][::-1])
                readonly = any(s != dtype(typestr).itemsize*prod(shape[:k]) and shape[k] > 1 for k, s in enumerate(ldesc[8::3]))
                lbound   = ldesc[6::3]
            else:
                addr = base_addr
                if dbuff.get('_dim'):
                    shape = dbuff['_dim']
                if not shape:
                    raise RuntimeError(f' >>> DL_PY2F ERROR: Shape of array "{symbol}" of module {module} is not known.')
            abuff = DL_DT._wrapper()
            abuff.__array_interface__ = {'shape':tuple(shape[::-1]), 'strides':strides, 'data':(addr, readonly), 'typestr': f'<{typestr}'}
            entity = array(abuff, copy=False)
            if index:
                return getElement(entity, index, lbound, symbol)
            return entity
        if dbuff.get('_is_pointer'):
            base_addr = c_ulong.from_address(base_addr).value
        if dbuff.get('_is_char'):
            entity = (c_char*dbuff['_length']).from_address(base_addr)
            return entity if return_ctype else entity.raw.decode()
        entity = (selectcases[f'INTEGER{dbuff["_nbytes"]}'] if ctype == c_bool and return_ctype else ctype).from_address(base_addr)
        return entity if return_ctype else entity.value
    def setValue(self, symbol, value, module='', debug=False):
        if module.strip():
            module = module.strip().lower()
            symbol = symbol.strip().lower()
            if '%' in symbol:
                parent, _, member = symbol.rpartition('%')
                return setattr(self.getValue(parent, module=module, debug=debug), member.strip(), value)
            if '(' in symbol:
                raise RuntimeError(f' >>> DL_PY2F ERROR: Element "{symbol}" of module {module} cannot be set by setValue.')
            try:
                mod = self.modules[module]
            except KeyError:
                mod = {}
            if symbol not in mod:
                raise _DL_AttributeError(f' >>> DL_PY2F ERROR: Module {module} does not have variable "{symbol}".')
            _entry = mod[symbol]
            if _entry.get('_is_const') or _entry.get('_is_proc'):
                raise RuntimeError(f' >>> DL_PY2F ERROR: "{symbol}" of module {module} cannot be changed.')
            entity = self.getValue(symbol, module=module, return_ctype=True, debug=debug)
            if entity is None:
                raise RuntimeError(f' >>> DL_PY2F ERROR: "{symbol}" of module {module} is not allocated or associated.')
            if _entry.get('_type') == c_bool:
                value = truevalues[mod['_compiler']]*array(value, dtype=bool)
            if _entry.get('_is_char') and not _entry.get('_ndims'):
                return self.setChar(addressof(entity), sizeof(entity), value)
            if type(entity) not in setters:
                raise RuntimeError(f' >>> DL_PY2F ERROR: "{symbol}" of module {module} cannot be assigned as a whole.')
            setters[type(entity)](entity, value)
        else:
            raise RuntimeError(f' >>> DL_PY2F ERROR: The module of "{symbol}" must be given to setValue.')
    @staticmethod
    def setInt(entity, value):
        try:
            lbuff = struct.pack({ 1: 'b', 2: 'h', 4: 'i', 8: 'q' }[sizeof(entity)], value)
        except struct.error:
            raise RuntimeError(f' >>> DL_PY2F ERROR: Value {value!r} must be an integer within [{iinfo(f"i{sizeof(entity)}").min}, {iinfo(f"i{sizeof(entity)}").max}].') from None
        addr = addressof(entity)
        for i in range(sizeof(entity)):
            memset(addr+i, lbuff[i], 1)
    @staticmethod
    def setLong(entity, value):
        lbuff = utils.ctypeutils.long2intarray(value)
        addr = addressof(entity)
        for i in range(8):
            memset(addr+i, lbuff[i], 1)
    @staticmethod
    def setChar(addr, length, value):
        try:
            value = value.encode()
        except:
            pass
        if len(value.rstrip(b' ')) > length:
            raise RuntimeError(f' >>> DL_PY2F ERROR: String {value.decode(errors="replace")!r} is longer than {length} characters.')
        for i in range(length):
            if i < len(value):
                memset(addr+i, value[i], 1)
            else:
                memset(addr+i, 32, 1)
    @staticmethod
    def setBool(entity, value):
        lbuff = utils.ctypeutils.bool2intarray(value)
        addr = addressof(entity)
        memset(addr, lbuff[0], 1)
        for i in range(1, sizeof(entity)):
            memset(addr+i, 0, 1)
    @staticmethod
    def setFloat(entity, value):
        lbuff = utils.ctypeutils.float2intarray(value)
        addr = addressof(entity)
        for i in range(4):
            memset(addr+i, lbuff[i], 1)
    @staticmethod
    def setDouble(entity, value):
        lbuff = utils.ctypeutils.double2intarray(value)
        addr = addressof(entity)
        for i in range(8):
            memset(addr+i, lbuff[i], 1)
    @staticmethod
    def setComplex(entity, value):
        entity.re = complex(value).real
        entity.im = complex(value).imag
    @staticmethod
    def setArray(entity, value):
        if entity.dtype.kind == 'S' and not (isinstance(value, ndarray) and value.dtype == entity.dtype):
            value = char.encode(value) if array(value).dtype.kind == 'U' else array(value)
            if value.dtype.kind == 'S' and char.str_len(char.rstrip(value, b' ')).max(initial=0) > entity.itemsize:
                raise RuntimeError(f' >>> DL_PY2F ERROR: Strings of the value are longer than {entity.itemsize} characters.')
            value = char.ljust(value, entity.itemsize)
        value = array(value)
        if value.ndim and value.shape != entity.shape:
            raise RuntimeError(f' >>> DL_PY2F ERROR: Shape {value.shape} of the value does not match shape {entity.shape} of the array.')
        if entity.dtype.kind == 'i' and value.dtype.kind in 'iu' and ((value < iinfo(entity.dtype).min).any() or (value > iinfo(entity.dtype).max).any()):
            raise RuntimeError(f' >>> DL_PY2F ERROR: Values must be within [{iinfo(entity.dtype).min}, {iinfo(entity.dtype).max}] for an array of {entity.dtype}.')
        copyto(entity, value)
    def parseAllModules(self, moddir, recursive=True, padding=True, overwrite=False, caller='', debug=False):
        if not hasattr(self, '_modules'):
            self._modules = self._DL_MOD(self, {'_name': '__modules__'})
        mods = self._modules
        self._to_parse_all = False
        for dir_full, subdirs, filenames in walk(moddir):
            for filename in filenames:
                if not filename.endswith('.mod'):
                    continue
                if debug:
                    print(f' >>> Parsing {_clr._uW_}{path.join(dir_full, filename)}{_clr.CLR_}')
                filepath = path.join(dir_full, filename).strip()
                basename = utils.fileutils.getBaseName(path.basename(filepath))
                to_parse = overwrite or not dict.__contains__(mods, basename)
                if to_parse:
                    try:
                        mod = self.parseModule(filepath, padding=padding, debug=debug)
                    except RuntimeError:
                        print(f' >>> WARNING: Module file {filepath} cannot be parsed.')
                        continue
                    if mod is None:
                        continue
                    mods.update({mod['_name']:mod})
                    object.__setattr__(mods, mod['_name'], mod)
                    self._to_parse = True
            if not recursive:
                break
        return mods
    def parseModule(self, modpath, padding=True, debug=False):
        if not path.isfile(modpath):
            return
        with open(modpath, 'rb') as fp:
            _hdr = fp.read(4)
        if _hdr[:2] == b'\x1f\x8b':
            compiler, parser = 'gnu', self._parseModuleGNU
        elif _hdr == b'\x0d\x00\x01\x00':
            compiler, parser = 'intel', self._parseModuleIntel
        else:
            with open(modpath, 'r', encoding='utf-8-sig', errors='replace') as fp:
                first = fp.readline().strip()
            if first.startswith('V'):
                compiler, parser = 'nv', self._parseModuleNV
            elif first.startswith('!mod$'):
                compiler, parser = 'llvm', self._parseModuleLLVM
            else:
                raise RuntimeError(f' >>> DL_PY2F ERROR: {modpath} is not a module file of gfortran, ifx, Flang, or nvfortran.')
        try:
            mod = parser(modpath, padding=padding, debug=debug)
        except Exception as e:
            raise RuntimeError(f' >>> DL_PY2F ERROR: Module file {modpath} cannot be parsed ({type(e).__name__}: {e}).') from e
        mod.setdefault('_compiler', compiler)
        for v in self._derived_types.get(mod['_name'], {}).values():
            v.setdefault('_compiler', mod['_compiler'])
        for v in mod.values():
            if isinstance(v, dict) and isinstance(v.get('_value'), ndarray):
                v['_value'].flags.writeable = False
        return mod
    def _parseModuleGNU(self, modpath, padding=True, debug=False):
        t0 = time()
        fortran_internals = [ '__vtab_', '__vtype_', '__def_init_', '__copy_', '__final_', '__convert' ]
        basename = utils.fileutils.getBaseName(path.basename(modpath))
        def _printSummary(_dbuff):
            print('\n '+'*'*72)
            print(f" {_clr._bW}Summary of module{_clr.CLR_} '{_clr._bB_b}{dbuff['_name']}{_clr.CLR_}'")
            print(' '+'*'*72)
            print(f' File path: {_clr._u_W_}{path.abspath(modpath)}{_clr.CLR_}')
            print(f' {dbuff["_title"]}')
            for _k, _v in _dbuff.items():
                if _k == '_title':
                    continue
                if type(_v) is dict:
                    print(f'\n Entry "{_clr._bC}{_k}{_clr.CLR_}":')
                    len_keys = max([len(_) for _ in _v.keys()])
                    fmt_keys = f'     {_clr._bY}' + '{_kk:<' + f'{len_keys}' + '}' + f'{_clr.CLR_}'
                    for _kk, _vv in _v.items():
                        if _kk.startswith('_'):
                            if type(_vv) is int:
                                fmt_vv = f': {_clr._bM_b}'+'{_vv}'+f'{_clr.CLR_}'
                            elif type(_vv) is bool:
                                fmt_vv = f': {_clr._G}'+'{_vv}'+f'{_clr.CLR_}'
                            elif type(_vv) is str:
                                fmt_vv = f': {_clr._C}'+"'{_vv}'"+f'{_clr.CLR_}'
                            elif isinstance(_SimpleCData, type(_vv)):
                                fmt_vv = f': {_clr._R}'+'{_vv}'+f'{_clr.CLR_}'
                            else:
                                fmt_vv = ': {_vv}'
                            print(f'{fmt_keys+fmt_vv}'.format(_kk=_kk, _vv=_vv))
                    fmt_keys += ': {_vv}'
                    for _kk, _vv in _v.items():
                        if not _kk.startswith('_'):
                            if type(_vv) is dict:
                                print(f'{fmt_keys}'.format(_kk=_kk, _vv=''), end='')
                                for _iii, (_kkk,_vvv) in enumerate(_vv.items()):
                                    if _iii:
                                        print(' '*(len_keys+7), end='')
                                    if type(_vvv) is int:
                                        if _kkk == '_offset':
                                            print(f'''{_clr._bC}{"'"+_kkk+"'":17s}{_clr.CLR_}: {_clr._bY_r}{_vvv}{_clr.CLR_}''')
                                        else:
                                            print(f'''{_clr._C}{"'"+_kkk+"'":17s}{_clr.CLR_}: {_clr._M}{_vvv}{_clr.CLR_}''')
                                    elif type(_vvv) is bool:
                                        print(f'''{_clr._C}{"'"+_kkk+"'":17s}{_clr.CLR_}: {_clr._G}{_vvv}{_clr.CLR_}''')
                                    elif type(_vvv) is str:
                                        print(f'''{_clr._C}{"'"+_kkk+"'":17s}{_clr.CLR_}: {_clr._bY}{_vvv}{_clr.CLR_}''')
                                    elif type(_vvv) is tuple:
                                        print(f'''{_clr._C}{"'"+_kkk+"'":17s}{_clr.CLR_}: {_vvv}''')
                                    elif isinstance(_SimpleCData, type(_vvv)):
                                        print(f'''{_clr._C}{"'"+_kkk+"'":17s}{_clr.CLR_}: {_clr._bGbE}{_vvv}{_clr.CLR_}''')
                                    else:
                                        print(f'''{_clr._C}{"'"+_kkk+"'":17s}{_clr.CLR_}: {_clr._R}{_vvv}{_clr.CLR_}''')
                            else:
                                print(f'{fmt_keys}'.format(_kk=_kk, _vv=_vv))
                else:
                    print(f'\n Entry "{_k}": {_v}')
            print(f'\n >>> Total time used: {time()-t0} s\n')
        dbuff = self._DL_MOD(self, {'_name':basename})
        indices2entries = {}
        _instances_derived_types = {}
        with gzip.open(modpath) as mod, open(f'._dl_py2f_{basename}.txt' if debug else os.devnull, 'w') as fp:
            sbuff = re.sub("('[^']*(?:''[^']*)*')|  +", lambda m: "'"+m.group(1)[1:-1].replace("''", '\\x27').replace('(', '\\x28').replace(')', '\\x29')+"'" if m.group(1) else ' ', mod.read().decode().replace('\n', ' ')).replace('()', '').strip()
            fp.write('DL_PY2F\nLegend to hierarchies:\n')
            fp.write('{[(⟨⟪<“”>⟫⟩)]}\n\n')
            is_done    = True
            depth  = 0
            sbuff0 = ''
            sbuff1 = ''
            sbuff2 = ''
            sbuff3 = ''
            sbuff4 = ''
            sbuff5 = ''
            sbuff6 = ''
            sbuff7 = ''
            types2ids   = {}
            ids2types   = {}
            commons     = {}
            chains      = {}
            for ic, c in enumerate(sbuff):
                if c == '(':
                    depth += 1
                elif c == ')':
                    depth -= 1
                if c == '(':
                    if depth == 1:
                        sbuff1 = ''
                        if sbuff0:
                            dbuff.update({'_title':sbuff0})
                        fp.write('\n{')
                    elif depth == 2:
                        sbuff2 = ''
                        self.__entry = ''
                        try:
                            modname = sbuff1.replace('(','').replace(')','').strip().split()[1].strip("'")
                        except:
                            modname = ''
                        try:
                            lsbuff1 = sbuff1.replace('(','').replace(')','').strip().split()
                            index = int(lsbuff1[0])
                            entry = lsbuff1[1].strip("'")
                            module, label = [ _.strip("'").encode().decode('unicode_escape') for _ in lsbuff1[2:4] ]
                        except:
                            if is_done:
                                entry = sbuff1.replace('(','').replace(')','').strip()
                                module = ''
                                label  = ''
                        is_internal = any([entry.startswith(x) for x in fortran_internals])
                        is_internal += entry.lower().strip() in [ 'c_ptr', 'c_funptr' ]
                        if is_internal:
                            ids2types.update({index:c_void_p})
                        is_internal += not module
                        if is_internal:
                            fp.write('\n    [')
                            continue
                        entry = entry.lower()
                        if entry in dbuff and is_done:
                            entry += f'_{index}'
                        if entry:
                            self.__entry = entry
                            if is_done:
                                if is_internal:
                                    dict_entry = {}
                                else:
                                    dbuff.update({entry.lower():{'_index':index}})
                                    dict_entry = dbuff[entry.lower()]
                                if module:
                                    if module not in self.__modules:
                                        self.__modules += [ module ]
                                    dict_entry.update({'_module':module})
                                if label:
                                    dict_entry.update({'_block_symbol':label})
                            indices2entries.update({index:entry.lower()})
                            procedures = {}
                            dict_member = {}
                            fp.write('\n    [')
                        else:
                            fp.write('\n    [')
                    elif depth == 3:
                        sbuff3 = ''
                        if is_internal:
                            fp.write('\n        (')
                            continue
                        fp.write('\n        (')
                    elif depth == 4:
                        sbuff4 = ''
                        lbuff3 = sbuff3.split()
#                        self.__printSbuff(sbuff3, sbuff=3, depth=4, entry='arr03_of_int', debug=debug)
                        if is_internal:
                            fp.write('\n            ⟨')
                            continue
                        if dict_entry.get('_is_const', False):
                            if sbuff3.strip() == 'ARRAY':
                                dict_entry.update({'_ndims':1})
                            if dict_entry.get('_ndims', 0):
                                try:
                                    dict_entry.update({'_ndims':int(sbuff3)})
                                    dict_entry.update({'_lbuff': []})
                                except:
                                    pass
                            if len(lbuff3) == 6:
                                if lbuff3[0]+lbuff3[1] == 'CHARACTER1' and lbuff3[-1] == 'CHARACTER':
                                    dict_entry.update({'_is_char':True})
                                    dict_entry.update({'_type':selectcases[lbuff3[0]+lbuff3[1]]})
                                    dict_entry.update({'_length': int(lbuff3[1].strip("'"))})
                        else:
                            if len(lbuff3) == 6:
                                if lbuff3[0]+lbuff3[1] == 'CHARACTER1' and lbuff3[-1] == 'CHARACTER':
                                    dict_entry.update({'_is_char':True})
                                    dict_entry.update({'_type':selectcases[lbuff3[0]+lbuff3[1]]})
                                    dict_entry.update({'_length': int(lbuff3[1].strip("'"))})
                            if dict_entry.get('_is_char', False):
                                if len(lbuff3) == 3:
                                    if lbuff3[-1] == 'EXPLICIT':
                                        dict_entry.update({'_ndims':int(lbuff3[0])})
                                        dict_entry.update({'_lbuff': []})
                            else:
                                if len(lbuff3) == 3:
                                    if lbuff3[-1] == 'EXPLICIT':
                                        dict_entry.update({'_ndims':int(lbuff3[0])})
                                        dict_entry.update({'_lbuff': []})
                        fp.write('\n            ⟨')
                    elif depth == 5:
                        sbuff5 = ''
                        lbuff4 = sbuff4.split()
#                        self.__printSbuff(sbuff4, sbuff=4, depth=5, entry='arr03_of_int', debug=debug)
                        if is_internal:
                            fp.write('\n                ⟪')
                            continue
                        try:
                            name = lbuff4[1].strip("'")
                            idx  = int(lbuff4[0])
                        except:
                            name = sbuff4
                            idx  = None
                        if sbuff4.strip():
                            if entry and not is_internal:
                                dbuff.update({entry:dict_entry})
                            if len(name.split()) == 1:
                                if name.strip() not in [ 'UNKNOWN-ACCESS', 'CONSTANT', 'c_address', 'PUBLIC', 'PRIVATE', 'PROTECTED', 'PLUS', 'MINUS' ]:
                                    name_member = name
                                    dict_entry.update({name_member:{'_index':idx}})
                                    dict_member = dict_entry[name_member]
                        try:
                            dict_member
                        except:
                            dict_entry.update({'_no_member':True})
                            dict_member = {}
                            name_member = ''
                        else:
                            dict_entry.pop('_no_member', None)
                        fp.write('\n                ⟪')
                    elif depth == 6:
                        sbuff6 = ''
                        lbuff5 = sbuff5.split()
#                        self.__printSbuff(sbuff5, sbuff=5, depth=6, entry='arr03_of_int', debug=debug)
                        if is_internal or dict_entry.get('_no_member', False) or 'dict_member' not in locals():
                            sbuff6 = ''
                            fp.write('\n                    <')
                            continue
                        if len(lbuff5) == 3:
                            if lbuff5[-1] == 'EXPLICIT':
                                dict_member.update({'_ndims':int(lbuff5[0])})
                                dict_member.update({'_lbuff': []})
                        elif len(lbuff5) == 6:
                            if lbuff5[0]+lbuff5[1] == 'CHARACTER1' and lbuff5[-1] == 'CHARACTER':
                                dict_member.update({'_is_char':True})
                                dict_member.update({'_type':selectcases[lbuff5[0]+lbuff5[1]]})
                                dict_member.update({'_length': int(lbuff5[1].strip("'"))})
                            else:
                                key = lbuff5[0] + lbuff5[1]
                                if key in selectcases:
                                    dt = selectcases[key]
                                    nbytes = int(lbuff5[1])
                                    if lbuff5[0] == 'COMPLEX':
                                        nbytes *= 2
                                    dict_member.update({'_type': dt})
                                    dict_member.update({'_nbytes': nbytes})
                                    dict_member.update({'_size'  : nbytes})
                                    dict_member.update({'_stride': nbytes})
                        else:
                            pass
                        fp.write('\n                    <')
                    else:
                        sbuff7 = ''
                        if is_internal:
                            fp.write('\n                        “')
                            continue
                        fp.write('\n                        “')
                elif c == ')':
                    if depth == 0:
                        fp.write('\n}')
                        sbuff1 = ''
                    elif depth == 1:
                        sbuff1 = ''
                        lbuff2 = sbuff2.split()
                        if len(lbuff2) == 5 and lbuff2[0].startswith("'") and lbuff2[1].isdigit():
                            commons.update({int(lbuff2[1]):lbuff2[4].strip("'") or lbuff2[0].strip("'")+'_'})
                        if is_internal:
                            fp.write('\n    ]')
                            continue
                        if chains.get(index, 0) is None and len(lbuff2) > 1:
                            chains.update({index:int(lbuff2[1])})
                        if entry:
                            if 'MODULE' in sbuff3:
                                dict_entry.update({'_is_module':True})
                        else:
                            is_type    = False
                        try:
                            if is_done and entry and not is_internal:
                                dbuff.update({entry:dict_entry})
                        except:
                            pass
                        fp.write('\n    ]')
                        sbuff2 = ''
                    elif depth == 2:
                        if is_internal:
                            sbuff3 = ''
                            fp.write('\n        )')
                            continue
                        if chains.get(index, 0) is None and len(sbuff2.split()) > 1:
                            chains.update({index:int(sbuff2.split()[1])})
                        sbuff2 = ''
                        lbuff3 = sbuff3.split()
#                        self.__printSbuff(sbuff3, sbuff=3, depth=2, entry='arr03_of_int', debug=debug)
                        if 'PARAMETER' in lbuff3:
                            dict_entry.update({'_is_const':True})
                        if 'VARIABLE' in lbuff3:
                            dict_entry.update({'_is_var':True})
                            if lbuff3[-1] == 'POINTER':
                                dict_entry.update({'_is_pointer':True})
                            if lbuff3[-1] == 'TARGET':
                                dict_entry.update({'_is_target':True})
                            if 'ALLOCATABLE' in lbuff3:
                                dict_entry.update({'_is_pointer':True,
                                                   '_is_allocatable':True})
                            if 'IN_COMMON' in lbuff3:
                                chains.update({index:None})
                        if 'PROCEDURE' in lbuff3 and 'PROC_POINTER' in lbuff3:
                            dict_entry.update({'_is_var': True,
                                               '_is_pointer': True,
                                               '_is_proc': True,
                                               '_type': c_void_p})
                        if dict_entry.get('_is_const', False) or dict_entry.get('_is_var', False):
                            if len(lbuff3) == 6:
                                if lbuff3[0] + lbuff3[1] in selectcases:
                                    dt = selectcases[lbuff3[0]+lbuff3[1]]
                                    dict_entry.update({'_type':dt})
                            if len(lbuff3) == 2+(dict_entry.get('_type') in [ c_complex4, c_complex8 ]) and all(_.startswith("'") and _.endswith("'") for _ in lbuff3[1:]) and '_type' in dict_entry:
                                hexadecimal = ' '.join(lbuff3[1:]).replace("'", '')
                                value = self.hexadecimal2number(hexadecimal, dict_entry['_type'])
                                dict_entry.update({'_value':value})
                            if dict_entry.get('_is_char', False):
                                if len(sbuff3.split("'")) == 3:
                                    dict_entry.update({'_length':int(lbuff3[1])})
                                    dict_entry.update({'_value':sbuff3.split("'")[-2].encode().decode('unicode_escape')[:dict_entry['_length']]})
                                if 'DEFERRED_CL' in lbuff3:
                                    dict_entry.update({'_is_deferred_char':True})
                        if len(lbuff3) > 1:
                            if lbuff3[0] == 'DERIVED':
                                dict_entry.update({'_is_derived':True})
                                if not lbuff3[1].isdigit():
                                    if index not in ids2types and not is_internal:
                                        ids2types.update({index:entry})
                                        types2ids.update({entry:index})
                                        dict_entry.update({'_type_id':index})
                            if lbuff3[0]+lbuff3[1] in selectcases:
                                dt = selectcases[lbuff3[0]+lbuff3[1]]
                                dict_entry.update({'_type':dt})
                                if lbuff3[0] != 'CHARACTER':
                                    dict_entry.update({'_nbytes':int(lbuff3[1])*(2 if lbuff3[0] == 'COMPLEX' else 1)})
                            if 'DEFERRED' in lbuff3:
                                dict_entry.update({'_is_deferred':True})
                                dict_entry.update({'_ndims':int(lbuff3[0])})
                                dict_entry.update({'_desc_spec':_GNU_DESC_SPEC})
                        if dict_entry.get('_is_const', True):
                            if dict_entry.get('_type', None) == c_bool:
                                if len(lbuff3) == 2:
                                    hexadecimal = lbuff3[-1]
                                    value = self.hexadecimal2number(hexadecimal, dict_entry['_type'])
                                    dict_entry.update({'_value':value})
                        fp.write('\n        )')
                        try:
                            index_derived_type = int(sbuff3.partition('DERIVED')[2].split()[0])
                            tmp = indices2entries.get(index_derived_type, index_derived_type)
                            if not entry.startswith('__vtab'):
                                _instances_derived_types.update({entry:tmp})
                        except:
                            pass
                        sbuff3 = ''
                    elif depth == 3:
                        sbuff3 = ''
                        lbuff4 = sbuff4.split()
#                        self.__printSbuff(sbuff4, sbuff=4, depth=3, entry='arr03_of_int', debug=debug)
                        if is_internal:
                            sbuff4 = ''
                            fp.write('\n            ⟩')
                            continue
                        if dict_entry.get('_ndims', 0):
                            if dict_entry.get('_is_const', False):
                                if len(lbuff4) == dict_entry['_ndims']:
                                    shape = [ int(_.strip("'")) for _ in lbuff4 ]
                                    if all(shape) and len(dict_entry['_lbuff']) == prod(shape):
                                        dict_entry.update({'_dim':tuple(shape)})
                                        dict_entry.update({'_value': full((len(dict_entry['_lbuff']),),
                                                                          dict_entry['_lbuff'],
                                                                          dtype=f'S{dict_entry["_length"]}' if dict_entry.get('_is_char') else typestrs.get(dict_entry['_type'], dict_entry['_type'])).reshape(shape[::-1], order='C')})
                                        dict_entry.pop('_lbuff')
                                if len(lbuff4) == 2 and lbuff4[0] == '0' and lbuff4[1].strip("'").lstrip('+-').isdigit() and len(dict_entry.setdefault('_bounds', [])) < 2*dict_entry['_ndims']:
                                    dict_entry['_bounds'] += [ int(lbuff4[1].strip("'")) ]
                                    if len(dict_entry['_bounds']) == 2*dict_entry['_ndims']:
                                        dict_entry.update({'_lbound':tuple(dict_entry['_bounds'][::2]), '_dim':tuple(u-l+1 for l, u in zip(dict_entry['_bounds'][::2], dict_entry['_bounds'][1::2]))})
                            else:
                                if len(lbuff4) == 2 and lbuff4[1].startswith("'") and lbuff4[1].endswith("'"):
                                    _token = lbuff4[-1].strip("'")
                                    if _token.lstrip('+-').isdigit():
                                        dict_entry['_lbuff'] += [ int(_token) ]
                                    else:
                                        dict_entry.setdefault('_dim_expr', []).append(_token)
                                        dict_entry.update({'_dim': None})
                                        continue
                                    if not len(dict_entry['_lbuff'])%2:
                                        dict_entry.update({'_dim':tuple(dict_entry['_lbuff'][i*2+1]-dict_entry['_lbuff'][i*2]+1 for i in range(len(dict_entry['_lbuff'][::2])))})
                                        if len(dict_entry['_dim']) == dict_entry['_ndims']:
                                            dict_entry.update({'_lbound':tuple(dict_entry.pop('_lbuff')[::2])})
                        try:
                            name_member
                        except UnboundLocalError:
                            name_member = ''
                        try:
                            dict_member
                        except UnboundLocalError:
                            continue
                        if not name_member.strip():
                            continue
                        fp.write(f'\n            ⟩')
                        name_member = ''
                    elif depth == 4:
                        if is_internal:
                            sbuff5 = ''
                            fp.write('\n                ⟫')
                            continue
                        sbuff4 = ''
                        lbuff5 = sbuff5.split()
                        if dict_entry.get('_is_char', False):
                            if len(lbuff5) == 2 and lbuff5[1].startswith("'") and lbuff5[1].endswith("'"):
                                dict_entry.update({'_length': int(lbuff5[1].strip("'"))})
                        if dict_entry.get('_no_member', False) or 'dict_member' not in locals():
                            sbuff5 = ''
                            fp.write('\n                ⟫')
                            continue
                        if len(lbuff5) == 0:
                            pass
                        elif len(lbuff5) == 6:
                            if lbuff5[0]+lbuff5[1] in selectcases:
                                dt = selectcases[lbuff5[0]+lbuff5[1]]
                                nbytes = int(lbuff5[1])
                                if lbuff5[0] == 'COMPLEX':
                                    nbytes *= 2
                                dict_member.update({'_type':dt})
                                dict_member.update({'_nbytes': nbytes})
                                dict_member.update({'_size'  : nbytes})
                                dict_member.update({'_stride': nbytes})
                            else:
                                if lbuff5[0] in [ 'DERIVED', 'CLASS' ] and lbuff5[-1] == lbuff5[0]:
                                    dict_member.update({'_type_id':int(lbuff5[1])})
                                    dict_member.update({'_is_derived':True})
                        else:
                            if 'PROC_POINTER' in lbuff5 or lbuff5[0] == 'PROCEDURE':
                                nbytes = sizeof(c_void_p)
                                dict_member.update({'_is_proc': True})
                                dict_member.update({'_type'  : c_void_p})
                                dict_member.update({'_nbytes': nbytes})
                                dict_member.update({'_size'  : nbytes})
                                dict_member.update({'_stride': nbytes})
                        if dict_entry.get('_is_char', False):
                            if len(lbuff5) == 2:
                                if lbuff5[1].startswith("'") and lbuff5[1].endswith("'"):
                                    dict_entry.update({'_length':int(lbuff5[1].strip("'"))})
                        if dict_member.get('_is_char', False):
                            if sbuff5.strip() == 'DEFERRED_CL':
                                dict_member.update({'_is_deferred_char':True})
                            if len(lbuff5) == 3:
                                if lbuff5[-1] == 'DEFERRED':
                                    dict_member.update({'_ndims':int(lbuff5[0])})
                                    dict_member.update({'_is_deferred':True})
                            if not dict_member.get('_is_deferred_char', False):
                                if len(sbuff5.split("'")[0].split()) == 2:
                                    try:
                                        if int(int(lbuff5[1])) != dict_member.get('_length', -1):
                                            print(f'\n >>> WARNING: Character length {name_member} goes wrong!')
                                        dict_member.update({'_value':sbuff5.split("'")[-2].encode().decode('unicode_escape')[:dict_member['_length']]})
                                    except:
                                        pass
                        else:
                            if len(lbuff5):
                                if lbuff5[-1] == 'DEFERRED':
                                    dict_member.update({'_is_deferred':True})
                                    dict_member.update({'_ndims':int(lbuff5[0])})
                        if 'POINTER' in lbuff5:
                            dict_member.update({'_is_pointer':True})
                        if 'ALLOCATABLE' in lbuff5:
                            dict_member.update({'_is_pointer':True,
                                                '_is_allocatable':True})
                        sbuff5 = ''
                        fp.write('\n                ⟫')
                    elif depth == 5:
                        if is_internal:
                            sbuff6 = ''
                            fp.write('\n                    >')
                            continue
                        sbuff5 = ''
                        lbuff6 = sbuff6.split()
#                        self.__printSbuff(sbuff6, sbuff=6, depth=5, entry='arr03_of_int', debug=debug)
                        if dict_entry.get('_is_const', False) and dict_entry.get('_ndims', 0) and '_lbuff' in dict_entry and '_type' in dict_entry:
                            dt = lbuff4
                            if dict_entry.get('_is_char', False):
                                value = sbuff6.split("'")[-2].encode().decode('unicode_escape')
                            else:
                                hexadecimal = ' '.join(sbuff6.split()[1:]).replace("'", '')
                                value = self.hexadecimal2number(hexadecimal, dict_entry['_type'])
                            dict_entry['_lbuff'] += [ value ]
                        if dict_entry.get('_no_member', False):
                            dict_member = {}
                        if dict_member.get('_ndims', 0):
                            if len(lbuff6) == 2:
                                if lbuff6[0].startswith("'") and lbuff6[0].endswith("'"):
                                    if lbuff6[1].startswith("'") and lbuff6[1].endswith("'"):
                                        shape = (int(lbuff6[0].strip("'")),int(lbuff6[1].strip("'")))
                                        if shape != dict_member['_dim']:
                                            print(f'\n >>> WARNING: The explicit shape of array {name_member} goes wrong!')
                                else:
                                    if lbuff6[1].startswith("'") and lbuff6[1].endswith("'"):
                                        dict_member.setdefault('_lbuff', [])
                                        dict_member['_lbuff'] += [ int(lbuff6[1].strip("'")) ]
                                        if not len(dict_member['_lbuff'])%2:
                                            dict_member.update({'_dim':tuple(dict_member['_lbuff'][i*2+1]-dict_member['_lbuff'][i*2]+1 for i in range(len(dict_member['_lbuff'][::2])))})
                                            if len(dict_member['_dim']) == dict_member.get('_ndims', 0):
                                                dict_member.update({'_lbound':tuple(dict_member.pop('_lbuff')[::2])})
                        fp.write('\n                    >')
                        sbuff6 = ''
                    elif depth == 6:
                        if is_internal or dict_entry.get('_no_member', False) or 'dict_member' not in locals():
                            sbuff7 = ''
                            fp.write('\n                        ”')
                            continue
                        sbuff6 = ''
                        lbuff7 = sbuff7.split()
                        if dict_member.get('_is_char'):
                            if len(lbuff7) == 8 and lbuff7[-1].startswith("'") and lbuff7[-1].endswith("'"):
                                dict_member.update({'_length': int(lbuff7[-1].strip("'"))})
                                dict_member.update({'_size'  : int(lbuff7[-1].strip("'"))})
                        fp.write('\n                        ”')
                        sbuff7 = ''
                    else:
                        pass
                else:
                    fp.write(c)
                if c not in ['(', ')']:
                    if depth == 0:
                        sbuff0 += c
                    elif depth == 1:
                        sbuff1 += c
                    elif depth == 2:
                        sbuff2 += c
                    elif depth == 3:
                        sbuff3 += c
                    elif depth == 4:
                        sbuff4 += c
                    elif depth == 5:
                        sbuff5 += c
                    elif depth == 6:
                        sbuff6 += c
                    else:
                        sbuff7 += c
        for k, v in _instances_derived_types.items():
            if type(v) is int:
                tmp = indices2entries.get(v, None)
                if tmp:
                    _instances_derived_types.update({k:tmp})
        self._instances_derived_types.update({basename:_instances_derived_types})
        derived_types = {}
        for k, v in dbuff.items():
            if type(v) is dict:
                if v.get('_is_derived', False):
                    derived_types.update({k:v})
        self._derived_types.update({basename:derived_types})
        def _findDerivedTypes(self, dict_type, _padding):
            if '_size_chunk' in dict_type:
                return dict_type['_size_chunk']
            _size_type = 0
            dict_type.update({'_align':1})
            for _k, _dict_subtype in dict_type.items():
                if type(_dict_subtype) is not dict:
                    continue
                _subtype = ids2types.get(_dict_subtype.get('_type_id', -1), _dict_subtype.get('_type'))
                _dict_subtype.update({'_type':_subtype})
                if _dict_subtype.get('_is_deferred', False):
                    _size_subtype, _stride = 40+24*_dict_subtype['_ndims'], 8
                elif _dict_subtype.get('_is_pointer', False) or _dict_subtype.get('_is_proc', False) or _dict_subtype.get('_is_deferred_char', False):
                    _size_subtype, _stride = 8, 8
                elif _subtype in dbuff:
                    _size_subtype = _findDerivedTypes(self, dbuff[_subtype], _padding)
                    if _size_subtype is None:
                        break
                    _stride = dbuff[_subtype]['_align']
                    _dict_subtype.update({'_size_chunk':_size_subtype})
                elif _dict_subtype.get('_is_char', False):
                    _size_subtype, _stride = _dict_subtype['_length'], 1
                elif isinstance(_subtype, type):
                    _size_subtype = _dict_subtype.get('_nbytes', sizeof(_subtype))
                    _stride = _size_subtype//(1+(_subtype in [ c_complex4, c_complex8 ]))
                else:
                    break
                if not _dict_subtype.get('_is_deferred', False):
                    _size_subtype *= prod(_dict_subtype.get('_dim') or ())
                _size_type += -_size_type%_stride*_padding
                _dict_subtype.update({'_offset':_size_type})
                _size_type += _size_subtype
                dict_type.update({'_align':max(dict_type['_align'], _stride)})
            else:
                dict_type.update({'_size_chunk':_size_type+-_size_type%dict_type['_align']*_padding})
            return dict_type.get('_size_chunk')
        for k, v in dbuff.items():
            if type(v) is dict:
                tp = ids2types.get(v.get('_type_id', -1), '')
                if tp:
                    v.update({'_type':tp})
                    _findDerivedTypes(self, v, padding)
        for v in derived_types.values():
            for vv in v.values():
                if type(vv) is dict and vv.get('_type') in derived_types:
                    vv.setdefault('_size_chunk', derived_types[vv['_type']].get('_size_chunk'))
        for head, symbol in commons.items():
            dict_common = {}
            while indices2entries.get(head) in dbuff:
                dict_common.update({indices2entries[head]:dbuff[indices2entries[head]]})
                head = chains.get(head)
            _findDerivedTypes(self, dict_common, padding)
            for v in dict_common.values():
                if type(v) is dict and '_offset' in v:
                    v.update({'_block_symbol':symbol, '_block_offset':v.pop('_offset')})
        symtree = re.search(r"\(([^()]*)\)$", sbuff)
        public  = { k.lower(): i for k, i in re.findall(r"'(\w+)' 0 (\d+)", symtree.group(1) if symtree else '') }
        symbols = dict(re.findall(r"[( ](\d+) '(\w+)' '[^']*' '[^']*' \d+ \(\(", sbuff))
        entries = dict(dbuff)
        inst    = dict(_instances_derived_types)
        for k, i in public.items():
            v = indices2entries.get(int(i))
            if k != v and type(entries.get(v)) is dict and (entries[v].get('_is_var') or entries[v].get('_is_const')):
                dbuff.update({k:dict(entries[v], _block_symbol=entries[v].get('_block_symbol', f'__{entries[v]["_module"]}_MOD_{symbols[i]}'))})
                if v in inst:
                    _instances_derived_types.update({k:inst[v]})
                else:
                    _instances_derived_types.pop(k, None)
        for k in [ k for k, v in dbuff.items() if type(v) is dict and (v.get('_is_var') or v.get('_is_const')) and k not in public ]:
            dbuff.pop(k)
        if debug:
            _printSummary(dbuff)
        dbuff.update({'_filename':modpath})
        object.__setattr__(self.modules, dbuff['_name'], dbuff)
        return dbuff
    def _parseModuleIntel(self, modpath, padding=True, debug=False):
        basename = utils.fileutils.getBaseName(path.basename(modpath))
        INTEL_TYPES = {  0: (c_bool    ,  1),
                         1: (c_bool    ,  2),
                         2: (c_bool    ,  4),
                         3: (c_bool    ,  8),
                         5: (c_byte    ,  1),
                         6: (c_short   ,  2),
                         7: (c_int     ,  4),
                         8: (c_long    ,  8),
                         9: (c_float   ,  4),
                        10: (c_double  ,  8),
                        12: (c_complex4,  8),
                        13: (c_complex8, 16)
                      }
        INTEL_CODE_POS = { 13: 64, 18: 72, 23: 76, 15: 80, 20: 89, 25: 92, 45: 89 }
        with open(modpath, 'rb') as fp:
            data = fp.read()
        refs = {}
        pos  = struct.unpack_from('<I', data, 4)[0]
        for _ in range(struct.unpack_from('<I', data, 8)[0]):
            nbytes, vref, rsize, _ = struct.unpack_from('<4I', data, pos)
            refs[data[pos+16:pos+nbytes-1].decode('ascii', errors='replace').lower()] = (vref, rsize)
            pos += nbytes
        src_start = refs['fn#fn'][0] + 8
        src_file  = data[src_start:data.index(b'\x00', src_start)].decode('ascii', errors='replace')
        def _readName(pos):
            return data[pos+1:data.index(b'\x00', pos)].decode('ascii', errors='replace').lower()
        def _readConst(pos, code):
            nchar = struct.unpack_from('<q', data, pos+16)[0]
            if code == 14:
                return data[pos+41:pos+40+nchar]
            ctype, nbytes = INTEL_TYPES[code]
            if ctype in [ c_complex4, c_complex8 ]:
                return complex(*struct.unpack_from('<2f' if nbytes == 8 else '<2d', data, pos+24))
            if ctype in [ c_float, c_double ]:
                return struct.unpack_from('<f' if nbytes == 4 else '<d', data, pos+24)[0]
            value = struct.unpack_from('<q', data, pos+24)[0]
            return bool(value) if ctype is c_bool else value
        def _readTokens(vref, pos, end):
            tokens = []
            while pos < end - 3:
                op = struct.unpack_from('<H', data, pos)[0]
                if op == 0x170:
                    tokens.append(('i', struct.unpack_from('<q', data, pos+4)[0]))
                    pos += 12
                elif op == 0x16e:
                    node = vref + ((pos - vref + 12) & ~7)
                    tokens.append(('n', node, data[pos+2]))
                    pos = node + 40 + struct.unpack_from('<q', data, node+16)[0]
                elif op in [ 0x154, 0x157, 0x158 ] and data[pos+2] == 0x16:
                    tokens.append((op,))
                    pos = data.index(b'\x00', pos+3) + 6
                elif op in [ 0x2, 0x3, 0x126, 0x154, 0x157, 0x168 ]:
                    tokens.append((op,))
                    pos += 4
                else:
                    break
            return tokens
        def _readDims(entry, tokens, rank, count):
            lbound, extent, k = [], [], 1
            while len(extent) < rank and k < len(tokens):
                if tokens[k][0] == 0x126 and k + 2 < len(tokens):
                    lbound.append(tokens[k+1][1])
                    extent.append(tokens[k+2][1] - tokens[k+1][1] + 1)
                    k += 3
                elif tokens[k][0] == 'i':
                    lbound.append(1)
                    extent.append(tokens[k][1])
                    k += 1
                else:
                    k += 1
            entry['_ndims'] = rank
            if len(extent) == rank and prod(extent) == count:
                entry['_dim']    = tuple(extent)
                entry['_lbound'] = tuple(lbound)
        def _readEntry(entry, vref, rsize, tc, flags):
            if tc in [ 12, 22 ]:
                entry['_type']    = c_char_p
                entry['_is_char'] = True
                entry['_length']  = struct.unpack_from('<Q', data, vref+64)[0]
            elif tc in [ 14, 16, 24, 26 ]:
                entry['_type']       = _readName({ 14: data.index(b'#', vref+72), 16: data.rfind(b'#', vref, vref+rsize), 24: vref+88, 26: vref+96 }[tc])
                entry['_size_chunk'] = struct.unpack_from('<Q', data, vref+{ 14: 64, 16: 72, 24: 64, 26: 80 }[tc])[0]
                if tc in [ 24, 26 ]:
                    entry['_is_derived'] = True
            elif tc in [ 43, 46 ]:
                entry['_type']    = c_char_p
                entry['_is_char'] = True
                entry['_length']  = struct.unpack_from('<Q', data, vref+(72 if tc == 43 else 80))[0]
            elif tc in INTEL_CODE_POS:
                code = data[vref+INTEL_CODE_POS[tc]]
                if code == 14:
                    entry['_type']    = c_char_p
                    entry['_is_char'] = True
                    entry['_length']  = struct.unpack_from('<Q', data, vref+72)[0]
                elif code in INTEL_TYPES:
                    entry['_type'], entry['_nbytes'] = INTEL_TYPES[code]
            if entry.get('_is_char') and not entry['_length'] and (data[vref+15] & 0x10 or flags & 0x8):
                entry['_is_deferred_char'] = True
            if data[vref+15] & 0x10:
                entry['_is_pointer'] = True
            if flags & 0x8:
                entry['_is_allocatable'] = True
            if flags & 0x40000:
                entry['_is_deferred'] = True
                entry['_ndims']       = data[vref+(93 if tc in [ 25, 26, 46 ] else 81)]
                entry['_desc_spec']   = _INTEL_DESC_SPEC
            elif tc in [ 15, 16, 20, 25, 26, 43, 45, 46 ]:
                start = { 20: 96, 25: 96, 45: 96, 46: 96, 26: data.index(b'\x00', vref+96) + 5 - vref }.get(tc, 88)
                _readDims(entry, _readTokens(vref, vref+start, vref+rsize), data[vref+{ 20: 88, 25: 93, 26: 93, 45: 88, 46: 93 }.get(tc, 81)], struct.unpack_from('<Q', data, vref+64)[0])
            elif flags & 0x8:
                entry['_is_pointer'] = True
            if tc == 22 and (entry.get('_is_pointer') or entry.get('_is_deferred_char')):
                entry['_is_deferred'] = True
            return entry
        types  = {}
        scoped = { _readName(data.rfind(b'#', vref, vref+rsize)) for name, (vref, rsize) in refs.items() if 0 < vref < len(data) - 72 and data[vref] in [ 14, 16 ] and data[vref+63] in [ 0x12, 0x13 ] and name.partition('+')[0].replace('_', '').isalnum() }
        for name, (vref, rsize) in refs.items():
            tname = name.partition('+')[0]
            if ('%' not in tname or tname in scoped) and 0 < vref < len(data) - 72 and struct.unpack_from('<I', data, vref)[0] == 11 and data[vref+63] == 0x27:
                types[tname] = {'_is_derived': True, '_type_id': struct.unpack_from('<I', data, vref+56)[0], '_desc_spec': _INTEL_DESC_SPEC, '_size_chunk': struct.unpack_from('<Q', data, vref+64)[0]}
        for name, (vref, rsize) in refs.items():
            tname, _, mname = name.partition('+')[0].rpartition('%')
            if tname not in types or not mname or '%' in mname or data[vref+63] != 0x1f:
                continue
            tc    = struct.unpack_from('<I', data, vref)[0]
            flags = struct.unpack_from('<I', data, vref+8)[0]
            if tc in [ 35, 37 ]:
                pos = vref + (88 if tc == 37 else 80)
                for _ in range(struct.unpack_from('<I', data, vref+76)[0]):
                    pos = data.index(b'\x00', pos) + 5
                offset = struct.unpack_from('<Q', data, pos+2)[0]
                if offset < types[tname]['_size_chunk']:
                    types[tname][mname] = {'_offset': offset, '_type': c_void_p, '_nbytes': 8, '_is_proc': True}
            elif tc in [ 49, 52 ]:
                types[tname][mname] = {'_type': '_tb_procedure'}
            elif tc in [ 22, 23, 24, 25, 26, 46 ]:
                member = _readEntry({'_offset': struct.unpack_from('<Q', data, vref+(64 if tc == 23 else 72))[0]}, vref, rsize, tc, flags)
                if '_type' in member:
                    types[tname][mname] = member
        commons = {}
        for name, (vref, rsize) in refs.items():
            if '!' in name and '%' not in name and struct.unpack_from('<I', data, vref)[0] == 2 and data[vref+63] == 0x6:
                pos = vref + 88
                for _ in range(struct.unpack_from('<I', data, vref+72)[0]):
                    commons[_readName(pos)] = name.partition('!')[2] + '_'
                    pos = data.index(b'\x00', pos) + 5
        dbuff = self._DL_MOD(self, {'_name': basename})
        dbuff['_title'] = f'Intel module from {path.basename(src_file)}'
        dbuff.update(types)
        _inst_dt = {}
        vref, rsize     = refs.get(f'uapp({basename}', (0, 0))
        access_list     = data[vref+16:vref+rsize].decode('ascii', errors='replace').lower().split('\x00')
        default_private = bool(vref) and struct.unpack_from('<I', data, vref+4)[0] == 1
        for name, (vref, rsize) in refs.items():
            vn, _, origin = name.partition('+')
            if not vn.replace('_', '').isalnum() or not 0 < vref < len(data) - 72 or (vn in access_list) != default_private:
                continue
            tc    = struct.unpack_from('<I', data, vref)[0]
            flags = struct.unpack_from('<I', data, vref+8)[0]
            if tc in [ 32, 35, 37 ] and data[vref+40] & 0x40:
                e = {'_index': 0, '_is_var': True, '_is_proc': True, '_type': c_void_p, '_nbytes': 8}
            elif tc in [ 12, 13, 14, 15, 16, 18, 20, 43, 45 ] and data[vref+63] in [ 0x12, 0x13 ]:
                e = _readEntry({'_index': 0, '_is_const' if data[vref+63] == 0x12 else '_is_var': True}, vref, rsize, tc, flags)
            else:
                continue
            if origin:
                e['_module'], _, orig = origin.partition('=')
                if orig:
                    e['_block_symbol'] = f'{e["_module"]}_mp_{orig}_'
                    e['_block_offset'] = 0
            if tc in [ 18, 20, 45 ]:
                e['_block_symbol'] = commons.get(vn, '')
                e['_block_offset'] = struct.unpack_from('<Q', data, vref+(64 if tc == 18 else 80))[0]
            if data[vref+39] & 0x2:
                e['_block_symbol'] = _readConst(vref + ((data.rfind(b'\x6e\x01\x0e\x00', vref, vref+rsize) - vref + 12) & ~7), 14).decode('latin-1')
                e['_block_offset'] = 0
            if isinstance(e.get('_type'), str):
                _inst_dt[vn] = e['_type']
            if e.get('_is_const') and tc in [ 12, 13 ] and '_type' in e:
                value = _readConst(vref+80, 14 if tc == 12 else data[vref+64])
                e['_value'] = value.decode('latin-1') if tc == 12 else value
            elif e.get('_is_const') and tc == 15 and '_type' in e:
                tokens = _readTokens(vref, vref+136, vref+rsize)
                if (0x168,) in tokens:
                    nodes = [ t for t in tokens[:tokens.index((0x168,))] if t[0] == 'n' ]
                    tail  = tokens[tokens.index((0x168,)):]
                    _readDims(e, tail[tail.index((0x3,))+1:], data[vref+81], len(nodes))
                    if '_dim' in e and len(nodes) == struct.unpack_from('<Q', data, vref+64)[0]:
                        e['_value'] = array([ _readConst(t[1], t[2]) for t in nodes ], dtype=bool if e['_type'] is c_bool else getTypestr(e)).reshape(e['_dim'][::-1])
            elif e.get('_is_const') and tc == 16:
                tokens = _readTokens(vref, vref+136, vref+rsize)
                if (0x168,) in tokens:
                    tail = tokens[len(tokens)-1-tokens[::-1].index((0x168,)):]
                    _readDims(e, tail[tail.index((0x3,))+1:], data[vref+81], struct.unpack_from('<Q', data, vref+64)[0])
            dbuff[vn] = e
        self._instances_derived_types.update({basename: _inst_dt})
        dt = {k: v for k, v in dbuff.items() if isinstance(v, dict) and v.get('_is_derived')}
        self._derived_types.update({basename: dt})
        dbuff.update({'_filename': modpath})
        object.__setattr__(self.modules, dbuff['_name'], dbuff)
        return dbuff
    def _parseModuleLLVM(self, modpath, padding=True, debug=False):
        basename = utils.fileutils.getBaseName(path.basename(modpath))
        LLVM_TYPES = { 'integer(1)'     : (c_byte,      1),
                       'integer(2)'     : (c_short,     2),
                       'integer(4)'     : (c_int,       4),
                       'integer(8)'     : (c_long,      8),
                       'integer(16)'    : (None,       16),
                       'real(2)'        : (None,        2),
                       'real(3)'        : (None,        2),
                       'real(4)'        : (c_float,     4),
                       'real(8)'        : (c_double,    8),
                       'real(10)'       : (None,       16),
                       'real(16)'       : (None,       16),
                       'logical(1)'     : (c_bool,      1),
                       'logical(2)'     : (c_bool,      2),
                       'logical(4)'     : (c_bool,      4),
                       'logical(8)'     : (c_bool,      8),
                       'complex(2)'     : (None,        4),
                       'complex(3)'     : (None,        4),
                       'complex(4)'     : (c_complex4,  8),
                       'complex(8)'     : (c_complex8, 16),
                       'complex(10)'    : (None,       32),
                       'complex(16)'    : (None,       32),
                       'type(c_ptr)'    : (c_void_p,    8),
                       'type(c_funptr)' : (c_void_p,    8),
                       'procedure'      : (c_void_p,    8) }
        DESC_BASE = 24
        DESC_PER_DIM = 24
        DESC_ADDENDUM = 16
        def _desc_size(ndims, is_derived=False):
            sz = DESC_BASE + ndims * DESC_PER_DIM
            if is_derived:
                sz += DESC_ADDENDUM
            return sz
        def _align(offset, alignment):
            r = offset % alignment
            return offset + (alignment - r) if r else offset
        def _parse_dims(dim_str):
            dims = []
            lbs = []
            for d in dim_str.split(','):
                d = d.strip()
                if d == ':':
                    return None, None
                if ':' in d:
                    parts = d.split(':')
                    try:
                        lb = int(parts[0].split('_')[0])
                        ub = int(parts[1].split('_')[0])
                        dims.append(max(0, ub - lb + 1))
                        lbs.append(lb)
                    except ValueError:
                        return None, None
                else:
                    return None, None
            return (tuple(dims), tuple(lbs)) if dims else (None, None)
        def _readLiteral(sbuff, ctype):
            if sbuff.startswith('reshape('):
                sbuff = sbuff[8:sbuff.rindex('],shape=')+1]
            if sbuff.startswith('['):
                return [ _readLiteral(s, ctype) for s in re.findall(r'(?:\d+_)?"(?:[^"]|"")*"|\((?:[^()]|\([^()]*\))*\)|[^,]+', sbuff[sbuff.index('::')+2:-1]) ]
            if ctype is c_char_p:
                return re.fullmatch(r'(?:\d+_)?"((?:[^"]|"")*)"', sbuff).group(1).replace('""', '"').encode().decode('unicode_escape')
            if ctype is c_bool:
                return { '.true.': True, '.false.': False }[sbuff.rsplit('_', 1)[0]]
            if ctype in [ c_complex4, c_complex8 ]:
                return complex(*[ _readLiteral(s, c_double) for s in re.fullmatch(r'\(((?:\([^()]*\)|[^,()])+),((?:\([^()]*\)|[^,()])+)\)', sbuff).groups() ])
            if ctype in [ c_float, c_double ]:
                m_inf = re.fullmatch(r'\((-?[01])\._\d+/0\.\)', sbuff)
                return float({ '0': 'nan', '1': 'inf', '-1': '-inf' }[m_inf.group(1)] if m_inf else re.fullmatch(r'\(?([-+]?\d+\.\d*(?:e[-+]?\d+)?)_\d+\)?', sbuff).group(1))
            return int(re.fullmatch(r'\(?([-+]?\d+)_\d+\)?', sbuff).group(1))
        def _findUsedModule(mod):
            for d in [ path.dirname(modpath) ] + getattr(self, '_moddir', []):
                if mod not in vars(self.modules) and path.isfile(path.join(d, mod+'.mod')):
                    try:
                        self.parseModule(path.join(d, mod+'.mod'))
                    except RuntimeError:
                        pass
            return vars(self.modules).get(mod, {})
        def _findTypeEntry(tname):
            if isinstance(dbuff.get(tname), dict) and dbuff[tname].get('_is_derived'):
                return dbuff[tname]
            if (tname in uses or submodule) and tname not in resolved:
                mod, remote = uses[tname] if tname in uses else (submodule[0], tname)
                _findUsedModule(mod)
                resolved[tname] = self._derived_types.get(mod, {}).get(remote)
                if resolved[tname]:
                    types_ext.update({ k: v for k, v in self._derived_types[mod].items() if k not in types_ext })
            return resolved.get(tname)
        with open(modpath, 'r', encoding='utf-8-sig') as fp:
            lines = fp.readlines()
        dbuff = self._DL_MOD(self, {'_name': basename})
        dbuff['_title'] = f'Flang module from {lines[0].strip()}'
        types2ids   = {}
        ids2types   = {}
        types2sizes = {}
        type_defs   = {}
        parents     = {}
        types_ext   = {}
        resolved    = {}
        uses        = {}
        private     = set()
        commons     = []
        submodule   = None
        depth       = 0
        _inst_dt    = {}
        in_type     = None
        type_members = []
        re_decl = re.compile(
            r'^(?:(?:type|class)\((\w+|\*)\)|(\w+\(\d+\)|procedure\((?:[^()]|\([^()]*\))*\)))'
            r'((?:,\w+(?:\([^)]*\))?)*)'
            r'::'
            r'(\w+)'
            r'(?:\(([^)]*)\))?'
            r'(?:=>NULL\(\))?'
            r'(?:=(.*))?$'
        )
        re_char = re.compile(
            r'^character\((\d+|\*)(?:_\d+)?,(\d+)\)'
            r'((?:,\w+(?:\([^)]*\))?)*)'
            r'::'
            r'(\w+)'
            r'(?:\(([^)]*)\))?'
            r'(?:=>NULL\(\))?'
            r'(?:=(.*))?$'
        )
        re_char_deferred = re.compile(
            r'^character\(:,\d+\)'
            r'((?:,\w+)*)'
            r'::'
            r'(\w+)'
        )
        module_vars = []
        for line in lines[1:]:
            line = line.strip()
            if line.startswith('interface') or line.startswith('abstract interface'):
                depth += 1
            elif line == 'end interface':
                depth -= 1
                continue
            if depth:
                continue
            if line.startswith('private::'):
                private.update(line[9:].split(','))
            elif ',private' in line.partition('::')[0] and not in_type:
                private.add(re.match(r'\w*', line.partition('::')[2]).group(0))
            m_use = re.match(r'use (\w+),only:(\w+)(?:=>(\w+))?$', line)
            if m_use:
                uses[m_use.group(2)] = (m_use.group(1), m_use.group(3) or m_use.group(2))
                continue
            m_com = re.match(r'common/(\w*)/(.*)$', line)
            if m_com:
                commons.append((f'{m_com.group(1)}_' if m_com.group(1) else '__BLNK__', m_com.group(2).split(',')))
                continue
            m_sub = re.match(r'submodule\((\w+)(?::\w+)?\) (\w+)$', line)
            if m_sub:
                submodule = (m_sub.group(1), f'_QM{m_sub.group(1)}S{m_sub.group(2)}')
                continue
            if not line or line.startswith('!') or line.startswith('intrinsic') or line.startswith('private'):
                continue
            if line.startswith('contains'):
                if in_type:
                    continue
                break
            if line.startswith('generic') or line.startswith('final') or line == 'sequence' or line.startswith('procedure') and 'pointer' not in line.split('::')[0].split(','):
                continue
            if line.startswith('type,') or line.startswith('type ::') or line.startswith('type::'):
                tname = line.split('::')[-1].strip().lower()
                in_type = tname
                type_members = []
                m_ext = re.search(r',extends\((\w+)\)', line)
                if m_ext:
                    parents[tname] = m_ext.group(1).lower()
                continue
            if line == 'end type':
                if in_type:
                    type_defs[in_type] = type_members
                in_type = None
                type_members = []
                continue
            if line.startswith('module ') or line.startswith('end'):
                continue
            m_char_def = re_char_deferred.match(line)
            if m_char_def:
                attrs_str = m_char_def.group(1)
                name = m_char_def.group(2).lower()
                is_ptr = ',pointer' in attrs_str
                is_alloc = ',allocatable' in attrs_str
                mem = { 'name'            : name,
                        'ctype'           : c_char_p,
                        'size'            : 0,
                        'kind'            : 1,
                        'align'           : 1,
                        'is_char'         : True,
                        'is_deferred_char': True,
                        'char_len'        : 0,
                        'ndims'           : 0,
                        'dim'             : None,
                        'is_pointer'      : is_ptr,
                        'is_alloc'        : is_alloc,
                        'is_deferred'     : is_ptr or is_alloc,
                        'is_derived'      : False,
                        'is_proc'         : False,
                        'derived'         : '',
                        'is_target'       : False
                      }
                after_name = line.split('::')[1] if '::' in line else ''
                if '(:' in after_name:
                    ndims = after_name.split('(')[1].split(')')[0].count(':')
                    mem['ndims'] = ndims
                    mem['is_deferred'] = True
                if in_type:
                    type_members.append(mem)
                else:
                    module_vars.append(mem)
                continue
            m_char = re_char.match(line)
            if m_char:
                char_len = int(m_char.group(1)) if m_char.group(1) != '*' else None
                attrs_str = m_char.group(3)
                name = m_char.group(4).lower()
                dim_str = m_char.group(5)
                is_ptr = ',pointer' in attrs_str
                is_alloc = ',allocatable' in attrs_str
                is_target = ',target' in attrs_str
                is_param = ',parameter' in attrs_str
                bind_c = re.search(r',bind\(c(?:,name="(\w+)")?\)', attrs_str)
                dim, lbound = _parse_dims(dim_str) if dim_str else (None, None)
                ndims = len(dim) if dim else (dim_str.count(':') if dim_str and ':' in dim_str else 0)
                is_deferred = is_alloc or is_ptr if ndims else False
                mem = { 'name'            : name,
                        'ctype'           : c_char_p if m_char.group(2) == '1' else None,
                        'size'            : (char_len or 0)*int(m_char.group(2)),
                        'kind'            : 1,
                        'align'           : int(m_char.group(2)),
                        'is_char'         : True,
                        'is_deferred_char': False,
                        'char_len'        : char_len,
                        'ndims'           : ndims,
                        'dim'             : dim,
                        'lbound'          : lbound,
                        'is_pointer'      : is_ptr,
                        'is_alloc'        : is_alloc,
                        'is_deferred'     : is_deferred,
                        'is_derived'      : False,
                        'is_proc'         : False,
                        'derived'         : '',
                        'bind_c'          : (bind_c.group(1) or name) if bind_c else '',
                        'is_target'       : is_target,
                        'is_const'        : is_param,
                        'value'           : m_char.group(6)
                       }
                if in_type:
                    type_members.append(mem)
                else:
                    module_vars.append(mem)
                continue
            m = re_decl.match(line)
            if m:
                derived_name = (m.group(1) or '').lower()
                prim_type = (m.group(2) or f'type({derived_name})').lower()
                if prim_type.startswith('procedure'):
                    prim_type = 'procedure'
                attrs_str = m.group(3) or ''
                name = m.group(4).lower()
                dim_str = m.group(5)
                is_ptr = ',pointer' in attrs_str
                is_alloc = ',allocatable' in attrs_str
                is_target = ',target' in attrs_str
                is_param = ',parameter' in attrs_str
                is_save = ',save' in attrs_str
                bind_c = re.search(r',bind\(c(?:,name="(\w+)")?\)', attrs_str)
                dim, lbound = _parse_dims(dim_str) if dim_str else (None, None)
                ndims = len(dim) if dim else (dim_str.count(':') if dim_str and ':' in dim_str else 0)
                is_deferred = (is_alloc or is_ptr) if ndims else False
                if prim_type in LLVM_TYPES:
                    ctype, sz = LLVM_TYPES[prim_type]
                    is_derived = False
                    derived_name = ''
                elif derived_name:
                    ctype = derived_name if derived_name != '*' else None
                    sz = types2sizes.get(derived_name, 8)
                    is_derived = True
                else:
                    if in_type:
                        type_members.append(None)
                    continue
                mem = { 'name'       : name,
                        'ctype'      : ctype,
                        'size'       : sz,
                        'kind'       : sz,
                        'align'      : sz // 2 if prim_type.startswith('complex') else sz,
                        'is_char'    : False,
                        'char_len'   : 0,
                        'ndims'      : ndims,
                        'dim'        : dim,
                        'lbound'     : lbound,
                        'is_pointer' : is_ptr,
                        'is_alloc'   : is_alloc,
                        'is_deferred': is_deferred or (is_ptr and not dim and is_derived),
                        'is_derived' : is_derived,
                        'is_proc'    : prim_type == 'procedure',
                        'derived'    : derived_name,
                        'bind_c'     : (bind_c.group(1) or name) if bind_c else '',
                        'is_target'  : is_target,
                        'is_const'   : is_param,
                        'value'      : m.group(6)
                      }
                if is_ptr and not ndims and not is_derived:
                    mem['is_deferred'] = False
                if in_type:
                    type_members.append(mem)
                else:
                    module_vars.append(mem)
                continue
            if in_type:
                type_members.append(None)
        for tname, members in type_defs.items():
            if None in members:
                continue
            offset = 0
            maxalign = 1
            entry = { '_is_derived': True,
                      '_type_id'   : id(tname),
                      '_desc_spec' : _LLVM_DESC_SPEC
                    }
            if tname in parents:
                pe = _findTypeEntry(parents[tname])
                if pe is None:
                    continue
                entry.update({ k: v for k, v in pe.items() if isinstance(v, dict) })
                entry[parents[tname]] = { '_offset'    : 0,
                                          '_type'      : parents[tname],
                                          '_is_derived': True,
                                          '_size_chunk': pe['_size_chunk'] }
                offset = pe['_size_chunk']
                maxalign = pe['_align']
            for mem in members:
                name = mem['name']
                te = _findTypeEntry(mem['derived']) if mem['is_derived'] and mem['ctype'] else None
                if mem['is_proc']:
                    msz, align = 8, 8
                elif mem['is_deferred'] or mem['is_pointer'] or mem['is_alloc']:
                    msz, align = _desc_size(mem['ndims'], is_derived=mem['is_derived']), 8
                elif mem['ndims'] and not mem['dim'] or mem['is_derived'] and te is None:
                    break
                elif mem['is_derived']:
                    msz, align = te['_size_chunk']*prod(mem['dim'] or ()), te['_align']
                else:
                    msz, align = mem['size']*prod(mem['dim'] or ()), mem['align']
                offset = _align(offset, align)
                maxalign = max(maxalign, align)
                if mem['ctype'] is None or mem['is_derived'] and te is None and mem['derived'] not in type_defs:
                    offset += msz
                    continue
                d = {'_offset': offset}
                if mem['is_char']:
                    d['_is_char'] = True
                    d['_type'] = c_char_p
                    d['_length'] = mem['char_len']
                    d['_size'] = mem.get('size', mem['char_len'])
                    d['_stride'] = mem.get('size', mem['char_len'])
                    if mem.get('is_deferred_char'):
                        d['_is_deferred_char'] = True
                        d['_size'] = 8
                        d['_stride'] = 8
                elif mem['is_derived']:
                    d['_type'] = mem['derived']
                    d['_is_derived'] = True
                    d['_type_id'] = types2ids.get(mem['derived'], 0)
                    d['_size'] = mem['size']
                    d['_stride'] = 8
                    d['_size_chunk'] = te['_size_chunk'] if te else mem['size']
                else:
                    d['_type'] = mem['ctype']
                    d['_size'] = mem['size']
                    d['_stride'] = mem['size']
                    d['_nbytes'] = mem['size']
                if mem['ndims']:
                    d['_ndims'] = mem['ndims']
                    if mem['dim']:
                        d['_dim'] = mem['dim']
                        d['_lbound'] = mem['lbound']
                    if mem['is_deferred']:
                        d['_is_deferred'] = True
                if (mem['is_pointer'] or mem['is_alloc'] and not mem['ndims']) and not mem['is_proc']:
                    d['_is_pointer'] = True
                if mem.get('is_deferred') and not mem.get('is_pointer') or mem['is_char'] and (mem['is_pointer'] or mem['is_alloc']):
                    d['_is_deferred'] = True
                if mem['is_proc']:
                    d['_is_proc'] = True
                entry[name] = d
                offset += msz
            else:
                total = _align(offset, maxalign)
                entry['_size_chunk'] = total
                entry['_align'] = maxalign
                types2sizes[tname] = total
                types2ids[tname] = id(tname)
                ids2types[id(tname)] = tname
                dbuff[tname] = entry
        for mem in module_vars:
            name = mem['name']
            if name in private:
                continue
            e = {'_index': 0}
            if mem.get('is_const'):
                e['_is_const'] = True
            else:
                e['_is_var'] = True
            if mem['ctype'] is None:
                pass
            elif mem['is_derived']:
                te = _findTypeEntry(mem['derived'])
                e['_type'] = uses[mem['derived']][1] if resolved.get(mem['derived']) else mem['derived']
                _inst_dt[name] = e['_type']
                e['_size_chunk'] = te['_size_chunk'] if te else 0
                if resolved.get(mem['derived']):
                    e['_type_module'] = uses[mem['derived']][0]
            elif mem['is_char']:
                if mem['char_len'] is not None:
                    e['_type'] = c_char_p
                    e['_is_char'] = True
                    e['_length'] = mem['char_len']
            else:
                e['_type'] = mem['ctype']
                e['_nbytes'] = mem['size']
            if mem['is_pointer'] or mem.get('is_alloc') and not mem['ndims']:
                e['_is_pointer'] = True
            if mem.get('is_alloc'):
                e['_is_allocatable'] = True
            if mem['is_target']:
                e['_is_target'] = True
            if mem.get('is_deferred_char'):
                e['_is_deferred_char'] = True
            if mem['is_proc']:
                e['_is_proc'] = True
            if mem.get('bind_c'):
                e['_block_symbol'] = mem['bind_c']
            elif submodule:
                e['_block_symbol'] = f'{submodule[1]}E{"C" if mem.get("is_const") else ""}{name}'
            if mem['ndims']:
                e['_ndims'] = mem['ndims']
                if mem['dim']:
                    e['_dim'] = mem['dim']
                    e['_lbound'] = mem['lbound']
                if mem['is_deferred']:
                    e['_is_deferred'] = True
                    e['_desc_spec'] = _LLVM_DESC_SPEC
            if mem.get('is_const'):
                try:
                    value = _readLiteral(mem['value'], c_char_p if mem['is_char'] else mem['ctype'])
                    if mem['is_char'] and mem['ctype'] and mem['char_len'] is None and not mem['ndims']:
                        e.update({ '_type': c_char_p, '_is_char': True, '_length': len(value) })
                    if mem['ndims']:
                        e['_value'] = array([ v.encode('latin-1') for v in value ] if mem['is_char'] else value, dtype=bool if mem['ctype'] is c_bool else getTypestr(e)).reshape(mem['dim'][::-1])
                    else:
                        e['_value'] = value.encode('latin-1').decode() if mem['is_char'] else value
                except (AttributeError, KeyError, TypeError, ValueError):
                    pass
            dbuff[name] = e
        for blk, names in commons:
            offset = 0
            for name in names:
                mem = next((m for m in module_vars if m['name'] == name), None)
                te = _findTypeEntry(mem['derived']) if mem and mem['is_derived'] else None
                if mem is None or mem['is_derived'] and te is None:
                    break
                msz, align = (te['_size_chunk'], te['_align']) if te else (mem['size'], mem['align'])
                offset = _align(offset, align)
                dbuff.get(name, {}).update({ '_block_symbol': blk, '_block_offset': offset })
                offset += msz*prod(mem['dim'] or ())
        for local, (mod, remote) in uses.items():
            if local in private or local in dbuff:
                continue
            ve = _findUsedModule(mod).get(remote)
            if isinstance(ve, dict) and (ve.get('_is_var') or ve.get('_is_const')):
                dbuff[local] = dict(ve, _module=ve.get('_module', mod), _block_symbol=ve.get('_block_symbol') or f'_QM{mod}E{"C" if ve.get("_is_const") else ""}{remote}')
                if remote in self._instances_derived_types.get(mod, {}):
                    _inst_dt[local] = self._instances_derived_types[mod][remote]
                    dbuff[local]['_type_module'] = ve.get('_type_module', mod)
            else:
                _findTypeEntry(local)
        for k, v in dbuff.items():
            if isinstance(v, dict) and v.get('_is_derived'):
                for kk, vv in v.items():
                    if isinstance(vv, dict) and vv.get('_is_derived'):
                        dn = vv.get('_type', '')
                        if isinstance(dn, str) and dn in dbuff:
                            vv['_size_chunk'] = dbuff[dn].get('_size_chunk', vv.get('_size', 8))
        self._instances_derived_types.update({basename: _inst_dt})
        dt = {k: v for k, v in dbuff.items() if isinstance(v, dict) and v.get('_is_derived')}
        dt.update({ k: v for k, v in resolved.items() if v and k not in dt })
        dt.update({ k: v for k, v in types_ext.items() if k not in dt })
        self._derived_types.update({basename: dt})
        dbuff.update({'_filename': modpath})
        object.__setattr__(self.modules, dbuff['_name'], dbuff)
        return dbuff
    def _parseModuleNV(self, modpath, padding=True, debug=False):
        basename = utils.fileutils.getBaseName(path.basename(modpath))
        NV_DTYPES          = {4: c_byte, 5: c_short, 6: c_int, 7: c_long, 9: c_float, 10: c_double, 13: c_complex4, 14: c_complex8, 16: c_bool, 17: c_bool, 18: c_bool, 19: c_bool, 22: c_char_p}
        NV_DTYPE_SIZES     = {4: 1, 5: 2, 6: 4, 7: 8, 9: 4, 10: 8, 13: 8, 14: 16, 16: 1, 17: 2, 18: 4, 19: 8, 22: 1}
        NV_DEFERRED_FLAG   = 0x10000000
        NV_POINTER_FLAG    = 0x00001000
        NV_COMPILER_FLAG   = 0x40000000
        NV_ALLOC_FLAG      = 0x00200000
        NV_EQUIV_FLAG      = 0x00010000
        NV_DTYPES[52]      = c_char_p
        NV_DTYPE_SIZES[52] = 8
        NV_ATTR_POINTER    = 0x14
        NV_ATTR_ALLOC      = 0x40
        NV_ATTR_TARGET     = 0x08
        NV_ATTR_BINDC      = 0x10000
        NV_CONSTS          = {610: 0, 612: 1, 613: 0.0, 614: 1.0, 615: 2.0, 616: 0.5, 617: 0.0, 618: 1.0, 619: 2.0, 620: 0.5, 623: -0.0}
        NV_ASTS            = {2: 0, 3: 1, 10: 0, 11: 1}
        def _is_internal(name):
            return ('$' in name or name.startswith('._') or name.startswith('z_b_')
                    or name.startswith('z_c_') or name.startswith(f'_{basename}$')
                    or name.startswith(f'{basename}$'))
        with open(modpath, 'r') as fp:
            raw_lines = fp.readlines()
        _mod_size = sum(len(_l) for _l in raw_lines)
        header  = raw_lines[0].strip()
        version = header.split()[0]
        src_file = raw_lines[1].strip().split()[1] if len(raw_lines) > 1 else ''
        d_recs, s_recs, a_recs, r_recs = {}, {}, {}, {}
        i = 0
        while i < len(raw_lines):
            ln = raw_lines[i].strip()
            if ln.startswith('D '):
                parts = ln.split()
                d_id  = int(parts[1])
                d_cls = int(parts[2])
                cont  = []
                j = i + 1
                while j < len(raw_lines) and raw_lines[j].startswith(' '):
                    cont.append([int(x) for x in raw_lines[j].split()])
                    j += 1
                rec = {'id'   : d_id,
                       'cls'  : d_cls,
                       'parts': parts,
                       'cont' : cont}
                if d_cls == 26:
                    rec['first_mem'] = int(parts[3])
                    rec['size']      = int(parts[4])
                    rec['type_sym']  = int(parts[5])
                elif d_cls == 23:
                    rec['elem']     = int(parts[3])
                    rec['ndims']    = int(parts[4])
                    rec['deferred'] = int(parts[7]) == 1 if len(parts) > 7 else False
                elif d_cls == 22:
                    rec['target'] = int(parts[3])
                elif d_cls == 20:
                    rec['target'] = int(parts[3])
                d_recs[d_id] = rec
                i = j
                continue
            elif ln.startswith('S '):
                parts = ln.split()
                if len(parts) < 13:
                    i += 1
                    continue
                s_id  = int(parts[1])
                s_cls = int(parts[2])
                name  = parts[-1]
                flags_str = parts[10]
                try:
                    flags = int(flags_str, 16)
                except ValueError:
                    flags = int(flags_str) if flags_str.lstrip('-').isdigit() else 0
                try:
                    attr = int(parts[11], 16) if parts[11] != 'A' else 0
                except (ValueError, IndexError):
                    attr = 0
                rec = { 'id'   : s_id,
                        'cls'  : s_cls,
                        'dtype': int(parts[6]),
                        'next' : int(parts[7]),
                        'scope': int(parts[8]),
                        'flags': flags,
                        'attr' : attr,
                        'f3'   : int(parts[3]),
                        'name' : name,
                        'parts': parts
                       }
                if s_cls in (5, 6, 7, 8):
                    rec['offset'] = int(parts[23])
                if s_cls == 5 and len(parts) > 26:
                    rec['owner_d'] = int(parts[26])
                if s_cls == 3 and len(parts) > 27:
                    try:    rec['value'] = int(parts[27])
                    except: rec['value'] = 0
                if len(parts) > 41:
                    rec['prev']   = int(parts[38])
                    rec['self']   = int(parts[39])
                    rec['mod_id'] = int(parts[41])
                s_recs[s_id] = rec
            elif ln.startswith('A '):
                parts = ln.split()
                a_id  = int(parts[1])
                a_cls = int(parts[2])
                if a_id not in a_recs:
                    rec = {'id' : a_id,
                           'cls': a_cls}
                    if a_cls == 2 and len(parts) > 7:
                        rec['s_ref'] = int(parts[7])
                    if a_cls == 15 and len(parts) > 9:
                        rec['elem'], rec['next'] = int(parts[8]), int(parts[9])
                    a_recs[a_id] = rec
            elif ln.startswith('R '):
                parts = ln.split()
                r_recs[int(parts[1])] = parts
            i += 1
        def _a_val(a_id):
            if a_id == 0:
                return 1
            a = a_recs.get(a_id)
            if a and a['cls'] == 2:
                sr = s_recs.get(a.get('s_ref', -1))
                if sr and sr['cls'] == 3:
                    return sr.get('value', None)
            if a is None and a_id >= 10:
                return a_id - 10
            return None
        def _resolve_char_len(d_id):
            d = d_recs.get(d_id)
            if not d:
                return 0
            if d['cls'] == 20:
                v = _a_val(d['target'])
                if v is not None and 1 <= v <= _mod_size:
                    return v
                d2 = d_recs.get(d['target'])
                if d2 and d2['cls'] == 20:
                    return _resolve_char_len(d2['id'])
            return 0
        def _resolve(dtype_ref, _depth=0):
            if _depth > 10:
                return None
            if dtype_ref in NV_DTYPES:
                return { 'ctype'      : NV_DTYPES[dtype_ref],
                         'size'       : NV_DTYPE_SIZES[dtype_ref],
                         'is_derived' : False,
                         'derived'    :'',
                         'ndims'      : 0,
                         'dim'        : None,
                         'is_deferred': False,
                         'is_char'    : dtype_ref in [ 52, 22 ],
                         'char_len'   : 0 if dtype_ref == 52 else (1 if dtype_ref == 22 else 0),
                         'align'      : NV_DTYPE_SIZES[dtype_ref] // (2 if dtype_ref in [ 13, 14 ] else 1)
                       }
            d = d_recs.get(dtype_ref)
            if not d:
                clen = _resolve_char_len(dtype_ref) if dtype_ref not in NV_DTYPES else 0
                if clen:
                    return { 'ctype'      : c_char_p,
                             'size'       : clen,
                             'is_derived' : False,
                             'derived'    : '',
                             'ndims'      : 0,
                             'dim'        : None,
                             'is_deferred': False,
                             'is_char'    : True,
                             'char_len'   : clen
                            }
                return None
            if d['cls'] == 26:
                ts = s_recs.get(d['type_sym'])
                tr = r_recs.get(d['type_sym'], [''] * 6)
                tn = ts['name'].lower() if ts else (tr[5].lower() or f'dtype_{dtype_ref}')
                return { 'ctype'      : tn,
                         'size'       : d['size'],
                         'is_derived' : True,
                         'derived'    : tn,
                         'ndims'      : 0,
                         'dim'        : None,
                         'is_deferred': False,
                         'is_char'    : False,
                         'char_len'   : 0,
                         'align'      : int(d['parts'][6]) + 1,
                         'module'     : tr[4].lower() or basename
                       }
            if d['cls'] == 23:
                ei = _resolve(d['elem'], _depth+1)
                if not ei:
                    clen = _resolve_char_len(d['elem'])
                    if clen:
                        ei = { 'ctype'      : c_char_p,
                               'size'       : clen,
                               'is_derived' : False,
                               'derived'    :'',
                               'ndims'      : 0,
                               'dim'        : None,
                               'is_deferred': False,
                               'is_char'    : True,
                               'char_len'   : clen
                             }
                    else:
                        return None
                ndims = d['ndims']
                is_def = d.get('deferred', False)
                dim = None
                lbound = None
                if not is_def and d['cont']:
                    dims, lbs = [], []
                    for cl in d['cont']:
                        if len(cl) >= 2:
                            lb = _a_val(cl[0])
                            ub = _a_val(cl[1])
                            if lb is not None and ub is not None:
                                dims.append(ub - lb + 1)
                                lbs.append(lb)
                            else:
                                dims = None
                                break
                    if dims and len(dims) == ndims:
                        dim = tuple(dims)
                        lbound = tuple(lbs)
                r = dict(ei)
                r['ndims'] = ndims
                r['dim'] = dim
                r['lbound'] = lbound
                r['is_deferred'] = is_def
                return r
            if d['cls'] == 22:
                return _resolve(d['target'], _depth+1)
            if d['cls'] == 29:
                return dict(_resolve(7), ctype=c_void_p, is_proc=True)
            if d['cls'] == 20:
                clen = _resolve_char_len(dtype_ref)
                if clen:
                    return { 'ctype'      : c_char_p,
                             'size'       : clen,
                             'is_derived' : False,
                             'derived'    : '',
                             'ndims'      : 0,
                             'dim'        : None,
                             'is_deferred': False,
                             'is_char'    : True,
                             'char_len'   : clen
                           }
                return _resolve(d['target'], _depth+1)
            return None
        def _readConstant(sid):
            if sid in NV_CONSTS:
                return NV_CONSTS[sid]
            c = s_recs.get(sid)
            di = _resolve(c['dtype']) if c and c['cls'] == 3 else None
            if not di:
                return None
            w = struct.pack('<II', int(c['parts'][27]) & 0xffffffff, int(c['parts'][26]) & 0xffffffff)
            if di['is_char']:
                return bytes(int(x, 16) for x in c['parts'][48:48+int(c['parts'][47])]).decode('latin-1')
            if di['ctype'] == c_complex8:
                return complex(_readConstant(int(c['parts'][26])), _readConstant(int(c['parts'][27])))
            if di['ctype'] == c_complex4:
                return complex(*struct.unpack('<ff', w[4:] + w[:4]))
            if di['ctype'] == c_bool:
                return bool(int(c['parts'][27]))
            if di['ctype'] in [ c_float, c_double ]:
                return struct.unpack({ 4: '<f', 8: '<d' }[di['size']], w[:di['size']])[0]
            return struct.unpack('<q', w)[0]
        def _readAstConstant(a_id):
            a = a_recs.get(a_id)
            return _readConstant(a['s_ref']) if a and a['cls'] == 2 else NV_ASTS.get(a_id)
        def _readAstList(a_id):
            vals = []
            while a_id:
                a = a_recs.get(a_id, {})
                v = a_recs.get(a.get('elem'), {})
                vals += _readAstList(a['elem']) if v.get('cls') == 15 else [ _readAstConstant(a.get('elem')) ]
                a_id = a.get('next', 0)
            return vals
        dbuff = self._DL_MOD(self, {'_name': basename})
        dbuff['_title'] = f'NVFORTRAN module {version} created from {src_file}'
        mod_sym = None
        for s in s_recs.values():
            if s['cls'] == 24:
                mod_sym = s
                break
        mod_id = mod_sym['id'] if mod_sym else 624
        types2ids, ids2types, types2sizes = {}, {}, {}
        for sid, s in s_recs.items():
            if s['cls'] != 25:
                continue
            tname = s['name'].lower()
            d = d_recs.get(s['dtype'])
            if not d or d['cls'] != 26:
                continue
            types2ids[tname]   = sid
            ids2types[sid]     = tname
            types2sizes[tname] = d['size']
            entry = { '_index'     : sid,
                      '_is_derived': True,
                      '_type_id'   : sid,
                      '_size_chunk': d['size'],
                      '_desc_spec' : _NV_DESC_SPEC
                    }
            cur = d['first_mem']
            visited = set()
            while cur and cur in s_recs and cur not in visited:
                visited.add(cur)
                m = s_recs[cur]
                mn = m['name'].lower()
                nxt = m['next']
                if _is_internal(mn) or m['cls'] in (8, 22, 11):
                    cur = nxt if nxt != 1 else 0
                    continue
                di = _resolve(m['dtype'])
                if not di:
                    cur = nxt if nxt != 1 else 0
                    continue
                fl       = m.get('flags', 0)
                at       = m.get('attr', 0)
                is_ptr   = (at & NV_ATTR_POINTER) == NV_ATTR_POINTER or bool(fl & NV_POINTER_FLAG)
                is_alloc = bool(at & NV_ATTR_ALLOC) and not is_ptr
                is_def   = bool(fl & NV_DEFERRED_FLAG)
                is_deferred_char = (di['ctype'] == c_char_p and di['char_len'] == 0
                                    and m.get('dtype') == 52)
                mem = { '_index' : m['id'],
                        '_offset': m.get('offset', 0) }
                if di['is_char']:
                    mem['_is_char'] = True
                    mem['_type']    = c_char_p
                    if is_deferred_char or di['char_len'] == 0:
                        mem['_is_deferred_char'] = True
                        mem['_length'] = 0
                        mem['_size']   = 8
                        mem['_stride'] = 8
                    else:
                        mem['_length'] = di['char_len']
                        mem['_size']   = di['char_len']
                        mem['_stride'] = di['char_len']
                    mem['_nbytes'] = mem['_size']
                elif di['is_derived']:
                    mem['_type']       = di['derived']
                    mem['_is_derived'] = True
                    mem['_type_id']    = types2ids.get(di['derived'], 0)
                    mem['_size']       = di['size']
                    mem['_stride']     = 8
                    mem['_size_chunk'] = di['size']
                else:
                    mem['_type']   = di['ctype']
                    mem['_size']   = di['size']
                    mem['_stride'] = di['size']
                    mem['_nbytes'] = di['size']
                if di.get('is_proc'):
                    mem['_is_proc'] = True
                if di['ndims'] or is_def:
                    nd = di['ndims'] or (1 if is_def else 0)
                    mem['_ndims'] = nd
                    if di.get('dim'):
                        mem['_dim'] = di['dim']
                        mem['_lbound'] = di['lbound']
                    if is_def or di.get('is_deferred'):
                        mem['_is_deferred'] = True
                if is_ptr or is_alloc and '_ndims' not in mem:
                    mem['_is_pointer'] = True
                if is_alloc:
                    mem['_is_deferred'] = True
                if is_def and not is_ptr:
                    mem['_is_deferred'] = True
                entry[mn] = mem
                cur = nxt if nxt != 1 else 0
            dbuff[tname] = entry
        _blk_offsets = {}
        def _findBlockOffsets(blk):
            if blk['id'] not in _blk_offsets:
                offs, off, cur = {}, 0, int(blk['parts'][26])
                head = cur
                while cur in s_recs and cur not in offs:
                    di = _resolve(s_recs[cur]['dtype'])
                    if not di or (di['ndims'] and not di['dim']):
                        break
                    if s_recs[cur]['flags'] & NV_EQUIV_FLAG:
                        offs[cur] = offs[head] + s_recs[cur]['offset'] - s_recs[head]['offset']
                    else:
                        al = max(di.get('align', 1), 1 << int(s_recs[cur]['parts'][5]))
                        offs[cur] = off = ceil(off/al)*al
                        off += di['size']*(prod(di['dim'] or (1,)) or 1)
                        head = cur
                    cur = s_recs[cur]['next']
                _blk_offsets[blk['id']] = offs
            return _blk_offsets[blk['id']]
        def _nv_block_info(s_rec):
            parts = s_rec.get('parts', [])
            if len(parts) <= 30:
                return None, 0
            block_id = int(parts[30]) if parts[30] != '0' else 0
            if not block_id:
                vn = s_rec['name'].lower()
                for cs in s_recs.values():
                    if cs['name'].lower() == vn + '$p' and len(cs.get('parts',[])) > 30:
                        bid = int(cs['parts'][30]) if cs['parts'][30] != '0' else 0
                        if bid:
                            b = s_recs.get(bid)
                            if b and b['cls'] == 11:
                                return _nv_block_info(cs)
                return None, 0
            blk = s_recs.get(block_id)
            if not blk or blk['cls'] != 11 or s_rec['id'] not in _findBlockOffsets(blk):
                return None, 0
            blk_name = blk['name'].replace('$', '_') + '_'
            sub_off = _findBlockOffsets(blk)[s_rec['id']]
            return blk_name, sub_off
        _inst_dt = {}
        for sid, s in s_recs.items():
            if s['cls'] in (6, 7) and s['scope'] == mod_id and not s['flags'] & 0x10:
                vn = s['name'].lower()
                if _is_internal(vn):
                    continue
                di = _resolve(s['dtype'])
                if not di:
                    continue
                e = { '_index': sid, '_is_var': True }
                if di['is_derived']:
                    e['_type']       = di['derived']
                    _inst_dt[vn]     = di['derived']
                    e['_size_chunk'] = di['size']
                    if di['module'] != basename:
                        e['_type_module'] = di['module']
                elif di['is_char']:
                    e['_type']    = c_char_p
                    e['_is_char'] = True
                    e['_length']  = di['char_len']
                    if not di['char_len']:
                        e['_is_deferred_char'] = True
                else:
                    e['_type'] = di['ctype']
                e['_nbytes'] = di['size']
                if di.get('is_proc'):
                    e['_is_proc'] = True
                fl = s.get('flags', 0)
                at = s.get('attr', 0)
                if (at & NV_ATTR_POINTER) == NV_ATTR_POINTER or (fl & NV_POINTER_FLAG):
                    e['_is_pointer'] = True
                if (at & NV_ATTR_ALLOC) == NV_ATTR_ALLOC and not e.get('_is_pointer'):
                    e['_is_pointer'] = True
                    e['_is_allocatable'] = True
                if (at & NV_ATTR_TARGET) == NV_ATTR_TARGET:
                    e['_is_target'] = True
                if di['ndims']:
                    e['_ndims'] = di['ndims']
                    if di.get('dim'):
                        e['_dim'] = di['dim']
                        e['_lbound'] = di['lbound']
                    if di.get('is_deferred') or (fl & NV_DEFERRED_FLAG):
                        e['_is_deferred'] = True
                        e['_desc_spec'] = dict(_NV_DESC_SPEC, esize_pos=5) if e.get('_is_allocatable') else _NV_DESC_SPEC
                blk_sym, blk_off = _nv_block_info(s)
                if at & NV_ATTR_BINDC:
                    blk_sym, blk_off = _readConstant(int(s['parts'][44])) or vn, 0
                if blk_sym:
                    e['_block_symbol'] = blk_sym
                    e['_block_offset'] = blk_off
                dbuff[vn] = e
            elif s['cls'] == 16 and s['scope'] == mod_id and not s['flags'] & 0x10:
                vn = s['name'].lower()
                if _is_internal(vn):
                    continue
                di = _resolve(s['dtype'])
                if not di:
                    continue
                e = {'_index': sid, '_is_const': True}
                if di['is_char']:
                    e['_type'] = c_char_p
                    e['_is_char'] = True
                    e['_length'] = di['char_len']
                else:
                    e['_type'] = di['ctype']
                if di['is_derived']:
                    _inst_dt[vn] = di['derived']
                    if di['module'] != basename:
                        e['_type_module'] = di['module']
                e['_nbytes'] = di['size']
                if di['ndims']:
                    e['_ndims'] = di['ndims']
                    if di.get('dim'):
                        e['_dim'] = di['dim']
                        e['_lbound'] = di['lbound']
                try:
                    vals = _readAstList(int(s['parts'][39])) if di['ndims'] else [ _readAstConstant(int(s['parts'][27])) ]
                    vals = vals*prod(e.get('_dim', ())) if len(vals) == 1 else vals
                    if not di['is_derived'] and None not in vals and len(vals) == prod(e.get('_dim', (-1,) if di['ndims'] else ())):
                        e['_value'] = array(vals, dtype=bool if di['ctype'] == c_bool else getTypestr(e)).reshape(e['_dim'][::-1]) if di['ndims'] else vals[0]
                except (IndexError, TypeError, ValueError, struct.error):
                    pass
                if '_value' not in e and s_recs.get(int(s['parts'][26]), {}).get('name') == vn + '$ac':
                    blk_sym, blk_off = _nv_block_info(s_recs[int(s['parts'][26])])
                    if blk_sym:
                        e['_block_symbol'] = blk_sym
                        e['_block_offset'] = blk_off
                dbuff[vn] = e
            elif s['cls'] == 23 and s['scope'] == mod_id and s['next'] in r_recs and not s['flags'] & 0x10:
                vn, mod, remote = s['name'].lower(), r_recs[s['next']][4].lower(), r_recs[s['next']][5].lower()
                for d in [ path.dirname(modpath) ] + getattr(self, '_moddir', []):
                    if mod not in vars(self.modules) and path.isfile(path.join(d, mod+'.mod')):
                        self.parseModule(path.join(d, mod+'.mod'))
                ve = vars(self.modules).get(mod, {}).get(remote)
                if isinstance(ve, dict) and (ve.get('_is_var') or ve.get('_is_const')):
                    dbuff[vn] = dict(ve, _module=ve.get('_module', mod))
                    if remote in self._instances_derived_types.get(mod, {}):
                        _inst_dt[vn] = self._instances_derived_types[mod][remote]
                        dbuff[vn]['_type_module'] = ve.get('_type_module', mod)
        for k, v in dbuff.items():
            if not isinstance(v, dict):
                continue
            if v.get('_is_derived'):
                for kk, vv in v.items():
                    if isinstance(vv, dict) and vv.get('_is_derived'):
                        dn = vv.get('_type', '')
                        if isinstance(dn, str) and dn in dbuff:
                            vv['_size_chunk'] = dbuff[dn].get('_size_chunk', vv.get('_size', 8))
        self._instances_derived_types.update({basename: _inst_dt})
        dt = {k: v for k, v in dbuff.items() if isinstance(v, dict) and v.get('_is_derived')}
        self._derived_types.update({basename: dt})
        if debug:
            print(f'\n {"*"*72}')
            print(f' Module \'{basename}\' parsed from nvfortran {version}')
            print(f' {"*"*72}')
            print(f' File: {path.abspath(modpath)}')
            for k, v in dbuff.items():
                if isinstance(v, dict):
                    print(f'\n Entry "{k}":')
                    for kk, vv in v.items():
                        if kk.startswith('_'):
                            print(f'     {kk:20s}: {vv}')
                        elif isinstance(vv, dict):
                            print(f'     {kk}:')
                            for kkk, vvv in vv.items():
                                print(f'         {kkk:17s}: {vvv}')
        dbuff.update({'_filename': modpath})
        object.__setattr__(self.modules, dbuff['_name'], dbuff)
        return dbuff
    def __printSbuff(self, s, sbuff=-1, depth=-1, entry='', debug=False):
        ccode = f'{_clr._bE}'
        if depth == 0:
            ccode = f'{_clr._W}'
        elif depth == 1:
            ccode = f'{_clr._R}'
        elif depth == 2:
            ccode = f'{_clr._Y}'
        elif depth == 3:
            ccode = f'{_clr._bY}'
        elif depth == 4:
            ccode = f'{_clr._G}'
        elif depth == 5:
            ccode = f'{_clr._C}'
        elif depth == 6:
            ccode = f'{_clr._B}'
        elif depth == 7:
            ccode = f'{_clr._M}'
        if entry == self.__entry or not entry:
            if debug:
                if sbuff < depth:
                    print(f' >>> DEBUG: entering {sbuff} -> {depth}, sbuff{sbuff} = {ccode}{s}{_clr.CLR_}')
                else:
                    print(f' >>> DEBUG: leaving {sbuff} -> {depth}, sbuff{sbuff} = {ccode}{s}{_clr.CLR_}')
    @property
    def derived_types(self):
         return list(self._derived_types.keys())
    @staticmethod
    def hexadecimal2number(sbuff, tp, return_ctype=False):
        lbuff = []
        for hexadecimal in sbuff.split():
            mbuff, _, ebuff = hexadecimal.partition('@')
            if not ebuff:
                lbuff += [ int(hexadecimal) ]
            elif ebuff.endswith('@'):
                lbuff += [ float(hexadecimal.replace('@', '')) ]
            else:
                lbuff += [ float.fromhex(mbuff.replace('0.', '0x0.', 1)+f'p{4*int(ebuff)}') ]
        if return_ctype:
            return tp(*lbuff)
        else:
            return tp(*lbuff).value
setters = {
            c_float   : DL_DL.setFloat,
            c_double  : DL_DL.setDouble,
            c_byte    : DL_DL.setInt,
            c_short   : DL_DL.setInt,
            c_int     : DL_DL.setInt,
            c_long    : DL_DL.setInt,
            c_bool    : DL_DL.setBool,
            c_complex4: DL_DL.setComplex,
            c_complex8: DL_DL.setComplex,
            str       : DL_DL.setChar,
            ndarray   : DL_DL.setArray,
          }
