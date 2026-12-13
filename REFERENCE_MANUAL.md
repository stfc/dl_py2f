# DL_PY2F — Reference Manual (v1.4.4)

*11 December 2026*

## Overview

`DL_PY2F` is an open-source library for creating modern Python interfaces and NumPy-based data structures around existing Fortran applications, giving both sides direct access to the same data without copies where possible. It has been used in production to drive [ChemShell](https://chemshell.org). This document is the reference for application developers using `DL_PY2F`, covering how to set up and use the library, supported data types and array ranks, memory ownership, MPI patterns, and known limitations.

DL_PY2F provides two interoperability directions:

**Python-to-Fortran (primary, production ready).** You define your data in a Python class, and Fortran accesses it by name through a dictionary-like interface (`dictType`). Zero‑copy is used wherever possible. The Python side loads the compiled Fortran `.so` via `ctypes.CDLL`; the Fortran side uses DL_PY2F's source-level API (`use DL_PY2F`, `dictType`, `get`/`set`). The library never edits or regenerates Fortran sources, nor does it generate Python wrapper code (unlike tools such as F2PY).

**Fortran-to-Python (beta, gfortran, ifx, Flang, and nvfortran).** Python loads an existing Fortran `.so` and parses `.mod` metadata to expose module variables, procedures, and derived types with dot syntax, without any changes to the Fortran source.

The reference is organised into three parts: Part 1 covers Python-to-Fortran interoperability, Part 2 covers Fortran-to-Python interoperability, and Part 3 collects material shared by both directions (MPI, errors, compatibility, pitfalls). Application developers working in only one direction can read the relevant part without wading through the other.

### Licence

DL_PY2F is open source and released under the [GNU Lesser General Public License v3.0](https://www.gnu.org/licenses/lgpl-3.0.en.html) (LGPLv3).

### Getting DL_PY2F

DL_PY2F can be obtained in three ways. In all cases the result is a shared library `libdl_py2f.so` and a Fortran module file `dl_py2f.mod` that your application links against at buildtime, plus a Python package `dl_py2f` that you import at runtime.

Both the Python-to-Fortran and Fortran-to-Python paths work with gfortran, ifx, Flang, and nvfortran. See [section 3.2](#32-compatibility-and-limitations) for the compiler versions tested and the minimum version requirements.

#### Method 1: from source (recommended)

Clone the DL_PY2F repository into your application's source tree and build it together with your code using CMake. This is the most flexible approach because it compiles DL_PY2F with the same compiler and compiler options as your application. Since DL_PY2F is licensed under LGPLv3, application developers are free to redistribute it alongside their own projects.

**Project structure.** A recommended layout for a DL_PY2F-based project is:
```
my_project/
├── my_app/
│   ├── __init__.py       # package init: imports, doSomething()
│   ├── my_app.py         # Python class (ctypes.Structure + _kwargs)
│   ├── callback.py       # callback function(s) invoked from Fortran
│   ├── my_app_dirs.py.in # CMake-configured paths (lib and module dirs)
│   ├── CMakeLists.txt    # build file
│   ├── interface.f90     # Fortran bind(c) interface using DL_PY2F
│   ├── my_code/          # my existing Fortran codebase
│   │   ├── my_code.f90
│   │   └── my_module.f90
│   └── dl_py2f/          # clone DL_PY2F here
└── user_script.py        # end-user entry point
```

The `__init__.py` is the entry point to your package. It loads the compiled shared library, calls `py2f()`, and invokes the Fortran interface:
```python
import ctypes, os.path
import dl_py2f
from .my_app      import MyApp
from .my_app_dirs import libdir

def doSomething(obj):
    libapp = ctypes.CDLL(os.path.join(libdir, 'libmy_app.so'))
    handle = dl_py2f.py2f(obj, byref=True)
    ierror = libapp.interface_my_app(handle)
    return ierror
```

The end-user script (`user_script.py`) imports your package, creates an instance, and calls the function:
```python
from my_app import MyApp, doSomething

app = MyApp()
app.size = 10
ierror = doSomething(app)
```
A separate user script is not strictly required. For simpler projects you can define a `__main__` block in `__init__.py` as the entry point instead.

**Compiling.** Set the compilers via environment variables before running CMake:
```bash
# GNU
$ export FC=gfortran; export CXX=g++
# OR Intel
$ export FC=ifx; export CXX=icpx
# OR Flang/Clang++
$ export FC=flang-22; export CXX=clang++-22
# OR NVIDIA HPC
$ export FC=nvfortran; export CXX=nvc++
```

Clone DL_PY2F into the source tree and compile:
```bash
$ cd my_project/my_app
$ git clone https://github.com/stfc/dl_py2f.git dl_py2f

$ cmake -S . -B build -DFROM_SOURCE:BOOL=TRUE
$ cmake --build build
```

Use a separate copy of `my_app`, with its own clone of DL_PY2F, for each compiler, as CMake keeps the compilers of the first `cmake` run in the build directory and DL_PY2F writes `libdl_py2f.so` and `dl_py2f.mod` into the directory of its clone.

Do not make the build depend on `FC` and `CC` naming MPI wrappers, as environment modules may set them to the plain compilers. Find MPI with `find_package(MPI)` and pass the compilers and MPI wrappers that CMake found to every subproject explicitly, e.g., `-DMPI_Fortran_COMPILER:STRING=${MPI_Fortran_COMPILER}`.

`ExternalProject_Add` splits a list argument at its semicolons, and the subproject then receives only the first item (e.g., LAPACK without its BLAS), and CMake prints a warning instead of an error. Join the list with another separator and give that separator to `LIST_SEPARATOR`:
```cmake
string(REPLACE ";" "|" MY_LAPACK_LIBRARIES "${LAPACK_LIBRARIES}")

ExternalProject_Add(my_code
                    ...
                    LIST_SEPARATOR |
                    CMAKE_ARGS     -DLAPACK_LIBRARIES:STRING=${MY_LAPACK_LIBRARIES})
```

A missing dependency between targets makes only a parallel build fail. Build a target that uses the module files of another target after that target, and a source file that uses a module after the source file that defines it:
```cmake
add_dependencies(my_app my_code)

set_source_files_properties(interface.f90 PROPERTIES
                            OBJECT_DEPENDS ${CMAKE_Fortran_MODULE_DIRECTORY}/my_module.mod)
```

See [Toolchain notes](#toolchain-notes) for MPI wrappers, OpenMP, and Intel MPI with CMake.

There are two recommended approaches for organising the CMake build.

**Option A** (recommended for large Fortran codebases): compile your existing Fortran code as one or more static libraries (`.a` archives) with `-fPIC` (required because they will be linked into a shared library), then compile only the thin interface layer (`interface.f90`) as a shared library (`.so`) and link the static archives into it. This keeps the build modular and avoids recompiling your entire codebase when only the interface changes:
```cmake
cmake_minimum_required(VERSION 3.16)
project(My_Code LANGUAGES Fortran)

set(CMAKE_LIBRARY_OUTPUT_DIRECTORY ${PROJECT_BINARY_DIR}/lib)
set(CMAKE_Fortran_MODULE_DIRECTORY ${PROJECT_BINARY_DIR}/modules)

# my thin interface layer
add_library(my_app SHARED interface.f90)

# link my existing Fortran code as a static archive
target_link_options(my_app PRIVATE "LINKER:--whole-archive")
target_link_options(my_app PRIVATE ${YOUR_CODE_DIR}/libmy_code.a)
target_link_options(my_app PRIVATE "LINKER:--no-whole-archive")

# compile DL_PY2F from source
if(FROM_SOURCE)
    add_subdirectory(${CMAKE_CURRENT_LIST_DIR}/dl_py2f)
    include_directories(${CMAKE_CURRENT_LIST_DIR}/dl_py2f)
endif()

target_link_libraries(my_app PRIVATE dl_py2f)
```

`--whole-archive` keeps every object of the archive in the `.so`, including those that nothing in the `.so` calls. When the `bind(c)` entry points are linked from a static archive, Python cannot find them if `--whole-archive` is left out or if `-Wl,--exclude-libs,ALL` is added, as the latter removes every symbol of an archive from the dynamic symbol table.

**Option B** (simpler, suitable for smaller projects): compile all Fortran source files into a single shared library:
```cmake
cmake_minimum_required(VERSION 3.16)
project(My_Code LANGUAGES Fortran)

set(CMAKE_LIBRARY_OUTPUT_DIRECTORY ${PROJECT_BINARY_DIR}/lib)
set(CMAKE_Fortran_MODULE_DIRECTORY ${PROJECT_BINARY_DIR}/modules)

add_library(my_app SHARED interface.f90
                          my_code/my_code.f90
                          my_code/my_module.f90)

if(FROM_SOURCE)
    add_subdirectory(${CMAKE_CURRENT_LIST_DIR}/dl_py2f)
    include_directories(${CMAKE_CURRENT_LIST_DIR}/dl_py2f)
endif()

target_link_libraries(my_app PRIVATE dl_py2f)
```

**Option C** (when the existing Fortran code is only available as a shared library): if the existing codebase provides a `.so` rather than static archives, circular dependencies can arise when the interface layer and the existing library depend on each other's symbols (e.g., the interface calls into the existing `.so`, which in turn calls back into the interface's callback routines). One workaround is to compile the interface layer as a static library, embed it into a thin wrapper `.so` via `--whole-archive`, and link that wrapper against the existing `.so`. However, symbol overriding between the two shared libraries is not guaranteed by the linker. The preferred solutions are either to obtain static archives from the existing codebase, or to build everything as a single project. [Section 3.6](#36-calling-python-from-inside-an-existing-fortran-library) describes a layout of three libraries for this case, the conditions under which the override works, and how to check it on every build.

For complex projects, it is recommended to use a linker version script (e.g., `export.map`) to control which symbols are exported from the `.so` and prevent name clashes between libraries. When a version script on the interface layer exports only its entry points, it also hides a routine that the existing `.so` calls back into, and in the layout of [section 3.6](#36-calling-python-from-inside-an-existing-fortran-library) the existing `.so` then runs the dummy subroutine instead without an error.

#### Method 2: PyPI (recommended)

Install into a Python virtual environment. This is the simplest approach, requiring only internet access and `pip`:
```bash
$ python3 -m venv .venv && source .venv/bin/activate
$ pip install dl_py2f
```
`pip install` compiles `libdl_py2f.so` and `dl_py2f.mod` from the source distribution with the compilers that `FC` and `CXX` name at install time (see [Method 1](#method-1-from-source-recommended)), and both files work only with these compilers. `pip` caches the wheel that it builds in a directory that does not depend on the compiler. Use one virtual environment per compiler, remove the cached wheel before installing with another compiler, and check that `pip` reports `Successfully installed dl_py2f-` with the version that you expect:
```bash
$ export FC=ifx; export CXX=icpx
$ python3 -m venv .venv_ifx && source .venv_ifx/bin/activate
$ pip cache remove dl_py2f || true
$ pip install dl_py2f
```
`|| true` ignores the exit status 1 of `pip cache remove` when the cache of `pip` is disabled.

With DL_PY2F installed via pip, CMake finds the library and module file under the virtual environment's `site-packages/dl_py2f/` directory. No `FROM_SOURCE` flag is needed.

#### Method 3: Debian PPA

gfortran only, because Debian PPA builds with free toolchains and the precompiled `.mod` file shipped is in gfortran format:
```bash
$ sudo add-apt-repository ppa:dl-py2f/ppa
$ sudo apt update && sudo apt install dl-py2f
```
Note: the package name on Launchpad is `dl-py2f` (with a hyphen) because Debian PPA does not allow underscores. With DL_PY2F installed system-wide, your `CMakeLists.txt` does not need `FROM_SOURCE` or `add_subdirectory`; CMake will find the library and module file in the standard system paths.

#### Launching

After building (regardless of which installation method was used), run the Python script with `PYTHONPATH` pointing to the project root. If DL_PY2F was installed via pip (Method 2), activate the virtual environment first:
```bash
$ cd my_project
$ source .venv/bin/activate   # if using a virtual environment
$ export PYTHONPATH=$PWD
$ python3 user_script.py
```

### Memory ownership (core principle)

Allocation and deallocation remain the responsibility of the side that created the memory. DL_PY2F never frees memory it did not allocate. A handle is valid only while the underlying allocation exists; beyond that, behaviour is undefined. Direction‑specific ownership rules are documented in [section 1.7](#17-memory-ownership) and [section 2.2](#22-data-model).

## Part 1 — Python-to-Fortran interoperability

The application developer defines data in Python and passes it to Fortran through a minimal `bind(c)` interface, requiring minimal or no modifications to the original Fortran source. Callback functions ([section 1.3](#13-callback-functions)) further enable the developer to inject Python routines, such as machine-learning models or custom analysis routines, into the Fortran execution flow at runtime.

### 1.1 Getting started

**Python side**: define a class inheriting from `ctypes.Structure` with a `_kwargs` dictionary. Each key in `_kwargs` becomes an entry that Fortran can retrieve by name. Scalars (`int`, `float`, `bool`, `str`) are passed by value; NumPy arrays are passed by reference (zero-copy when contiguous). Keys starting with `_` are skipped.

```python
import ctypes
import numpy
import dl_py2f

class MyApp(ctypes.Structure):
    _kwargs = {
                'natoms' :  0,
                'energy' :  numpy.zeros( 1,    dtype=numpy.float64),
                'coords' :  numpy.zeros((1,3), dtype=numpy.float64),
              }

app = MyApp()
app.natoms = 3
app.coords = numpy.array([[1.0, 2.0, 3.0],
                          [4.0, 5.0, 6.0],
                          [7.0, 8.0, 9.0]], dtype=numpy.float64)
```

Load the compiled Fortran shared library, convert the object with `py2f()`, and call the Fortran entry point. Ensure the Python object and its NumPy arrays remain alive for the entire Fortran call because DL_PY2F does not extend their lifetime.

```python
libapp = ctypes.CDLL('/path/to/libexample.so')
handle = dl_py2f.py2f(app)
ierror = libapp.interface_example(handle)
if ierror != 0:
    raise RuntimeError(f'interface_example returned {ierror}')

# results are now available in app.energy, app.coords, etc.
print(app.energy)
```

Test the value that every Fortran entry point returns and raise an exception on a failure, as the Python process otherwise exits with status 0 after a failed run, under `mpirun` as well.

**Fortran side**: receive the handle as `type(PyType), intent(in)`, convert it to a `dictType` with `ptr2dict`, and use `get`/`set` to access entries by name:

```fortran
integer(c_int) function interface_example(objPtr) bind(c)

    use iso_c_binding
    use DL_PY2F, only: PyType, dictType, ptr2dict

    type(PyType)            , intent(in) :: objPtr

    type(dictType) , pointer             :: PyObj
    integer(c_long)                      :: natoms
    real(kind=8)   , pointer             :: energy(:), coords(:,:)

    ! convert handle to a dictionary
    allocate(PyObj, source=ptr2dict(objPtr))

    ! retrieve data by name
    call PyObj%get('natoms', natoms)
    call PyObj%get('energy', energy)        ! zero-copy alias
    call PyObj%get('coords', coords)        ! zero-copy alias

    ! compute and write results in place
    call compute_energy(coords, energy)
    coords    = coords * 2.0

    ! clean up: release metadata, nullify pointers (never deallocate aliased arrays)
    call PyObj%finalise()
    deallocate(PyObj)
    nullify(energy, coords)
    interface_example = 0

endfunction interface_example
```

After the Fortran function returns, `app.energy` and `app.coords` hold the updated values because the arrays were aliased (zero-copy). On the Fortran side, clean up with `finalise` + `deallocate` on the dictionary and `nullify` on the pointers. On the Python side, normal garbage collection applies.

Before Fortran writes into a Python array, check the shape and the type of the array with `enquireShape` and `enquireType`. An array of the wrong shape lets Fortran write beyond its end, and the array getters do not check the stored type, e.g., a `real(8)` getter on an `int64` array returns a null pointer in lazy mode and crashes in safe mode:
```fortran
integer           :: shp(2)
character(len=16) :: dtype

! coords has the shape (natoms,3) in NumPy, i.e. coords(3,natoms) in Fortran
shp   = PyObj%enquireShape('coords')
dtype = PyObj%enquireType('coords')
if(shp(1) /= 3 .or. shp(2) /= natoms .or. trim(dtype) /= 'double') then
    call PyObj%finalise()
    deallocate(PyObj)
    interface_example = 1
    return
endif
```

#### Accessing Python data from existing Fortran code

In practice, it is common to place the interface function inside a Fortran module and make `PyObj` a public module-level variable:
```fortran
module ExampleModule

    use DL_PY2F, only: dictType

    type(dictType), pointer, public :: PyObj

    contains

    integer(c_int) function interface_example(objPtr) bind(c)
        ! function body
    endfunction interface_example

endmodule ExampleModule
```

This allows helper routines in separate files (compiled into the same `.so`) to get and set Python data at any point during the Fortran execution, not only at the entry point or through callbacks:
```fortran
subroutine get_coords(coords)

    use ExampleModule, only: PyObj

    real(kind=8), pointer, intent(out) :: coords(:,:)

    call PyObj%get('coords', coords)

endsubroutine get_coords

subroutine set_coords(coords)

    use ExampleModule, only: PyObj

    real(kind=8),          intent(in)  :: coords(:,:)

    call PyObj%set('coords', coords)

endsubroutine set_coords
```

The existing Fortran codebase can then call these routines directly, requiring minimal or no modifications:
```fortran
call get_coords(coords)
call do_computation(coords, energy)
call set_coords(coords)
```

This keeps DL_PY2F-specific code (`%get`, `%set`) confined to the helper routines. The original codebase has no dependency on DL_PY2F, can be compiled and tested independently, and remains unchanged if the interoperability layer is ever replaced.

Python receives the values in the units of the existing code. Convert them in the Python code that needs other units.

### 1.2 Workflow

The Python side is the same regardless of which access mode is used on the Fortran side:
```python
class App(ctypes.Structure):
    _kwargs = {'energy' : numpy.zeros( 1,     dtype=numpy.float64),
               'forces' : numpy.zeros((10,3), dtype=numpy.float64)}

app = App()

handle = dl_py2f.py2f(app, byref=True)
ierror = libapp.interface_app(handle)
```
The array sizes here are fixed. For resizable arrays backed by `_mega`, see [section 1.4](#14-advanced-class-features).

On the Fortran side, you choose per array how to access the data:

- **Lazy (alias) mode** — `PyObj%get('coords', twodimdbl)` yields a pointer into the NumPy buffer. Mutate it in place; never `deallocate` it, `nullify` the pointer instead.
- **Safe (copy then set) mode** — `get(..., readonly=.true.)` copies into a Fortran‑allocated buffer. After use, push changes back with `PyObj%set('coords', buffer)` and then `deallocate` the buffer.

On Fortran exit, call `PyObj%finalise()`, then `deallocate(PyObj)`, and `nullify` any remaining pointers. Never free Python‑owned arrays from Fortran.

#### Mode A: lazy mode (alias, no copies)
In this mode the Fortran pointers alias the Python buffers directly. Never `deallocate` them.
```fortran
integer(c_int) function interface_app(objPtr) bind(c)

    use iso_c_binding
    use DL_PY2F, only: PyType, dictType, ptr2dict

    type(PyType), intent(in) :: objPtr
    type(dictType), pointer  :: PyObj
    real(kind=8), pointer    :: energy(:), forces(:,:)

    allocate(PyObj, source=ptr2dict(objPtr))

    ! alias into NumPy arrays (zero-copy)
    call PyObj%get('energy', energy)
    call PyObj%get('forces', forces)

    ! modify in place; changes are reflected on the Python side immediately
    call compute_energy(forces, energy)
    forces    = forces * 2.0

    ! teardown: finalise metadata, never deallocate aliased data
    call PyObj%finalise()
    deallocate(PyObj)
    nullify(energy, forces)
    interface_app = 0

endfunction interface_app
```
`energy` and `forces` point directly into the NumPy buffers. No copies are made, and modifications are reflected on the Python side immediately. If Fortran `deallocate`s an aliased pointer, it corrupts Python memory; always use `nullify` instead.

#### Mode B: safe mode (explicit copy and set)
In this mode `%get` returns separate Fortran buffers owned by the developer, who explicitly controls when data is written back to Python.
```fortran
integer(c_int) function interface_app(objPtr) bind(c)

    use iso_c_binding
    use DL_PY2F, only: PyType, dictType, ptr2dict

    type(PyType), intent(in)  :: objPtr
    type(dictType), pointer   :: PyObj
    real(kind=8), pointer     :: energy(:), forces(:,:)

    allocate(PyObj, source=ptr2dict(objPtr))

    ! copy from Python into Fortran-owned buffers (isolated from Python)
    call PyObj%get('forces', forces, readonly=.true.)
    call PyObj%get('energy', energy, readonly=.true.)

    ! modify the local copy
    call compute_energy(forces, energy)
    forces    = forces * 2.0

    ! push modified copy back to Python
    call PyObj%set('forces', forces)
    call PyObj%set('energy', energy)

    ! teardown: finalise metadata, deallocate Fortran buffers
    call PyObj%finalise()
    deallocate(PyObj)
    deallocate(forces, energy)
    interface_app = 0

endfunction interface_app
```
`readonly=.true.` forces a copy from Python. Changes reach Python only if you call `%set` afterwards. This mode is safer against accidental corruption, at the cost of the extra copy. `%get` allocates the copy itself and points the pointer argument at it: pass an unassociated pointer, as an allocation made beforehand is lost, and `deallocate` the copy before a second `%get` with `readonly=.true.` into the same pointer.

### 1.3 Callback functions

Callback functions allow Fortran to invoke Python code at runtime. This makes it possible to inject Python functionality, for example a machine-learning model or a custom analysis routine, into the Fortran execution flow with minimal changes to the existing codebase. On the Python side, a function is placed in `_kwargs` and converted to a C function pointer by `py2f()`. On the Fortran side, the pointer is retrieved with `dictType%get` and bound to a procedure pointer using `c_f_procpointer`.

#### Python side

Place the function in `_kwargs`:
```python
_kwargs = {
            'callback' : callback,
            ...
          }
```

`py2f()` wraps a Python function (`def` or `lambda`) as a C function pointer via `ctypes.CFUNCTYPE`. Other callables, such as bound methods, `functools.partial` objects, and instances with `__call__` but without `_kwargs`, are skipped. A `ctypes.Structure` instance with `_kwargs` is converted as a [nested object](#nested-objects) even if it has `__call__`. Wrap any other callable in a `def` or `lambda`, as `py2f()` otherwise leaves the key out: the Fortran side [below](#fortran-side) then never calls the callback, and a callback getter called without `enquireKey` stops with exit status 231 and the message "keyword ... not found in dictionary.", or with "keyword ... is not a function." for a `ctypes.Structure`. The C function has one pointer parameter, which the Fortran interface below omits, so the Python function receives one positional argument with an undefined value: declare it as `def callback(*args)`. The return type is `c_long` (`INTEGER(8)`), or `c_double` if the function has a `-> float` hint. Fortran receives an undefined value if the function has no parameters, or if ctypes cannot convert the returned object to the return type, e.g., `None` from a function without `return` or with a `-> None` hint, or a `float` without a `-> float` hint. In both cases ctypes prints the error to stderr.

#### Accessing the owning object

To allow the callback to access the owning object's data when invoked from Fortran, attach the object to the function as an attribute:
```python
callback.obj = self   # 'obj' is an arbitrary attribute name
```
Inside the callback body, `callback.obj` provides access to all attributes of the owning instance:
```python
def callback(*args) -> int:
    callback.obj.energy[:] *= 1.1
    callback.obj.forces[:] *= 1.0
    callback.obj.doSomething()
    return 0
```
Change a NumPy array that Fortran holds with `[:]`, as above, instead of assigning a new array to the attribute, because Fortran keeps the address that `py2f()` passed.

#### Fortran side

Declare an abstract interface matching the callback's C signature, then retrieve and bind:
```fortran
! declare the expected C signature
abstract interface
    integer(c_long) function callback() bind(c)
        use iso_c_binding
    endfunction callback
endinterface
procedure(callback), pointer :: PyCallback
type(c_funptr)               :: pyfuncPtr

! retrieve and bind the Python callback if there is one
nullify(PyCallback)
if(PyObj%enquireKey('callback')) then
    call PyObj%get('callback', pyfuncPtr)
    call c_f_procpointer(pyfuncPtr, PyCallback)
endif

! invoke it and stop if it failed
if(associated(PyCallback)) then
    flush(6)
    ierror = PyCallback()
    if(ierror /= 0) error stop 'The Python callback failed.'
endif
```
The `getCFuncPtr` specific procedure of `dictType%get` resolves the `c_funptr` target. See [section 1.5](#15-api-reference) for the full generic getter table. A callback may be absent. Call `enquireKey` before the `%get` and test `associated()` before the call, as Fortran otherwise calls a null procedure pointer.

#### Interaction with lazy mode

When arrays are retrieved in lazy (alias) mode before the callback is invoked, mutations made by the Python callback are immediately visible in the Fortran pointers:
```fortran
! alias into the Python buffers (zero-copy)
call PyObj%get('energy', energy)
call PyObj%get('forces', forces)

! Python mutates energy/forces in place
ierror = PyCallback()

! energy and forces now reflect the Python-side changes
call compute_energy(forces, energy)
```
In safe mode (`readonly=.true.`), the Fortran copy is isolated from the callback's changes. To pick up values modified by the callback, `deallocate` the copy and call `%get` again after the callback returns. See [section 1.2](#12-workflow) Mode B for an example.

#### Lifetime and error handling

- Keep the object that `py2f()` returns (the `ctypes.Structure`, or the result of `byref=True`) in a variable for as long as Fortran may call the callback, as this object holds the C function and the Python function. When it is freed, the next call from Fortran crashes or runs another Python function that ctypes has placed at the same address.
- Fortran and Python write to stdout through separate buffers, and their output appears out of order without flushes. Flush unit 6 in Fortran before calling Python (`flush(6)`, as above), print with `flush=True` in Python, and flush stdout before returning a failure or calling `os._exit`, which discards the buffer.
- An exception raised inside the callback, `AssertionError` and `SystemExit` included, never reaches the Python code that called Fortran. `py2f()` catches it, prints one line that begins with `>>> DL_PY2F ERROR:` and names the callback and the exception, prints the traceback as well with `debug > 0`, and returns -1 to Fortran, or NaN for a callback that returns `float`. Check the returned value on the Fortran side, as [above](#fortran-side). Without this check, Fortran carries on and the process can exit with status 0.

### 1.4 Advanced class features

[Section 1.1](#11-getting-started) shows only `_kwargs`. For larger applications, especially those with resizable arrays, structured data, or class hierarchies, DL_PY2F provides additional class attributes that automate initialisation and manage a columnar backing store.

#### Class attributes reference

**`_kwargs`** (required, `dict`).
A dictionary mapping attribute names to their default values and data types. The default value determines the type that `py2f()` uses when converting the entry for Fortran, so the actual value assigned at runtime should match the default's type. Every entry becomes a field visible to Fortran after `py2f()` processes the object. Keys beginning with `_` are skipped. An entry of an unsupported type is also skipped, and reported only with `debug > 2` (see [section 3.1](#31-error-handling-and-diagnostics)). See [section 1.6](#16-data-model) for the full list of supported types.

**`_fields`** (optional, sequence, namely `tuple` or `list`, of `str`).
A tuple or list of attribute names that are backed by a single contiguous `RecArray` (`_mega`). Every field listed here must use 8‑byte‑aligned dtypes (`float64`, `int64`, `S8`, or a structured dtype whose sub‑fields are themselves 8‑byte‑aligned) so the record layout stays stable across C and Fortran. Structured arrays (see [below](#structured-arrays-in-_kwargs-and-_fields)) can be included in `_fields`. Arrays in `_kwargs` that are *not* listed in `_fields` remain independent, they are still passed to Fortran but are not part of `_mega` and can have any shape.

**`_mega`** (created by the application, `RecArray`).
A `RecArray` (a `numpy.recarray` subclass from `dl_py2f.utils.nputils`) that holds the columnar data for all entries in `_fields`. It is a container array where all fields share the same first dimension, which makes it convenient for particle-based simulations and similar applications where many arrays (coordinates, charges, tags, etc.) must be resized together. Resizing `_mega` with `expand()` resizes all fields at once (e.g., `self._mega.expand(100)`). The application creates `_mega`, typically in a `size` setter (see [below](#the-size-setter-and-_mega-resizing)). `py2f()` has read it under this name since DL_PY2F 1.1.9 (`_master` before). In 1.4.2 a class with `_fields` but no `_mega` makes `py2f()` raise `RuntimeError`, whereas 1.4.1 passed a width of 0 without a message, and Fortran then read and wrote neighbouring records. Copy the class definitions from the release of the [example](https://github.com/stfc/dl_py2f-example) that matches the installed DL_PY2F.

**`_priorities`** (optional, sequence, namely `tuple` or `list`, of `str`).
Controls the order in which `_kwargs` attributes are initialised when they depend on one another. Attributes listed earlier are initialised first. For example, if setting `coords` depends on `natoms` having been set, list `natoms` before `coords`.

**`_init`** (optional, sequence, namely `tuple` or `list`, of `str`).
Used by the `@objutils.init()` decorator to determine which class attributes to process during initialisation (not used by `py2f()`). Each entry can be either a `dict` (e.g., `_kwargs`, `_internals`), whose key-value pairs are initialised as instance attributes, or a sequence (e.g., `_fields`), which is flattened and stored as an instance attribute. Multiple types can be mixed in the same `_init` tuple. For example:
```python
_init = '_kwargs', '_internals', '_fields'
```
This initialises all entries from `_kwargs` and `_internals` as instance attributes, and flattens `_fields` into a single sequence on the instance. The ordering within each dict is controlled by `_priorities`.

**`_inherit`** (optional, sequence, namely `tuple` or `list`, of `str`).
Names class attributes that should be merged from parent classes. The `@objutils.init()` decorator concatenates sequences (tuples or lists) and merges dictionaries from the parent chain automatically. This is how a subclass can extend `_fields` or `_priorities` without repeating the parent's entries. For example:
```python
class Base(ctypes.Structure):
    _fields  = 'coords', 'charges'
    _inherit = '_fields',

class Child(Base):
    _fields = 'velocities',    # only the new field
# after @objutils.init(), Child instance has
# _fields = ('coords', 'charges', 'velocities')
```

**`synons`** (optional, `dict`).
`py2f()` checks `obj.synons` and, for each matching key, uses the mapped name on the Fortran side instead of the original key. Multiple Python names can map to the same Fortran name, which lets the application developer create convenient synonyms for end users of the application. For example:
```python
synons = {'natoms': 'npts', 'number_of_atoms': 'npts', 'coords': 'xyz'}
```
Here both `natoms` and `number_of_atoms` on the Python side map to `npts` on the Fortran side, so end users can use whichever name is more natural in their context. `coords` maps to `xyz`. If `synons` is not defined, `py2f()` uses the original `_kwargs` key names. Note: `synons` will be renamed to `_synons` in a future version for consistency with other class attributes.

**`_internals`** (optional, `dict`).
Attributes that live only on the Python side. When `_internals` is listed in `_init`, the `@objutils.init()` decorator initialises its entries as member attributes of the instance, just like `_kwargs` entries. However, because `py2f()` reads only `_kwargs`, anything in `_internals` is invisible to Fortran.

#### The `@objutils.init()` decorator

Apply `@objutils.init()` (from `dl_py2f.utils.objutils`) to the class `__init__` method. It runs three steps before the decorated body executes:

1. **Inherit**: merges sequence and dict attributes from parent classes listed in `_inherit`.
2. **Initialise**: processes each dict listed in `_init`, respecting `_priorities` ordering. If a key has a property setter, the decorator delegates to it.
3. **Run**: executes the original `__init__` body.

#### Structured arrays in `_kwargs` and `_fields`

A structured array (NumPy `recarray` or void‑dtype array) can be placed in `_kwargs` and optionally in `_fields`. When `py2f()` encounters one, it unpacks each named sub‑field into a separate Fortran array, each retrievable by name via `dictType%get`. For example, a Z‑matrix with sub‑fields `j`, `bond`, `k`, `angle`, `l`, `dihedral`:
```python
from numpy import zeros, dtype, int64, float64

_kwargs = {
            'zmatrix' : zeros(shape=(1,), dtype=dtype([('j',        int64),
                                                       ('bond',     float64),
                                                       ('k',        int64),
                                                       ('angle',    float64),
                                                       ('l',        int64),
                                                       ('dihedral', float64)])),
          }
_fields = 'coords', 'tags', 'zmatrix'   # zmatrix is part of _mega
```

On the Python side, populate sub‑fields with dictionary‑style or attribute access:
```python
app.zmatrix['bond']     = 1.5    # or app.zmatrix.bond = 1.5
app.zmatrix['angle']    = 109.5  # or app.zmatrix.angle = 109.5
app.zmatrix['dihedral'] = 180.0  # or app.zmatrix.dihedral = 180.0
```

On the Fortran side, each sub‑field is a separate 1D array:
```fortran
real(kind=8), pointer :: bond(:), angle(:), dihedral(:)
call PyObj%get('bond',     bond)
call PyObj%get('angle',    angle)
call PyObj%get('dihedral', dihedral)
```

#### Nested objects

When a `_kwargs` entry is a `ctypes.Structure` instance that itself has a `_kwargs` attribute, `py2f()` recursively converts it. This allows unlimited nesting depth. An instance of another class with `_kwargs` makes `py2f()` raise `TypeError`. On the Fortran side, retrieve the nested handle with `dictType%get` into a `type(PyType)` pointer, then convert it to its own `dictType` with `ptr2dict`.

Python side:
```python
class GrandChild(ctypes.Structure):
    _kwargs = { 'natoms' : 0 }

class Child(ctypes.Structure):
    _kwargs = { 'grandchild' : GrandChild() }

class Parent(ctypes.Structure):
    _kwargs = { 'child' : Child() }

parent = Parent()
parent.child.grandchild.natoms = 42
handle = dl_py2f.py2f(parent)
```

Fortran side:
```fortran
type(dictType), pointer :: PyObj, ChildObj, GrandChildObj
type(PyType),   pointer :: childPtr, grandchildPtr

allocate(PyObj, source=ptr2dict(objPtr))

! retrieve the nested child handle
call PyObj%get('child', childPtr)
allocate(ChildObj, source=ptr2dict(childPtr))

! go one level deeper
call ChildObj%get('grandchild', grandchildPtr)
allocate(GrandChildObj, source=ptr2dict(grandchildPtr))

call GrandChildObj%get('natoms', natoms)   ! natoms = 42

! clean up each level
call GrandChildObj%finalise(); deallocate(GrandChildObj)
call ChildObj%finalise();      deallocate(ChildObj)
call PyObj%finalise();         deallocate(PyObj)
```

Any object without a `_kwargs` attribute is skipped by `py2f()`, and reported only with `debug > 2`.

#### Scalars and mutability

Python scalars (`int`, `float`, `bool`) in `_kwargs` are immutable objects. Once `py2f()` takes a snapshot, changing the Python attribute does not update the Fortran side, and a Fortran `%set` on a scalar key writes into the copy that `py2f()` made, never into the Python attribute. There is currently no mechanism to make a true scalar mutable across the Python-Fortran boundary.

The practical workaround is to use a **one-element array** instead of a scalar for any value that Fortran needs to modify:
```python
_kwargs = {
            'energy': numpy.zeros(1, dtype=numpy.float64), # mutable: one-element array
            'scale' : 1.23456,                             # immutable: true scalar
          }
```
On the Fortran side, `energy` is a 1D array of length 1 and can be read and written like any other array. `scale` is a read-only snapshot.

#### The `size` setter and `_mega` resizing

A common pattern is a `size` (or `natoms`) property that controls `_mega.shape[0]`, the number of rows shared by all fields in `_mega`, so that all fields (coordinates, tags, charges, etc.) are resized together:
```python
@property
def size(self):
    return self._mega.shape[0]

@size.setter
def size(self, val):
    try:
        self._mega.expand(val)
    except:
        dt = dl_py2f.utils.nputils.getDTypeFromObj(self)  # see section 3.5
        self._mega = dl_py2f.utils.nputils.RecArray(shape=(val,), dtype=dt)
```

The following example brings together the features described above. Note that `c` is an independent array not listed in `_fields`, it is passed to Fortran but is not part of `_mega` and can have any shape:

```python
import ctypes
import numpy
from dl_py2f               import py2f
from dl_py2f.utils         import objutils
from dl_py2f.utils.nputils import RecArray

def callback(*args) -> int:
    callback.obj.energy[:] *= 1.1
    callback.obj.forces[:] *= 1.0
    return 0

class MyApp(ctypes.Structure):
    _kwargs = {
                'natoms'  : 0,
                'energy'  : numpy.zeros( 1,    dtype=numpy.float64),
                'forces'  : numpy.zeros((1,3), dtype=numpy.float64),
                'coords'  : numpy.zeros((1,3), dtype=numpy.float64),
                'tags'    : numpy.zeros( 1,    dtype=numpy.int64),
                'callback': callback,
                'c'       : numpy.zeros( 5,    dtype=numpy.int64),   # independent from _mega
                'zmatrix' : numpy.zeros( 1,    dtype=numpy.dtype([
                            ('j', numpy.int64), ('bond', numpy.float64),
                            ('k', numpy.int64), ('angle', numpy.float64),
                            ('l', numpy.int64), ('dihedral', numpy.float64)])),
              }

    _fields     = 'energy', 'forces', 'coords', 'tags', 'zmatrix'   # 'c' is NOT here
    _priorities = 'coords', 'tags'
    _init       = ('_kwargs',)
    _inherit    = ()
    _internals  = {}
    synons      = {}

    @objutils.init()
    def __init__(self):
        callback.obj = self

app = MyApp()
app.natoms = 10
app.coords = numpy.random.rand(10, 3)
app.zmatrix['bond'] = 1.5  # or app.zmatrix.bond = 1.5

handle = py2f(app, byref=True)
```

### 1.5 API reference

#### `py2f` — the Python‑to‑Fortran conversion function

- **`py2f(obj, debug=0, byref=False)`**
  Converts the object's `_kwargs` dictionary into a handle that Fortran can consume via `ptr2dict`. Each entry is automatically converted to the appropriate `ctypes` representation (see the type tables in [section 1.6](#16-data-model)). The debug levels are:
  - `0` — silent.
  - `> 2` — prints the object type and attribute summary.
  - `> 4` — prints per‑field type and pointer details.

  Both `byref=False` (default) and `byref=True` produce a handle that can be passed to a Fortran `bind(c)` function. The difference is in what `py2f()` returns:

  - `byref=False` (default) — returns the `ctypes.Structure` instance. You can store it, inspect it, and pass it to Fortran directly (ctypes passes structures by reference automatically):
    ```python
    handle = dl_py2f.py2f(app)
    ierror = libapp.interface_example(handle)
    ```
  - `byref=True` — returns a `ctypes.byref()` object, which holds the `ctypes.Structure` and can be stored and passed to Fortran again:
    ```python
    handle = dl_py2f.py2f(app, byref=True)
    ierror = libapp.interface_example(handle)
    ```

  Keep the returned object in a variable for as long as Fortran may use the handle, e.g., to call a callback ([section 1.3](#lifetime-and-error-handling)).

#### `ptr2dict` — handle-to-dictionary conversion

- **`ptr2dict(metaPtr) -> dictType`** (Fortran)
  Converts the handle received from Python into a `dictType`. This is the required first step on the Fortran side before any `%get` or `%set` calls. The caller must later `finalise` and `deallocate`.

#### `dictType%finalise` — release metadata

- **`dictType%finalise()`**
  Releases all Fortran‑side metadata (the linked‑list nodes) associated with the `dictType`. It never deallocates the underlying array data — ownership of that stays with Python (or with you, if you allocated your own buffers). Alias‑mode pointers obtained via `%get` with `readonly=.false.` remain valid after `finalise` because they point directly into Python memory, not into the `dictType` metadata. You should still `nullify` them once you are finished, but they are not immediately dangling.

#### `dictType%get` — generic getter (16 specific procedures)

The `get` generic resolves to one of the following based on the target argument's type and rank:

| Specific procedure   | Target type                       | Notes                              |
|----------------------|-----------------------------------|------------------------------------|
| `getInt`             | `integer(4)`                      | Scalar, copy by value |
| `getIntCLong`        | `integer(8)` / `integer(c_long)`  | Scalar, copy by value |
| `getReal`            | `real(4)` / `real(c_float)`       | Scalar, copy by value |
| `getDouble`          | `real(8)` / `real(c_double)`      | Scalar, copy by value |
| `getOneDimDbl`       | `real(8), pointer :: (:)`         | 1D double array; `readonly` arg |
| `getTwoDimDbl`       | `real(8), pointer :: (:,:)`       | 2D double array; `readonly` arg |
| `getOneDimLng`       | `integer(8), pointer :: (:)`      | 1D int64 array; `readonly` arg |
| `getTwoDimLng`       | `integer(8), pointer :: (:,:)`    | 2D int64 array; `readonly` arg |
| `getOneDimInt`       | `integer(4), pointer :: (:)`      | 1D int32 array; `readonly` arg |
| `getTwoDimInt`       | `integer(4), pointer :: (:,:)`    | 2D int32 array; `readonly` arg |
| `getChar`            | `character(len=:), pointer`       | Character string, pointer to internal data |
| `getCCharArray`      | `character(len=1) :: (:)`         | C‑style char array, copy by value |
| `getLogical`         | `logical`                         | Fortran logical, copy by value |
| `getCLogical`        | `logical(c_bool)`                 | C‑interoperable logical |
| `getPyPtr`           | `type(PyType), pointer`           | Nested object handle |
| `getCFuncPtr`        | `type(c_funptr)`                  | Callback function pointer |

For array targets, the optional `readonly` argument (default `.false.`) controls aliasing: `.false.` yields a pointer into the Python buffer (zero‑copy); `.true.` copies the data into a Fortran‑allocated buffer.

#### `dictType%set` — generic setter (8 specific procedures)

| Specific procedure   | Value type                        | Notes                              |
|----------------------|-----------------------------------|------------------------------------|
| `setScalar`          | `class(*)`                        | Does not propagate to the Python side; effectively unusable. Use a one-element array instead |
| `setOneDimDbl`       | `real(8) :: (:)`                  | 1D double array, copies to Python |
| `setTwoDimDbl`       | `real(8) :: (:,:)`                | 2D double array, copies to Python |
| `setOneDimLng`       | `integer(8) :: (:)`              | 1D int64 array, copies to Python |
| `setTwoDimLng`       | `integer(8) :: (:,:)`            | 2D int64 array, copies to Python |
| `setOneDimInt`       | `integer(4) :: (:)`              | 1D int32 array, copies into an int64 key; never writes into an int32 key, and crashes on one with gfortran and Flang |
| `setTwoDimInt`       | `integer(4) :: (:,:)`            | 2D int32 array, copies into an int64 key; never writes into an int32 key, and crashes on one with gfortran and Flang |
| `setCCharArray`      | `character(len=1) :: (:)`         | C‑style char array |

Because Python scalars (`float`, `int`) are immutable, updating a scalar value from Fortran requires a one-element array combined with `%set`:
```fortran
! Python float is immutable; use a one-element array + set
call PyObj%get('energy', onedimdbl, readonly=.true.)
onedimdbl = onedimdbl * 1.5
call PyObj%set('energy', onedimdbl)
deallocate(onedimdbl)
```

#### Introspection routines

- **`dictType%keys()`** — prints all keys to standard output. Useful for debugging. Will be renamed `%printKeys` in a future version.
- **`dictType%enquireKey(key)`** — returns `.true.` if the key exists.
- **`dictType%enquireShape(key)`** — returns an `integer :: shp(2)` array containing `[sizem, sizen]` for the stored entry.
- **`dictType%enquireType(key)`** — returns the stored type string. int32 array types are not detected; use int64 arrays for reliable introspection.

Example — querying the shape of a 2D array before allocating a local buffer:
```fortran
integer :: shp(2)
shp = PyObj%enquireShape('coords')
! shp(1) = number of columns, shp(2) = number of rows
```

### 1.6 Data model

`py2f()` converts each entry in `_kwargs` according to its Python type. The two tables below list all supported types, grouped into Python types and NumPy arrays. The safe choices in 1.4.4 are contiguous NumPy `float64` and `int64` arrays of rank 1 or 2, and Python scalars read with the getter that the table gives for their type: a scalar getter applied to another type, e.g., `getDouble` on a Python `int`, returns an undefined value without a message.

#### Python types

Python scalars and other built-in types are passed by value. They are immutable: changing the Python attribute after `py2f()` does not update the Fortran side, and Fortran cannot write back to them. To make a value writable from Fortran, use a one-element NumPy array instead (see [section 1.4](#14-advanced-class-features)).

| Python type    | Fortran receives             | Notes |
|----------------|------------------------------|-------|
| `int`          | `INTEGER(8)` scalar          | Copy by value via `getIntCLong` |
| `float`        | `REAL(8)` scalar             | Copy by value via `getDouble` |
| `bool`         | `LOGICAL`                    | Via `c_bool`, copy by value |
| `str`          | `CHARACTER(len=:), pointer`  | Truncated to 255 characters if longer; ASCII only, as a non-ASCII character makes `py2f()` raise `UnicodeEncodeError`; use `trim()` on the Fortran side to obtain the actual content |
| `list`         | `INTEGER(8)` array           | Converted to a temporary NumPy array via `asarray`, which can be freed before Fortran reads it; pass an `int64` array instead; if all elements are strings, joined with `;` and passed as a single `CHARACTER`; non-convertible lists are passed as `None` |
| `tuple`        | nothing                      | The key does not reach Fortran; pass an `int64` array instead |
| `dict`         | null `c_void_p`              | Not passed to Fortran; treated as `None` |
| `None`         | null `c_void_p`              | Placeholder; not accessible from Fortran |
| function       | `c_funptr`                   | C function pointer (`def` or `lambda` only); keep the object that `py2f()` returns alive; see [section 1.3](#13-callback-functions) |
| nested object  | `PyType`                     | Recursive `py2f()` conversion of a `ctypes.Structure` instance with a `_kwargs` attribute; an instance of another class with `_kwargs` makes `py2f()` raise `TypeError`; see [section 1.4](#14-advanced-class-features) |

Any type not listed above is skipped by `py2f()`, and reported only with `debug > 2`.

Give every integer passed between Fortran and Python an explicit kind on the Fortran side, `integer(c_long)` or `integer(kind=8)`, as the size of a default integer changes with `-i8` or `-fdefault-integer-8`. Build and test with and without 8-byte default integers, as the GitHub workflows of the [example](https://github.com/stfc/dl_py2f-example) do.

#### NumPy arrays

NumPy array entries are converted to `ndpointer` by `py2f()`. Fortran retrieves them via `dictType%get` as pointers (alias / lazy mode) or copies (safe mode with `readonly=.true.`). Because NumPy arrays are mutable containers, in‑place modifications on either side are visible to the other when aliased. Setting `readonly` on getters forces a copy, and mutating that copy will not affect the other side.

| NumPy dtype              | Fortran receives   | Supported ranks | Notes |
|--------------------------|--------------------|-----------------|-------|
| `numpy.int64`            | `INTEGER(8)` array | 1, 2 | Recommended integer type |
| `numpy.int32`            | `INTEGER(4)` array | 1, 2 | Deprecated; prefer int64 (see below) |
| `numpy.float64`          | `REAL(8)` array    | 1, 2 | Primary float type; zero‑copy when contiguous |
| `numpy.float32`          | nothing            | none | The key does not reach Fortran; convert the array to `float64` |
| `numpy.bool_`            | nothing            | none | The key does not reach Fortran; pass an `int64` array instead |
| `numpy.S` / char array   | `CHARACTER` array  | 1    | Due to 8-byte alignment, Fortran receives only the first character of each element; 2D character arrays are unsupported |
| structured array (recarray / void) | per‑field arrays | 1 | See below |
| masked array (`MaskedArray`)       | per‑field arrays | 1 | See below |

**Structured arrays.** When `py2f()` encounters a `numpy.recarray` or void‑dtype array, it unpacks each named field into a separate Fortran array, each retrievable by name via `dictType%get`. For example, a Z‑matrix with fields `j`, `bond`, `k`, `angle`, `l`, `dihedral` becomes six individual 1D arrays on the Fortran side. On the Python side, populate sub-fields with dictionary-style access:
```python
my_app.zmatrix['bond']  = 1.5   # or my_app.zmatrix.bond = 1.5
my_app.zmatrix['angle'] = 90.0  # or my_app.zmatrix.angle = 90.0
```

**Masked arrays.** When the value is a `numpy.ma.MaskedArray`, the data portion is extracted via `.torecords()['_data']` and treated as a structured array. Mask information is passed alongside: for each field, a `LOGICAL` flag indicates whether it belongs to the mask.

A dtype that `py2f()` does not convert, e.g., `complex128` or `uint8`, makes `py2f()` print a warning and raise `TypeError`.

**int32 deprecation note.** The `get`/`set` generics retain their int32‑specific procedures, but prefer `int64` (`numpy.int64` / `INTEGER(8)`) for new code. The int32 `set` procedures (`setOneDimInt`, `setTwoDimInt`) write into int64 storage internally, which may cause unexpected implicit conversion. int32 paths receive less testing and may be removed in future releases.

**Contiguity and strides.**
`py2f()` passes the raw memory address of the NumPy array (via `.ctypes.data`) without checking strides or contiguity. The developer must ensure arrays are contiguous before calling `py2f()`; non-contiguous slices or views will result in Fortran reading incorrect data. When using `_mega`, every field in `_fields` must use 8‑byte aligned dtypes to keep the `recarray` layout stable across C and Fortran.
```python
import numpy

a = numpy.zeros((10, 6), dtype=numpy.float64)

# WRONG: a[:, ::2] is non-contiguous; Fortran sees garbage
app.coords = a[:, ::2]

# RIGHT: make a contiguous copy first
app.coords = numpy.ascontiguousarray(a[:, ::2])
```

**Copy semantics**

| Case                               | Behaviour                                             |
|------------------------------------|--------------------------------------------------------|
| `readonly=.false.` (default)       | Fortran receives an alias pointer into the NumPy buffer (zero‑copy); changes are reflected on the Python side immediately |
| `readonly=.true.` on `get`         | Fortran receives its own copy; you must call `%set` to push changes back to Python |

### 1.7 Memory ownership

In the Python-to-Fortran direction, Python owns all NumPy arrays and scalar objects; Fortran receives either aliases (zero‑copy pointers) or copies depending on the `readonly` argument. DL_PY2F never frees Python‑owned memory. The caller must keep the Python object and its NumPy backing arrays alive for the entire Fortran call because DL_PY2F does not extend their lifetime. Fortran‑side `dictType` handles point into Python buffers, and dropping them (via `finalise` + `deallocate`) releases only the Fortran metadata, not the underlying data. Callback function pointers are stored by Fortran but owned by Python; the caller must keep the object that `py2f()` returns alive, as it holds the Python callable.

**Ownership matrix**

| Operation                                   | Data movement                       | Who owns the buffer after the call | How to release on Fortran side              | Notes on visibility                               |
|---------------------------------------------|-------------------------------------|------------------------------------|---------------------------------------------|----------------------------------------------------|
| `ptr2dict(objPtr)`                          | None (all entries alias Python)     | Python                             | `finalise(); deallocate(dict)`              | Default mode; never deallocate aliased buffers in Fortran |
| `dictType%get(key, array, readonly=.false.)`| None (alias)                        | Python (NumPy)                     | `nullify(array)` after use                  | Mutations in Fortran reflect immediately in Python |
| `dictType%get(key, array, readonly=.true.)` | Copy Python → Fortran               | Fortran (caller)                   | `deallocate(array)`                         | No write‑back unless followed by `%set`            |
| `dictType%get(key, scalar)`                 | Copy by value                       | Fortran (local variable)           | Automatic (local)                           | Scalars are independent copies                     |
| `dictType%set(key, array)`                  | Copy Fortran → Python               | Python (NumPy)                     | None                                        | Overwrites the NumPy array contents                |

Note that `finalise` nullifies all pointers inside the `dictType`, but any local Fortran pointer variables that were obtained via `%get` with `readonly=.false.` still point into the NumPy memory:
```fortran
call PyObj%get('coords', twodimdbl)  ! twodimdbl points to NumPy buffer

call PyObj%finalise()                ! nullifies dictType internals
deallocate(PyObj)

! twodimdbl is a local variable, still pointing to the NumPy array
twodimdbl(1,1) = -999.9999999       ! this works but is dangerous
```
This is technically valid but dangerous — the developer should `nullify` local pointers after `finalise` to avoid accidentally writing to Python memory after the intended interaction is complete.

## Part 2 — Fortran-to-Python interoperability

Fortran-to-Python interoperability is for applications that already have data and logic in Fortran and want to access them from Python, for example reading module variables, modifying derived-type fields, or driving a Fortran library from a Python script. No changes to the Fortran source code are needed; DL_PY2F works by loading the compiled `.so` and parsing `.mod` files at runtime. It reads the `.mod` files and the dynamic symbol table of the library, and needs no debug information. This path supports gfortran, ifx, Flang, and nvfortran in the versions listed in [section 3.2](#32-compatibility-and-limitations).

### 2.1 Getting started

Load the Fortran shared library, point to the directory containing the `.mod` files, and access Fortran variables with Python dot syntax:
```python
import dl_py2f

lib = dl_py2f.DL_DL('/path/to/libexample.so')
lib.moddir = '/path/to/modules'

# read a module-level scalar
energy = lib.modules.yourmodule.var01_of_real

# write to a module-level variable
lib.setValue('var01_of_real', 3.14, module='yourmodule')

# access a derived-type instance
dt = lib.getValue('var_of_t04', module='yourmodule')
dt.cvar01 = 'hello'

# access nested arrays of derived types
dt.t2ar02[3,4].t1ar01[1].rvar01 = 3.41
```

Reads and writes of variables go directly into Fortran memory without copies, and writes take effect immediately on the Fortran side. Module and variable names are case-insensitive in an attribute access, a key, `getValue`, and `setValue`, while `in` and `keys()` use lower case. The members of a derived type must be spelt in lower case. Python objects must not outlive the Fortran allocation; if Fortran later `deallocate`s an array, the Python view becomes invalid.

### 2.2 Data model

#### Supported intrinsic types

| Fortran type                       | Scalar in Python                        | Array in Python (NumPy dtype)                |
|------------------------------------|-----------------------------------------|----------------------------------------------|
| `INTEGER(1)`, `(2)`, `(4)`, `(8)`  | `int`                                   | `int8`, `int16`, `int32`, `int64`            |
| `REAL(4)`, `REAL(8)`               | `float`                                 | `float32`, `float64`                         |
| `COMPLEX(4)`, `COMPLEX(8)`         | `complex`                               | `complex64`, `complex128`                    |
| `LOGICAL(1)`, `(2)`, `(4)`, `(8)`  | `bool`                                  | `int8`, `int16`, `int32`, `int64`            |
| `CHARACTER(len=n)`                 | `str` of `n` characters                 | `S<n>`                                       |
| derived type                       | `DL_DT` proxy with dotted field access  | proxy of `DL_DT` elements                    |

A default kind takes the width that the compiler options give it, e.g., 8 bytes for a default `integer` with `-fdefault-integer-8`. A logical array reads as an integer view of the same width, whose elements hold 0 for `.false.` and the `.true.` value of the compiler for `.true.`: 1 with gfortran and Flang, and -1 with ifx and nvfortran. A `str` keeps the trailing blanks of the Fortran value. With `return_ctype=True` (see [section 2.4](#24-api-reference)), a complex scalar reads as `c_complex4` or `c_complex8`, `ctypes.Structure` subclasses with the fields `re` and `im`.

#### Supported array ranks

| Type              | Supported rank                                       |
|-------------------|------------------------------------------------------|
| INTEGER / REAL    | Any rank. Shape and strides are read from the compiler's array descriptor |
| COMPLEX           | Any rank |
| LOGICAL           | Any rank, as integer views |
| CHARACTER         | Any rank, as NumPy `S` views |
| Derived type      | Any depth. Arrays of derived types at any rank are accessible through module parsing |

Rank information is extracted from `.mod` metadata and the compiler's array descriptor at runtime, so there is no compile‑time rank limit. The tests in [section 3.2](#32-compatibility-and-limitations) cover ranks 0 to 3.

#### Supported Fortran attributes

Variables with the `allocatable`, `pointer`, `target`, `protected`, or `bind(c)` attribute, parameters, and members with the `allocatable` or `pointer` attribute are supported. For `pointer` variables, DL_PY2F dereferences the pointer automatically and exposes the target. An unallocated variable or member, or a disassociated pointer, reads as `None`. Pointers must be initialised (e.g., `=> null()`) before DL_PY2F accesses them; uninitialised pointers may cause undefined behaviour. Deferred-length characters (`character(len=:), allocatable` or `character(len=:), pointer`) are not supported.

#### Linked lists

Fortran derived types that contain a `pointer` member pointing to the same type (i.e., a linked-list node) are fully supported. DL_PY2F dereferences each link lazily — the next node is constructed only when the pointer member is accessed in Python. The entire chain can be traversed by following the pointer member repeatedly:
```python
node = dt.head
while node is not None:
    print(node.value)
    node = node.next    # follows the pointer to the next node
```
Traversal stops automatically when a null or unassociated pointer is encountered. This works for arbitrarily deep chains with no limit on the number of nodes.

#### Arrays, contiguity, and strides

DL_PY2F reads strides and shape from `.mod` metadata and the compiler's array descriptor, then constructs NumPy views that mirror the Fortran memory layout with `copy=False`. For variables, no copies are made.

Because Fortran uses column-major (Fortran order) and NumPy defaults to row-major (C order), the dimensions of the array appear reversed on the Python side. For example, a Fortran array declared as `real(kind=8) :: a(3,4)` appears as a NumPy array with shape `(4,3)`. A NumPy index starts at 0 whatever lower bound the Fortran declaration gives, while an index inside the name passed to `getValue` is a Fortran index with the declared bounds, e.g., `lib.getValue('my_lb(0)', module='my_mod')` for `integer :: my_lb(0:4)`.

The resulting views (both numeric arrays and arrays of derived types) support standard NumPy indexing, including slicing, negative indices, fancy indexing, `Ellipsis` (`...`), and `None` (newaxis). For example:
```python
for elem in dt.t2ar02[:, 2]:
    print(elem.ivar04)
```

For deferred (allocatable or pointer) arrays, DL_PY2F uses the `.mod` metadata to locate the array descriptor within the shared library's data segment, then reads the descriptor at runtime to determine the current shape, strides, and bounds. Matching NumPy views are constructed automatically when you access the array with Python dot syntax. A pointer whose target is not contiguous, e.g., `my_p => my_a(1:6:2)`, reads as a read-only view with the strides of the target.

#### Reads and writes

The table below lists what a read returns and what a write does. A read is an attribute access, e.g., `lib.modules.my_mod.my_var`, or a call to `getValue`, and a write is an assignment to the same attribute or a call to `setValue`:

| Entity                                         | Read                                                  | Write                                                                                                                                   |
|------------------------------------------------|-------------------------------------------------------|-----------------------------------------------------------------------------------------------------------------------------------------|
| Numeric scalar                                 | Python `int`, `float`, or `complex`                   | Stored with the width of the kind. For an integer kind, a value outside its range or not an integer raises `RuntimeError`               |
| `LOGICAL` scalar                               | Python `bool`                                         | A Python `bool` is stored as 0 or the `.true.` value of the compiler over the whole width of the kind                                   |
| `CHARACTER(len=n)` scalar                      | Python `str` of `n` characters                        | Padded with blanks to `n` bytes. A value that is still longer than `n` characters after its trailing blanks are removed raises `RuntimeError` and leaves the variable unchanged|
| Array                                          | NumPy view of the Fortran memory                      | A `list`, `tuple`, or NumPy array of the same shape is copied in, and a scalar is copied to every element. Another shape, or an integer outside the range of the kind, raises `RuntimeError`. Logical arrays take Python `bool` values as logical scalars do. For an `S` array, `str` and `bytes` values are padded with blanks, a value that is still longer than an element after its trailing blanks are removed raises `RuntimeError` and leaves the array unchanged, and a NumPy array of the same dtype is copied unchanged |
| Pointer to a target that is not contiguous     | Read-only NumPy view                                  | Raises `ValueError`                                                                                                                     |
| Unallocated variable or disassociated pointer  | `None`                                                | Raises `RuntimeError`                                                                                                                   |
| Parameter                                      | Python value, or read-only NumPy array                | Raises `RuntimeError`; a write into the read-only array raises `ValueError`                                                             |
| Procedure pointer                              | Address as `int`, or `None` when null                 | Raises `RuntimeError`                                                                                                                   |
| Derived type, or pointer to one                | `DL_DT`                                               | Write its members as above                                                                                                              |
| Array of a derived type                        | Proxy of `DL_DT` elements                             | Write the members of its elements as above                                                                                              |
| Name that the module does not have             | Raises `RuntimeError`                                 | Raises `RuntimeError`                                                                                                                   |

#### Memory ownership

In the Fortran-to-Python direction, the ownership model is the reverse of the Python-to-Fortran direction ([section 1.7](#17-memory-ownership)): Fortran owns all variables and arrays, and Python receives thin views that point directly into the Fortran data segment. These views take two forms:

- **Numeric arrays** are exposed as NumPy arrays constructed with `copy=False`.
- **Derived types** are exposed as `DL_DT` proxy objects (see [section 2.4](#24-api-reference)).

Dropping a Python view or `DL_DT` object does not free Fortran memory. However, if Fortran deallocates the underlying storage or the shared library is unloaded, the Python view becomes invalid. In practice the `.so` stays loaded for the lifetime of the process, so views remain valid as long as Fortran does not deallocate. DL_PY2F never allocates or frees Fortran memory.

**Unsupported cases.** Kinds without a `ctypes` type, e.g., `real(kind=16)`, and parameters of a derived type that have no symbol in the library. A read of either raises `RuntimeError`.

### 2.3 Initialisation and teardown

The loading sequence is shown in [section 2.1](#21-getting-started). Additional notes:

- Loading a library and parsing modules can be called multiple times on the same instance without side effects; repeated calls reuse the cached metadata. To force re-parsing, use `parseAllModules(..., overwrite=True)`.
- Parsing is lazy. When `my_mod.mod` lies directly in a directory given to `moddir`, the first access to `lib.modules.my_mod` parses that file, and with Flang and nvfortran also the module files of the modules that it uses. Otherwise the first access parses every `.mod` file in these directories and their subdirectories, as does the first `in`, `len()`, loop over `lib.modules`, or call to its methods `keys()`, `items()`, or `values()`.
- Every new `DL_DL` object parses the module files again. Create it once and keep it, e.g., as an attribute of the Python object that calls the Fortran code.
- Give `moddir` the directory that holds the `.mod` files of the build whose library Python loads, e.g., the directory that `CMAKE_Fortran_MODULE_DIRECTORY` names, and keep the module files of other builds out of it. When two files define the same module, DL_PY2F keeps the file that it parses first and ignores the others without a message. It does not check that a module file comes from the build of the loaded library.
- DL_PY2F parses only the files whose names end in `.mod`, which leaves out the submodule files of gfortran (`.smod`). Flang writes its submodule files as `<module>-<submodule>.mod`, which DL_PY2F parses.
- Multiple `DL_DL` instances for different libraries can coexist in the same process.
- There is no mandatory teardown beyond normal Python garbage collection. The `.so` stays loaded for the lifetime of the process. Fortran finalisation remains Fortran's responsibility.

### 2.4 API reference

#### DL_DL — shared‑library loader

- **`DL_DL(fullpath_to_lib, mode=RTLD_GLOBAL, debug=False)`**
  Loads a Fortran `.so` and creates a binding context. `DL_DL` inherits from `ctypes.CDLL`, so all standard CDLL methods are available. The `mode` argument controls symbol visibility (default `RTLD_GLOBAL` makes symbols available to subsequently loaded libraries). It fails if the library is missing or if symbols cannot be resolved.

- **`dl.symbols`** (property)
  Returns a list of exported symbol names. Internal Fortran helper symbols (copy, deallocate, vtab, etc.) are filtered out automatically.

- **`dl.nsymbols`** (property)
  Returns the number of names in `dl.symbols`.

- **`dl.getModuleSymbols(module)`**
  Returns the names in `dl.symbols` that contain the string `module`, in any case.

- **`dl.modulenames`** (property)
  Extracts unique Fortran module names from the symbol table. It returns an empty list for libraries built with Flang, ifx, or nvfortran.

- **`dl.modules`** (property)
  Returns a dictionary-like object that gives access to the parsed Fortran modules by attribute, e.g., `dl.modules.my_mod.my_var`, or by key, e.g., `dl.modules['my_mod']` or `dl.modules.get('my_mod')`. Names are case-insensitive (see [section 2.1](#21-getting-started)), and parsing is lazy (see [section 2.3](#23-initialisation-and-teardown)).

- **`dl.moddir`** (property / setter)
  Each assignment adds one directory containing `.mod` files, and a read returns the list of directories. No ownership is transferred. A directory that does not exist is not added: DL_PY2F prints `>>> DL_PY2F ERROR: Directory ... does not exist.` and raises no exception.

- **`dl.return_ctype`** (property / setter)
  With `True`, a read of a scalar variable through `dl.modules` returns a `ctypes` object at the Fortran address instead of a Python value, e.g., `c_int` for an `integer(4)`, the integer type of the same width for a logical, holding 0 or the `.true.` value of the compiler, and `c_complex4` or `c_complex8` for a complex. Arrays read as NumPy views either way. The default is `False`, and the argument `return_ctype` of `getValue` has the same meaning.

- **`dl.searchSymbol(*keywords)`**
  Case‑insensitive multi‑keyword search over the symbol table. Returns all symbols whose names contain every keyword.

- **`dl.parseModule(modpath, padding=True, debug=False)`**
  Parses a single `.mod` file (gfortran gzip format, ifx binary format, Flang text format, or nvfortran V35 ASCII format; auto‑detected). Returns a dictionary with per‑variable entries describing their type, shape, and layout. It returns `None` when the file does not exist, and raises `RuntimeError` when the file is not a module file of these compilers or cannot be parsed. With `debug=True`, the gfortran parser also writes the entries into `._dl_py2f_<module>.txt` in the current directory. The `padding` argument controls whether struct‑alignment padding is applied; the default `True` is correct for most cases and should not normally be changed.

- **`dl.parseAllModules(moddir, recursive=True, padding=True, overwrite=False)`**
  Walks a directory tree and calls `parseModule` on each file whose name ends in `.mod`. Results are merged into `dl.modules`, which it returns. A module that a previous `parseAllModules` call or an attribute access parsed is parsed again only with `overwrite=True`, which replaces the previously parsed entries. For a file that cannot be parsed, it prints `>>> WARNING: Module file ... cannot be parsed.` and goes on. With `recursive=False` it parses only the files directly in `moddir`.

- **`dl.getValue(symbol, ctype=None, shape=(), module='', return_ctype=False, debug=False)`**
  Retrieves a variable, parameter, array, or derived‑type handle. Returns a view rather than owning the memory. With `module`, DL_PY2F takes the type and the shape of a name in the module file from that file and ignores `ctype` and `shape`. The name may carry Fortran indices and paths to members separated by `%`, e.g., `'my_atoms(2)%id'`, where the indices follow the Fortran order and the declared bounds, and an index out of bounds, a section, or a substring raises `RuntimeError`. Without `module`, `symbol` is the name of a symbol in the library, read as `ctype` (default `c_int`) and, when `shape` is given, as an array of that shape in Fortran order, which the NumPy view shows reversed. With nvfortran, such a symbol can be a storage block that holds several variables, and the read starts at the beginning of the block. A name that is not in the module file raises `RuntimeError`, which is also an `AttributeError`, so `hasattr()` returns `False` for it. With both `ctype` and `shape`, `getValue` reads such a name from its symbol in the library instead, if there is one.

- **`dl.setValue(symbol, value, module='', debug=False)`**
  Writes `value` into a variable of `module` as an assignment to `dl.modules.<module>.<symbol>` does (see [Reads and writes](#reads-and-writes)). `symbol` may be a path to a member separated by `%`, e.g., `'my_atom%id'`. It raises `RuntimeError` when `module` is not given, when the module has no variable of that name, and for an array element, a parameter, a procedure pointer, or an unallocated variable.

  Example:
  ```python
  v = lib.getValue('var01_of_real', module='yourmodule')
  lib.setValue('var01_of_real', 3.14, module='yourmodule')
  ```

#### Byte‑level setters (static methods on `DL_DL`)

These static methods write a value directly into Fortran memory at a given address:

| Method                              | Target type                     | Width                     |
|-------------------------------------|---------------------------------|---------------------------|
| `DL_DL.setInt(entity, val)`         | `c_byte` to `c_long`            | size of `entity`          |
| `DL_DL.setLong(entity, val)`        | `c_long`                        | 8 B                       |
| `DL_DL.setChar(addr, length, val)`  | `c_char`                        | variable                  |
| `DL_DL.setBool(entity, val)`        | `c_bool`                        | 1 B                       |
| `DL_DL.setFloat(entity, val)`       | `c_float`                       | 4 B                       |
| `DL_DL.setDouble(entity, val)`      | `c_double`                      | 8 B                       |
| `DL_DL.setComplex(entity, val)`     | `c_complex4`, `c_complex8`      | 8 B, 16 B                 |
| `DL_DL.setArray(entity, val)`       | NumPy view                      | whole array               |

`setInt` raises `RuntimeError` for a value that is not an integer within the range of the type, and `setLong` raises `struct.error`. DL_PY2F writes an `integer(8)` variable or member with `setInt`. `setChar` pads the value with blanks to `length` characters. `setArray` applies the checks of [Reads and writes](#reads-and-writes) before it copies the value into the view.

#### DL_DT — derived‑type proxy

`DL_DT` is a Python proxy for a Fortran derived‑type instance. It does not own the Fortran memory; it provides read and write access to the fields of the type via Python's dot syntax. Given the following Fortran module:
```fortran
module yourModule

    type type_01
        real(kind=8) :: rvar01 = 1.0
    endtype type_01

    type type_02
        integer         :: ivar04 = 1004
        type(type_01)   :: t1ar01(3)
        character(len=25) :: cvar01 = 'char 01'
    endtype type_02

    type type_04
        character(len=25)          :: cvar01
        integer(kind=8)            :: iarr02(2,3,4)
        type(type_02), allocatable :: t2ar02(:,:)
    endtype type_04

    type(type_04) :: var_of_t04

endmodule yourModule
```

you can access its fields from Python as follows:
```python
dt = lib.getValue('var_of_t04', module='yourmodule')

# read and write scalar fields
dt.cvar01 = 'dl_py2f'

# access multi-dimensional arrays
dt.iarr02[1,2,3] = 123

# navigate nested derived types
dt.t2ar02[3,4].t1ar01[1].rvar01 = 3.41

# iterate over arrays of derived types
for elem in dt.t2ar02[:, 2]:
    print(elem.ivar04)
```

Key behaviours:

- **Lazy and cached.** Nested derived‑type members are constructed on first access. Accessing the same member repeatedly returns the same proxy object without constructing a new one.
- **Arrays of derived types** support multi‑dimensional indexing, iteration, `len()`, and properties `shape`, `ndim`, `dtype`, `size`, `T`, and `__array__`. Python‑style slicing (negative indices, `Ellipsis`, `None`) is also supported.
- **Pointer members** are dereferenced automatically. Linked-list structures (where a pointer member points to the same type) can be traversed by accessing the pointer member repeatedly (e.g., `node.next.next`); traversal stops when a null or unassociated pointer is encountered.
- **Member names** are in lower case. A member that the type does not have raises `AttributeError`.
- **Assignment** to a member writes as [Reads and writes](#reads-and-writes) lists, and a member array is written in place.
- **`dt.setValue(name, value)`** — sets a member value by name, dispatching to the appropriate byte‑level setter based on the member's type.

### 2.5 Verifying Fortran-to-Python reads

DL_PY2F reads the `.mod` files with a separate parser for each compiler, and no parser verifies the version of the compiler. Check every module variable that an application reads or writes, and repeat the check for each compiler, each version of it, and each set of compiler options with which the application is released, e.g., with and without 8-byte default integers.

1. Add to the library a `bind(c)` routine that prints the variables, and call it after each read and each write.
2. Run each read and each write in its own child process, so that a crash ends only that test. Start the script as `$ python3 -X faulthandler my_verify.py` to see the Python line at which a child crashed.
3. After a write, compare every other variable with its value before the write, to find a write that changed another variable.
4. Compare the values with those of a build with another compiler, e.g., gfortran or Flang.

The module below has such a routine, `my_print`:
```fortran
module my_module
    implicit none

    integer      :: my_count  = 3
    real(kind=8) :: my_energy = -1.5d0

contains
    subroutine my_print() bind(c, name='my_print')
        print '(a,i0)'     , 'Fortran: my_count  ', my_count
        print '(a,es24.16)', 'Fortran: my_energy ', my_energy
        flush(6)
    endsubroutine my_print
endmodule my_module
```

The script `my_verify.py` runs one read and one write, each in a child process:
```python
import os, sys
import dl_py2f

lib = dl_py2f.DL_DL('/path/to/libmy_app.so')
lib.moddir = '/path/to/my_modules'

def runTest(test):
    sys.stdout.flush()
    pid = os.fork()
    if pid == 0:
        test(lib.modules.my_module)
        sys.stdout.flush()
        lib.my_print()
        os._exit(0)
    return os.waitpid(pid, 0)[1]

assert runTest(lambda m: print('Python: my_count ', m.my_count, '\nPython: my_energy', m.my_energy)) == 0
assert runTest(lambda m: setattr(m, 'my_count', 4)) == 0
```

With gfortran 13.3.0, Flang 22.1.8, ifx 2026.2.1, and nvfortran 26.11, it printed:
```
Python: my_count  3
Python: my_energy -1.5
Fortran: my_count  3
Fortran: my_energy  -1.5000000000000000E+00
Fortran: my_count  4
Fortran: my_energy  -1.5000000000000000E+00
```

In the first child, Python reads the values that Fortran prints. In the second, the write changes `my_count`, and `my_energy` keeps its value. `runTest` returns the exit status of the child, which is not 0 when the child crashed. Compare the numbers in the `Python:` lines with those in the `Fortran:` lines in a script, so that a wrong value stops the check.

## Part 3 — Shared reference

### 3.1 Error handling and diagnostics

**Python-to-Fortran errors**

- *Fortran side:* Passing a key that does not exist terminates the process with an error message and exit status 231 for the scalar getters and the callback getter (Fortran has no exception mechanism), but crashes it without a message for the array getters, `getPyPtr`, every setter, `enquireShape`, and `enquireType`. On an object whose `_kwargs` is empty the outcome depends on the compiler. Only `enquireKey` returns normally for a missing key. The callback getter also terminates the process when the value of the key is not a function. This inconsistent behaviour will be improved in a future version.
- *Python side:* `py2f()` skips an entry of an unsupported type in `_kwargs` and reports it on stdout only with `debug > 2` (not for nested objects). It skips an entry whose property getter raises `KeyError` or `TypeError` in the same way, with a warning that names the type as the cause, while any other exception from a getter propagates out of `py2f()`.

**Fortran-to-Python errors**

- *Python side:* A read or a write that DL_PY2F does not support raises `RuntimeError` with a message that begins with `>>> DL_PY2F ERROR:`, e.g., for a name that the module does not have, a kind without a `ctypes` type, an index out of bounds, an array of another shape, an integer outside the range of its kind, or a write to a parameter. For a name that the module does not have, the exception is also an `AttributeError`, so `hasattr()` returns `False` and `getattr()` with a default returns the default. A write into a read-only NumPy view raises `ValueError`. `None` is not an error: it is the value of an unallocated variable or a disassociated pointer. `parseModule` raises `RuntimeError` for a file that it cannot parse, while `parseAllModules` prints a warning and goes on (see [section 2.4](#24-api-reference)).

**Diagnostic tools**

- Use `enquireKey` before `%get` or `%set` on any key that may be absent (Python-to-Fortran path).
- Use `dictType%keys()` to list all stored keys (Python-to-Fortran path).
- Use `enquireShape` and `enquireType` to confirm the dimensions and the type of an array before Fortran writes into it, as in [section 1.1](#11-getting-started) (Python-to-Fortran path).
- Use `enquireType` to inspect the stored type string; note that int32 array types are not detected (Python-to-Fortran path).
- Set `debug > 2` in `py2f()` to trace the conversion process (Python-to-Fortran path).
- Set `debug > 0` in `py2f()` to print the traceback when a callback fails ([section 1.3](#lifetime-and-error-handling)).
- Build DL_PY2F with gfortran, `-DCMAKE_BUILD_TYPE=Debug`, and `-DCMAKE_Fortran_FLAGS=-fcheck=all` when a crash without a message may come from a missing key. On an object with a non-empty `_kwargs`, such a build stops at a missing key with "Fortran runtime error: Pointer actual argument 'metaobj' is not associated" and exit status 2, where the Release build crashes without a message (Python-to-Fortran path).
- Use `dl.symbols` and `dl.searchSymbol` to list the symbols of a library, and `dl.parseModule(..., debug=True)` to print what DL_PY2F parsed from a module file of gfortran or nvfortran (Fortran-to-Python path).
- Check reads and writes against values that Fortran prints, as in [section 2.5](#25-verifying-fortran-to-python-reads) (Fortran-to-Python path).

### 3.2 Compatibility and limitations

**Compiler support**

| Path                   | gfortran | ifort / ifx | flang  | nvfortran |
|------------------------|----------|-------------|--------|-----------|
| Python-to-Fortran      | Yes      | Yes         | Yes    | Yes       |
| Fortran-to-Python      | Yes      | ifx         | Yes    | Yes       |

The Fortran-to-Python path reads the `.mod` files of gfortran, ifx, Flang, and nvfortran in the versions that [Fortran-to-Python tests](#fortran-to-python-tests) lists. It was not tested with ifort. No test used GPU offload: the tests with nvfortran ran on the CPU.

**Toolchain and dependency requirements**

| Tools & Libraries             | Min. version | Note                          |
|:------------------------------|:-------------|:------------------------------|
| g++/gfortran                  | 11           |                               |
| OR icpc/ifort                 | 17           |                                             |
| OR icpx/ifx                   | 2024         |                                             |
| OR clang++/flang              | 22           |                                             |
| OR nvc++/nvfortran            | 26.1         |                               |
| cmake                         | 3.16         |                               |
| python3-dev                   | 3.9          |                               |
| python3-numpy                 | 1.21.5       |                               |

The package names above are Ubuntu-based; they may vary on other operating systems.

**Installation**
See [Getting DL_PY2F](#getting-dl_py2f) for instructions on installing from source, Debian PPA, or PyPI.

**Runtime requirements**

- NumPy ≥ 1.21.5. Older versions may lack the `__array_interface__` fields needed for zero‑copy. Zero‑copy is a best‑effort feature.
- MPI: DL_PY2F itself never calls `MPI_Init` or `MPI_Finalize`; see [section 3.3](#33-mpi--multi-instance-usage).

**Known limitations**

- **Character arrays.** Due to 8-byte alignment, only the first character of each element in a `numpy.S` array reaches Fortran. 2D character arrays are not supported.
- **int32 partially tested.** The int32 paths remain functional but receive less testing than int64. Prefer int64 for new code.
- **Not thread‑safe.** The internal data structures (e.g., the `dictType` linked list on the Fortran side, the struct cache on the Python side) have no locking. If multiple threads access the same `dictType` handle or call `py2f()` concurrently, data corruption or crashes can occur. All access to shared handles must be serialised by the application developer. This is a common limitation of Fortran data structures in general, as the language has no built-in concurrency primitives such as mutexes.
- **Callback exceptions.** A Python exception raised inside a callback cannot propagate back through Fortran. Fortran receives -1 or NaN instead and must check it ([section 1.3](#lifetime-and-error-handling)).
- **Complex types.** Supported on the Fortran-to-Python path. Complex arrays are not yet supported on the Python-to-Fortran path but will be added in a future version.
- **Unknown dtypes.** Structured arrays are unpacked per field (see [section 1.6](#16-data-model)). `float32` and `bool` arrays do not reach Fortran, and a dtype that `py2f()` does not convert, e.g., `complex128`, makes `py2f()` raise `TypeError`.
- **Strided views.** `py2f()` passes the raw memory address without checking strides. Non‑contiguous NumPy views will produce incorrect data on the Fortran side; ensure arrays are contiguous before calling `py2f()`.
- **Scalar getter leak.** `getChar` and `getCCharArray` leak up to 295 bytes per call, and `getCLogical` leaks up to 41 bytes per call. The other scalar getters do not leak. Read these values once, outside any loop.

#### Fortran-to-Python tests

The Fortran-to-Python path of this version was tested on x86-64 Linux with gfortran 13.3.0, Flang 22.1.8, ifx 2026.2.1, and nvfortran 26.11, each at `-O0` and `-O2` with default and 8-byte default integers, and at `-O2` with and without `-g`. Each build held 296 module variables, parameters, and members of derived types. Python read each of them by attribute and with `getValue` and wrote the variables by assignment and in place, each test in its own child process, as in [section 2.5](#25-verifying-fortran-to-python-reads). Every read gave the value that Fortran printed, with logical arrays as integer views, and no write changed another variable or crashed. The builds with and without `-g` gave the same results. The tests covered:

- scalars of `integer` kinds 1, 2, 4, and 8, `real` kinds 4 and 8, `complex` kinds 4 and 8, `logical` kinds 1, 2, 4, and 8, the default kinds, and `character` of lengths 1, 8, and 16
- arrays of rank 1 to 3 of `integer` kinds 1, 4, and 8, `real` kinds 4 and 8, `complex` kind 8, `logical` kinds 1 and 4, the default kinds, and `character` of length 16, some with lower bounds other than 1
- variables with and without initial values, with the `target`, `protected`, `bind(c)`, `allocatable` (allocated and unallocated), or `pointer` (associated and null) attribute, and parameters
- derived types with scalar, array, and nested members, arrays of a derived type of rank 1 and 2, allocatable arrays of a derived type, and pointers to a derived type
- names that are part of other names, e.g., `x` and `max_x`, and modules whose default access is `private`

The same tests passed with NumPy 1.26.4 to 2.5.5 and Python 3.9.25, 3.11.15, 3.12.13, and 3.14.4, on a gfortran 15.2.0 build and on the gfortran, Flang, and ifx builds above at `-O2`. Python 3.13 was not tested. The [example](https://github.com/stfc/dl_py2f-example) passed its Fortran-to-Python checks with all four compilers.

Version 1.4.2 reads wrong values and writes into neighbouring variables without an error, or crashes, for many of these entities with all four compilers, and fails to read derived types with Python 3.14. Check the reads of an application with each new compiler release, as [section 2.5](#25-verifying-fortran-to-python-reads) describes.

#### Toolchain notes

- **Existing code.** DL_PY2F works with the compilers above, while an application can use only those that also build its existing Fortran code and the dependencies bundled with it. For example, nvfortran 26.1 and 26.11 stopped with an internal compiler error on one source file of a code tested with DL_PY2F, and nvfortran 26.1 rejected one of these dependencies. Turn off optional dependencies where possible, and list the compilers that still fail as unsupported.
- **Compiler wrappers.** A compiler wrapper can add options to every compilation and every link. On Ubuntu 24.04, `mpifort.mpich` and `mpicc.mpich` add `-Wl,-Bsymbolic-functions` and `-flto=auto`, and `mpifort.mpich` also adds `-O2`, `-fallow-argument-mismatch`, and `-fallow-invalid-boz`. `MPICH_FC` replaces the compiler but keeps the gfortran options of the distribution, some of which Flang rejects. Print the final command line with `$ mpifort -show` and check the options that the wrapper adds, in particular when one shared library calls a routine in another ([section 3.6](#36-calling-python-from-inside-an-existing-fortran-library)).
- **Intel MPI and CMake.** The FindMPI module of CMake 3.28 looks for `mpiifort`, `mpiicc`, and `mpiicpc`, which call `ifort`, `icc`, and `icpc` unless `I_MPI_F90`, `I_MPI_CC`, and `I_MPI_CXX` are set, while oneAPI 2026 ships only `ifx`, `icx`, and `icpx`. Name the wrapper (`-DMPI_Fortran_COMPILER=mpiifx`) and set `I_MPI_F90=ifx`, `I_MPI_CC=icx`, and `I_MPI_CXX=icpx`, or use a CMake whose FindMPI lists `mpiifx` first, such as CMake 4.2.
- **OpenMP with LLVM.** The OpenMP runtime of Flang is a separate package that must match the compiler version, e.g., `libomp-22-dev` for Flang 22, and FindOpenMP fails without it. Pass the compiler option for OpenMP to the link of every shared library that uses OpenMP, e.g., through `CMAKE_SHARED_LINKER_FLAGS`, as such a library otherwise fails to load under LLVM with an undefined `__kmpc_*` symbol.
- **nvfortran and `class(*)` pointer components.** nvfortran 26.1 and 26.11 stop with the internal compiler error "symbol array$sd is an inconsistent array descriptor" on `x%array => null()` for a component `class(*), pointer :: array(:)`. `nullify(x%array)` compiles.

### 3.3 MPI / multi-instance usage

DL_PY2F itself does not call `MPI_Init` or `MPI_Finalize`, nor does it manage MPI communicators. MPI lifecycle and communicator management are entirely the application developer's responsibility. Two patterns are supported, and the choice between them depends on the trade-off between simplicity and memory efficiency.

#### Model A — one Python interpreter per MPI rank

In this model every MPI rank launches its own Python interpreter and loads the same Fortran shared library independently. Each rank has its own copy of the Python object, its own `py2f()` handle, and its own `dictType` on the Fortran side. Each rank's DL_PY2F state and buffers are independent; cross-rank data exchange is handled by the application developer via MPI as usual.

This is the simplest approach: there are no cross-rank pointer hazards, no shared-state coordination, and the standard DL_PY2F workflow ([sections 1.1](#11-getting-started)–[1.2](#12-workflow)) applies on each rank without modification. The cost is that Python start-up and memory usage scale with the number of ranks. Launch with:
```bash
$ mpirun -np 2 python3 user_script.py
```

A minimal Fortran interface for this model:
```fortran
integer(c_int) function interface_app(objPtr) bind(c)

    use iso_c_binding
    use mpi
    use DL_PY2F, only: PyType, dictType, ptr2dict

    type(PyType)           , intent(in) :: objPtr
    type(dictType), pointer             :: PyObj
    real(kind=8)  , pointer             :: forces(:,:)
    integer                             :: ierror
    logical                             :: initialised, finalised

    ! stop once MPI has been finalised
    call MPI_FINALIZED(finalised, ierror)
    if(finalised) then
        interface_app = 1
        return
    endif

    ! initialise MPI on the first call only
    call MPI_INITIALIZED(initialised, ierror)
    if(.not.initialised) call MPI_INIT(ierror)

    ! convert handle and alias forces array
    allocate(PyObj, source=ptr2dict(objPtr))
    call PyObj%get('forces', forces)

    call do_work(forces)

    ! teardown
    call PyObj%finalise()
    deallocate(PyObj)
    nullify(forces)

    interface_app = 0

endfunction interface_app

integer(c_int) function finalise_app() bind(c)

    use iso_c_binding
    use mpi

    integer :: ierror
    logical :: initialised, finalised

    call MPI_INITIALIZED(initialised, ierror)
    call MPI_FINALIZED(finalised, ierror)
    if(initialised .and. .not.finalised) call MPI_FINALIZE(ierror)
    finalise_app = 0

endfunction finalise_app
```

Each rank has its own independent `py2f()` handle and `dictType`. In this example the interface function initialises MPI on its first call and returns an error once MPI has been finalised, as MPI cannot start again in one process. Python calls `finalise_app()` once at the end of the run, as the code that calls `MPI_Init` must also call `MPI_Finalize`. MPI can equally be initialised elsewhere, e.g., via `mpi4py` on the Python side or in the existing Fortran codebase, and DL_PY2F itself needs no `mpi4py`. Cross-rank communication is handled via standard MPI calls as usual:

- Every rank runs its own callback. When the callback writes files or keeps state, let it do so on rank 0 only, and broadcast its results to the other ranks.
- When each rank runs its own Python code, e.g., an optimiser, broadcast the inputs before each calculation and the results after it, as the values on different ranks can differ in the last digits.

#### Model B — single Python interpreter with MPI distribution

In this model only rank 0 runs the Python interpreter. A compiled binary (`app.x`) embeds the Python interpreter on rank 0 and runs a pure MPI replica loop on all other ranks. The key mechanism is a C function-pointer broadcast: rank 0 registers a Fortran wrapper function via `c_funloc`, stores the pointer in a C-level global, and broadcasts it to all ranks so that every rank enters the same Fortran wrapper simultaneously.

This saves memory because Python runs on only one rank. This model also extends to support taskfarming parallelism, where each workgroup has its own Python interpreter and MPI ranks, as used in ChemShell. The trade-off is that the developer must coordinate the broadcast explicitly: never call the wrapper directly on rank 0 without broadcasting first, and if multiple wrappers are needed, a more elaborate dispatch mechanism is required (e.g., a registry mapping task IDs to function pointers, as used in ChemShell). Launch with:
```bash
$ mpirun -np 2 app.x user_script.py
```

A typical implementation involves three source files in addition to the application's Fortran code. In this example the MPI operations are placed in C for simplicity, but they can equally be implemented in Fortran:
```
my_project/
├── main.c         # C main program (embeds Python on rank 0)
├── parallel.c     # C helper for function-pointer broadcast
├── app.f90        # Fortran module: registration, interface, wrapper
├── my_code/       # my existing Fortran application code
├── dl_py2f/       # DL_PY2F library
├── CMakeLists.txt # builds app.x binary
└── user_script.py # Python entry point (runs on rank 0 only)
```

The C main program initialises Python on rank 0, runs the user script, and coordinates the broadcast:

**main.c**
```c
int main(int argc, char **argv) {

    // initialise MPI first (all ranks)
    MPI_Init(&argc, &argv);
    int rank;
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);

    // register the Fortran wrapper (all ranks)
    extern void register_app(void);
    register_app();

    if (rank == 0) {
        // root: start Python, run the user script
        Py_Initialize();
        if (argc > 1) PyRun_SimpleFile(fopen(argv[1], "r"), argv[1]);

        // signal replicas to stop
        parallel_c_end_replicas();

        Py_Finalize();
    } else {
        // replicas: wait for broadcasts from root
        parallel_c_run_replicas();
    }

    MPI_Finalize();
}
```

The Fortran module registers the wrapper at startup, provides the `bind(c)` entry point that Python calls via ctypes, and defines the wrapper that all ranks execute after the broadcast:

**app.f90**
```fortran
module AppModule

    use iso_c_binding
    implicit none

    ! C functions defined in parallel.c
    interface
        integer(c_int) function parallel_c_exec_root() &
            bind(c, name='parallel_c_exec_root')
        endfunction parallel_c_exec_root

        integer(c_int) function parallel_c_get_comm() &
            bind(c, name='parallel_c_get_comm')
        endfunction parallel_c_get_comm

        subroutine parallel_c_register(func) &
            bind(c, name='parallel_c_register')
            use iso_c_binding
            type(c_funptr), value :: func
        endsubroutine parallel_c_register
    endinterface

    contains

    ! called from Python via ctypes; triggers broadcast + wrapper
    subroutine interface_app() bind(c)
        integer(c_int) :: ierror
        ierror = parallel_c_exec_root()
    endsubroutine interface_app

    ! executed on ALL ranks after broadcast
    subroutine wrapper_app()
        use mpi
        integer(c_int) :: comm_world
        comm_world = parallel_c_get_comm()
        call actual_work(comm_world)
    endsubroutine wrapper_app

    ! called once at startup; stores wrapper_app pointer in C
    subroutine register_app() bind(c, name="register_app")
        use iso_c_binding
        type(c_funptr) :: wrap_pointer
        wrap_pointer = c_funloc(wrapper_app)
        call parallel_c_register(wrap_pointer)
    endsubroutine register_app

endmodule AppModule
```

The C helper manages the function-pointer broadcast between root and replicas:

**parallel.c**
```c
#include <mpi.h>

// file-scope global holding the wrapper function pointer
static void (*func_ptr)(void) = NULL;

// called from Fortran register_app to store the pointer
void parallel_c_register(void (*func)(void)) { func_ptr = func; }

// broadcast func_ptr from root to all replicas
static int parallel_c_broadcast(void) {
    MPI_Bcast(&func_ptr, sizeof(func_ptr), MPI_BYTE, 0, MPI_COMM_WORLD);
    return func_ptr ? 0 : -1;
}

// root: broadcast pointer then call wrapper (called from Python via ctypes)
int parallel_c_exec_root(void) {
    parallel_c_broadcast();
    if (func_ptr) func_ptr();
    return 0;
}

// root: broadcast NULL to signal replicas to exit
void parallel_c_end_replicas(void) {
    func_ptr = NULL;
    parallel_c_broadcast();
}

// replicas: loop waiting for broadcasts; exit when NULL is received
void parallel_c_run_replicas(void) {
    while (1) {
        parallel_c_broadcast();
        if (!func_ptr) break;
        func_ptr();
    }
}

MPI_Comm parallel_c_get_comm(void) { return MPI_COMM_WORLD; }
```

The following diagram illustrates the complete execution sequence for Model B. All ranks initialise MPI and register the wrapper together. Then root starts Python and runs the user script, while replicas enter a loop waiting for broadcasts. Each time Python calls `interface_app()`, root broadcasts the wrapper pointer and all ranks execute it. The replicas remain in the loop, ready for the next broadcast, so `interface_app()` can be called any number of times. Root signals replicas to exit the loop by broadcasting a null pointer (`end_replicas`).

**Model B sequence**: Legend: `[C]` = C code, `[F]` = Fortran code, `[Py]` = Python interpreter
```
    ROOT (rank 0)                          REPLICAS (rank ≠ 0)
         │                                        │
 ┌───────▼────────────────────────────────────────▼───────────┐
 │ [C]   MPI_Init()                                           │
 │ [C→F] register_app()   (c_funloc → func_ptr = wrapper_app) │
 └───────┬────────────────────────────────────────┬───────────┘
         │                                        │
 ┌───────▼───────────────────────┐        ┌───────▼──────────────────┐
 │ [C]   Py_Initialize()         │        │ [C] run_replicas()       │
 │ [Py]  PyRun_SimpleFile(...)   │        │     MPI_Bcast            │
 │   └► [F] interface_app()      │        │      │ (blocking wait)   │
 │       └► [C] exec_root()      │        │      │                   │
 │           MPI_Bcast ──────────┼─ sync ─┼──────┘                   │
 │           func_ptr()          │        │   func_ptr()             │
 │ [F]       └► wrapper_app()    │        │ [F]  └► wrapper_app()    │
 │               └► actual_work()│        │         └► actual_work() │
 └───────┬───────────────────────┘        └──────────┬───────────────┘
         │                                           │
 ┌───────▼───────────────────────┐        ┌──────────▼──────────────┐
 │ [C]   end_replicas()          │        │ (exit run_replicas)     │
 │       Py_Finalize()           │        └──────────┬──────────────┘
 └───────┬───────────────────────┘                   │
         │                                           │
 ┌───────▼───────────────────────────────────────────▼──────┐
 │ [C]   MPI_Finalize()                                     │
 └──────────────────────────────────────────────────────────┘
```
#### General notes

- **Multiple wrappers.** For more complex scenarios involving multiple applications or repeated invocations, a more elaborate coordination mechanism is needed. For example, ChemShell uses a linked-list registry mapping application IDs to function pointers, broadcasts the task ID instead of the pointer itself, keeps the replica loop running indefinitely, and provides an explicit exit signal to terminate it.
- **MPI lifecycle.** DL_PY2F does not virtualise MPI communicators, nor does it call `MPI_Init` or `MPI_Finalize`. The timing of handle creation and destruction is entirely the application's responsibility.
- **Existing code that finalises MPI.** One process can then run the existing code only once. Initialise the code once, calculate many times, and finalise at exit, e.g., with one instance kept in a Python object. Tests with Open MPI, MPICH, and Intel MPI, through `mpif.h`, `use mpi`, and `use mpi_f08`, passed with an interface library that defined the Fortran symbols `mpi_finalize_` and `mpi_finalize_f08_` as routines that only set `ierror` to 0. With only the C symbol `MPI_Finalize` defined, they failed with Open MPI and with `mpi_f08`. In these tests the interface library was loaded before the existing library and the Fortran library of MPI, and the run ended with one call to `PMPI_Finalize`. The replacement applies to every library loaded later. The existing code may also set a flag at its first initialisation and skip every later one. MPICH stopped with "Too many communicators" in a test whose code set communicators to null at each finalisation without freeing them. The lasting fix is a change to the existing code.
- **MPICH on Ubuntu 24.04.** `mpirun.mpich -n 2` starts two processes in which `MPI_Comm_size` returns 1, without an error. Run MPICH programs with the `mpirun` of Open MPI there, and print the number of ranks at start to compare it with the number given to `mpirun`.
- **MPI module files.** A Fortran module file, e.g., `mpi.mod`, can be read only by the compiler that wrote it. Use `include 'mpif.h'` or an MPI built with the same compiler. Flang 22 rejects the `MPI_SIZEOF` interfaces in the Open MPI `mpif.h` of Ubuntu 24.04, and the FindMPI module of CMake then fails its Fortran test. The MPICH `mpif.h` has no such interfaces and works with Flang.
- **Thread safety.** DL_PY2F contains no locks. When using MPI with multithreading, all access to shared handles must be serialised by the application developer.
- **Quick launch.** Model A: `mpirun -np 2 python3 user_script.py`. Model B: `mpirun -np 2 app.x user_script.py`. Note that the `main.c` example above passes `argv[1]` directly to `PyRun_SimpleFile`; in production, the developer should add proper command-line argument handling.

### 3.4 Common pitfalls and reminders

**Python-to-Fortran pitfalls**

- Aliased arrays fetched with `readonly=.false.` must never be `deallocate`d on the Fortran side; use `nullify` only. See [section 1.7](#17-memory-ownership) for the full ownership matrix.
- When using `py2f`, ensure `_kwargs` entries use supported types (see [section 1.6](#16-data-model)). Unsupported types are skipped and reported only with `debug > 2`, and Fortran then does not find the key. Run `py2f(obj, debug=3)` once during development.
- Scalars (`int`, `float`, `bool`) in `_kwargs` are immutable and cannot be written back from Fortran. Use a one-element array instead for any value that Fortran needs to modify (see [section 1.4](#14-advanced-class-features)).
- When the calling Fortran code is compiled with nvfortran 26.1 at `-O2` or `-O3`, or with nvfortran 26.11 at `-O2`, the only level tested with it, `%get` with the default `readonly=.false.` returns wrong data and corrupts memory for a field of a NumPy structured array, e.g., a field of `_mega`. With 26.1, `-O0` and `-O1` work, contiguous arrays are not affected, and the optimisation level of DL_PY2F does not matter. The workaround is to use `readonly=.true.` (safe mode) for such fields and then `%set` to write changes back. Use the C preprocessor `#ifdef __NVCOMPILER` guard to apply this selectively:
```fortran
#ifdef __NVCOMPILER
! nvfortran workaround: force a copy with readonly=.true.
call PyObj%get('tags', tags, readonly=.true.)
tags = tags + 100
call PyObj%set('tags', tags)
deallocate(tags)
#else
! gfortran/ifort/ifx/flang: direct read/write access
call PyObj%get('tags', tags)
tags = tags + 100
#endif
```
- A `.f90` file with such a guard is preprocessed only with `-cpp` (gfortran), `-fpp` (ifx), or `-Mpreprocess` (nvfortran). Flang evaluates the guard without an option, but defines macros such as `__flang__` only with `-cpp`. An `if()` on `CMAKE_Fortran_COMPILER_ID` in CMake must test the IDs that current compilers report: `GNU`, `LLVMFlang` (Flang), `IntelLLVM` (ifx), and `NVHPC` (nvfortran).

**Fortran-to-Python pitfalls**

- On the Fortran-to-Python path, `DL_DT` proxies are cached; dropping all Python references invalidates the cache entry, not the Fortran memory.
- Give `moddir` only the module files of the build whose library Python loads, and create the `DL_DL` object once (see [section 2.3](#23-initialisation-and-teardown)).
- Check every module variable that the application reads or writes, and repeat the check for each compiler and each set of compiler options (see [section 2.5](#25-verifying-fortran-to-python-reads)).
- Spell the members of a `DL_DT` in lower case.
- With `module`, `getValue` ignores `ctype` and `shape` for a name in the module file. Without `module`, it takes `shape` in Fortran order (see [section 2.4](#24-api-reference)).
- Check with `nm -D` that only one of the loaded libraries defines each module variable that Python reads. With a second definition, a library can use its own copy, and Python can read a copy that the Fortran code does not use. A second definition comes from a module compiled into two libraries, and with ifx it has also appeared as a weak (`V`) definition in a library that only uses the module.
- A linker version script that exports only the entry points of a library hides its module variables from `DL_DL`, which then raises an exception for each of them.

**General**

- Keep the object that `py2f()` returns alive for as long as Fortran may call a callback, and the NumPy arrays that Fortran aliases alive for as long as Fortran uses them (see [section 1.3](#lifetime-and-error-handling)). DL_PY2F does not extend lifetimes.
- Flush unit 6 in Fortran before every call into Python, and flush stdout in Python before a callback returns a failure or calls `os._exit` (see [section 1.3](#lifetime-and-error-handling)).
- When a Python framework calls the existing code through a calculator object, compare on every call the structure in the framework with what the code read at start-up, e.g., the species and the cell, as the framework may store a new structure before it calls the calculator and then report no change. When the code appends every run to one output file, parse only the latest block.
- If the existing Fortran codebase has memory leaks, they will accumulate on every call to the interface function. This is not a DL_PY2F issue, but it can become critical in applications that call the interface many times (e.g., molecular dynamics), especially under MPI where each rank leaks independently.
- A single process can use DL_PY2F with multiple Fortran shared libraries simultaneously (e.g., multiple `DL_DL` instances or multiple `py2f()` handles for different objects), provided the Fortran libraries do not have conflicting symbols.

### 3.5 Utility modules (`dl_py2f.utils`)

DL_PY2F ships a set of utility modules under `dl_py2f.utils`. The modules listed below are those used by the library itself or expected to be useful to application developers. Import them as, for example, `from dl_py2f.utils import objutils`.

#### `objutils` — object initialisation

- **`@init(inherit=(), init=(), priorities=(), inheritfrom=None)`** — decorator for `__init__` methods. Automates attribute inheritance from base classes and initialisation from `_kwargs` / `_internals` dictionaries. See [section 1.4](#14-advanced-class-features) for advanced class features.
- **`inheritAttrs(obj, inherit, inheritfrom)`** — merges sequence and dict attributes from base classes into `obj`.
- **`initAttrs(obj, init, priorities)`** — processes each attribute dictionary listed in `init`, respecting `priorities` ordering. Delegates to property setters where defined.
- **`checkType(obj, cls, info, chksubcls)`** — checks or converts `obj` to an instance of `cls`. Raises `TypeError` on failure.
- **`getDeepCopy(obj)`** — returns a deep copy of `obj`, handling NumPy arrays and nested structures.
- **`getType(obj)`** — returns the type of `obj` as a string, distinguishing NumPy arrays, ctypes objects, and plain Python types.
- **`obj2dict(obj)`** — converts an object's attributes to a dictionary.
- **`setAttr(obj, attr, val)`** — sets a possibly nested attribute (e.g., `'child.coords'`) on `obj`.
- **`getAttr(obj, attrname)`** — retrieves a possibly nested attribute from `obj`.

#### `nputils` — NumPy helpers

- **`RecArray`** — a `numpy.recarray` subclass used as the backing store for `_mega`. Key methods:
  - `expand(N, axis=0)` — resizes the array to `N` elements, copying the first element into new slots.
  - `setField(buff, field=None, factor=1.0)` — writes values into a named field in place, with optional scaling.
  - `getDtype(field)` — returns the dtype of a named field.
- **`SymArray`** — a `numpy.ndarray` subclass for symmetric matrices; assignments to `(i,j)` are automatically mirrored to `(j,i)`.
- **`getDTypeFromObj(obj, dictname='_kwargs')`** — constructs a `numpy.dtype` from the fields of a data‑class object. Used when building `_mega`.
- **`setField(a, buffer)`** — standalone function; writes `buffer` into array `a` in place.
- **`bytes2str(arr)`** — converts a NumPy byte‑string array to a list of Python strings.
- **`tolist(arr)`** — like `ndarray.tolist()` but converts byte strings to `str`.

#### `modutils` — shared‑library loading

- **`getSharedLib(modname, location, mode=RTLD_GLOBAL, debug=0)`** — loads a shared library (`.so`) via `ctypes.CDLL`. Returns the library handle or `None` on failure.
- **`getLinkedLib(modname, location, mode=RTLD_GLOBAL, is_linked=False)`** — loads a shared library only if it is already linked into the process.
- **`isLinked(modname, location)`** — returns `True` if the named library is linked. This works by loading the `.so` and calling an `isLinked()` function that must be compiled into it. The application developer must include a minimal Fortran file (e.g., `linked.f90`) in their shared library:
  ```fortran
  integer(c_int) function isLinked() result(linked) bind(c)
      use iso_c_binding
      linked = 1
  endfunction isLinked
  ```
- **`importModule(modname, filepath, relative_dir='.', suppress_warning=True)`** — dynamically imports a Python module from a file path.

#### `fileutils` — file operations

- **`archiveFile(filename, dir='.', copy=False, suffix='.OLD', keep_extension=False)`** — moves (or copies if `copy=True`) a file, or each file of a list or tuple, to `filename.OLD` (or the given suffix) in `dir`. With `keep_extension=True` the suffix goes before the extension, e.g., `out.OLD.log`. Overwrites the destination silently if it already exists.
- **`archiveDir(dirname, suffix='.OLD', mkdir=True)`** — moves a directory to `dirname.OLD`. Overwrites the destination silently if it already exists. If `mkdir=True`, recreates the original directory after moving.
- **`prependDir(dirname, filenames)`** — joins `dirname` to a file name, or to each file name of a list or tuple, and returns the result of the same type.
- **`file2text(filename, case='input', error_return='', preceding_newline=False, trailing_newline=False, prefix='')`** — reads the file `prefix/filename` and returns its contents as a string, optionally converting case and adding a newline at either end. For a missing file it returns `filename` with the default `error_return=''`, raises `FileNotFoundError` with `error_return=None` or `False`, and returns `error_return` otherwise.
- **`getChoppedMasks(filename, section_key, closing_key='', return_start_lines=False)`** — extracts named sections from a text file delimited by `section_key` markers. With `return_start_lines=True` it also returns the line numbers at which the sections start.

#### `miscutils` — miscellaneous helpers

- **`getCaller(levels=1)`** — returns the name and location of the calling function, useful for diagnostic messages.
- **`addWeakRef(obj)`** — attaches a weak‑reference callback to `obj` for finalisation tracking.
- **`runSysCmd(syscmd, stdinp='', stdout='', stderr='', shell=True)`** — executes a shell command via `subprocess` and returns its output.

#### `strutils` — string helpers

- **`str2num(s)`** — parses a numeric string into `int`, `float`, or a NumPy array.
- **`bytes2str(b)`** — decodes a `bytes` object to `str`.
- **`str2bytes(s)`** — encodes a `str` to `bytes`.
- **`inOrEq(s, ref)`** — case‑insensitive membership or equality test.

#### `dictutils` — dictionary helpers

- **`getDictEntry(dictObj, *args)`** — retrieves a value from a nested dictionary by following the chain of keys.
- **`hasDictEntry(dictObj, key1, key2=None)`** — tests whether a nested dictionary contains the given key path.
- **`getSortedKeys(dictObj, order=None)`** — returns dictionary keys sorted by a priority ordering, then alphabetically.
- **`mergeDicts(d1, d2)`** — recursively merges d2 into d1; array values are appended rather than replaced.
- **`getValue(d, key, case_sensitive=True, raiseError=True)`** — retrieves a value with optional case‑insensitive key matching.
- **`isKeyOf(d, key, case_sensitive=True)`** — tests whether a key exists in the dictionary, with optional case insensitivity.

#### `iterutils` — iteration and flattening helpers

- **`getFlattened(iter, unique=True)`** — flattens nested lists and tuples into a single list, optionally removing duplicates.
- **`getFlattenedIter(iter, sort=True)`** — flattens nested iterables using `itertools.chain`, with optional deduplication.
- **`findMapped(iter, mapping, case_sensitive=True)`** — finds elements of an iterable that appear as keys in a mapping.

#### `ctypeutils` — ctypes byte conversion

Low‑level converters used internally by the Fortran-to-Python path (`DL_DL.setValue`). Application code rarely needs these directly.

- **`int2intarray(i)`**, **`long2intarray(l)`**, **`float2intarray(f)`**, **`double2intarray(d)`**, **`bool2intarray(b)`** — convert a Python scalar to a ctypes‑compatible byte array for writing into Fortran memory at a given address.

#### `colours` — ANSI terminal colour constants

Provides named ANSI escape‑sequence constants (e.g., `_R` for red, `_G` for green, `CLR_` for reset) used internally by DL_PY2F for coloured debug output. Application code rarely needs these directly.

### 3.6 Calling Python from inside an existing Fortran library

A Python callback ([section 1.3](#13-callback-functions)) can also be called from a routine of the existing Fortran code, e.g., right after the code has computed forces, so that Python can read and change them before the code goes on. The existing code then calls a routine, here `my_hook`, which is defined in the interface layer and calls the Python function. When the existing code is linked into the interface layer from static archives ([Option A](#method-1-from-source-recommended)), the call to `my_hook` resolves at link time, and the subsections on the layout and the binding do not apply.

#### Layout of the libraries

When the existing code is available only as a shared library ([Option C](#method-1-from-source-recommended)), that library must call a routine that is defined in a library that links it. Three shared libraries handle this case:

| Library                      | Contents                                                                                                                       | Links                        |
|------------------------------|--------------------------------------------------------------------------------------------------------------------------------|------------------------------|
| `libmy_code.so`              | The existing code, with calls to `my_hook` added                                                                               | `libmy_code_dummy.so`        |
| `libmy_code_dummy.so`        | A dummy `my_hook` that only prints a message, which lets the existing code and its program build and run without Python        |                              |
| `libmy_app.so`               | The `bind(c)` entry points of the interface layer and the real `my_hook`                                                       | `libmy_code.so`              |

Python loads `libmy_app.so` only. The dynamic linker then loads `libmy_code.so` and binds its undefined `my_hook` to the definition in `libmy_app.so`, which comes first in the search order. The directory `example/hook` of [dl_py2f-example](https://github.com/stfc/dl_py2f-example) builds these three libraries, and its tests check the binding as described below.

#### Rules for a correct binding

A wrong binding gives no error: the dummy subroutine runs, and the program carries on. Each of the following made the dummy subroutine run in tests with gfortran, ifx, Flang, and nvfortran, unless compilers are named:

- `my_hook` moved into a Fortran module, which gives it another symbol name
- a linker version script on `libmy_app.so` that exports only the entry points
- `libmy_code.so` opened from Python before `libmy_app.so`, in any mode, or another library that defines `my_hook` opened first with `RTLD_GLOBAL`
- the dummy subroutine moved into `libmy_code.so`, linked with `-Wl,-Bsymbolic-functions`
- the dummy subroutine in the same source file as its caller, which ifx, Flang, and nvfortran inline at `-O2` and above
- link-time optimisation with the dummy subroutine inside `libmy_code.so` (ifx and Flang)

Keep `my_hook` an external procedure outside any module, keep the dummy subroutine in a separate library, and keep the message that the dummy subroutine prints, as this message is the only sign at run time that the wrong routine ran. Open `libmy_app.so` first, and never open `libmy_code.so` from Python before it, not even to list its symbols. Python may open `libmy_app.so` with `RTLD_LOCAL` or `RTLD_GLOBAL`. The binding is made when a library is first opened, as ctypes opens every library with `RTLD_NOW`. With the dummy subroutine in a separate library, the real `my_hook` still ran with all four compilers when `libmy_code.so` was linked with `-Wl,-Bsymbolic`. A compiler wrapper can add `-flto=auto` to every link (see [Toolchain notes](#toolchain-notes)), and link-time optimisation was tested only with the dummy subroutine inside `libmy_code.so`.

#### Checking the binding

Check the binding on every build. On x86-64, for the symbol name `my_hook_`:

1. `$ nm -D --defined-only libmy_app.so | grep -i my_hook` prints `T my_hook_`.
2. `$ nm -D -u libmy_code.so | grep -i my_hook` prints `U my_hook_`.
3. `$ readelf -rW libmy_code.so | grep -i my_hook` prints one `R_X86_64_JUMP_SLOT` line (`R_X86_64_GLOB_DAT` with `-fno-plt`). No line means that the call is bound inside `libmy_code.so`.
4. `$ readelf -d libmy_app.so | grep NEEDED` lists `libmy_code.so`.
5. `$ LD_DEBUG=bindings LD_DEBUG_OUTPUT=my_ld_debug python3 user_script.py`, then `$ grep my_hook my_ld_debug.*` shows one binding from `libmy_code.so` to `libmy_app.so`.

Only the fifth check catches a wrong load order. In tests, count the callbacks against the steps of the existing code, and check that the message of the dummy subroutine never appears.

#### Declarations of the hook

By default no compiler compares the declarations of one external procedure across separate libraries. Declare `my_hook` identically at its definition, at the dummy subroutine, and at every call site, as a subroutine with explicit arguments, and give each call site an explicit interface:
```fortran
interface
    subroutine my_hook(state, ierror)
        use my_module, only: my_state
        type(my_state), intent(inout) :: state
        integer       , intent(out)   :: ierror
    endsubroutine my_hook
endinterface

call my_hook(state, ierror)
if(ierror /= 0) call my_abort('The Python callback failed.')
```
A function defined in one place and called with `call` elsewhere worked in tests only because x86-64 returns an integer result in a register, which the caller ignored. With a `character` or derived-type result, the function wrote its result into the actual arguments, and the runs crashed, or corrupted data and exited with status 0. The dummy subroutine needs the same arguments, as gfortran rejects a call with more arguments than a visible definition has. When the existing code needs the status of the callback, pass it as an argument, as `ierror` above, and test it at every call site. Build a dummy subroutine whose argument is a derived type of the existing code after the module that defines the type (see `OBJECT_DEPENDS` in [Method 1](#method-1-from-source-recommended)).

#### Where to call the hook

- Call the hook right after the existing code has computed what Python may change, and before the code uses the result. If the call is placed earlier, Python receives none of the new data, and the code then overwrites the changes made in Python. If it is placed later, the code has already processed the result, e.g., symmetrised, constrained, and printed it, and does not process the changes made in Python. Put the call also inside any branch that skips the computation and reuses earlier results.
- Start each task of the existing code through the routines that its main program calls. In one test the driver computed the forces before it started the molecular dynamics of the existing code, which then reused these forces at step 0 without calling the hook, and the trajectory had one frame more than there were callbacks.
- The existing code does not call the hook exactly once per step: on some paths it never calls the hook, on some it calls the hook more than once per step, and on some it overwrites the result of the hook afterwards. A callback that stores data by step number must handle repeated and skipped steps, and the documentation of an interface must list the tasks that call its hook.

#### Data passed through the hook

The existing code may hold per-atom arrays in an order different from that of its input, e.g., grouped by element. Give Python the input order through explicit pack and unpack routines, and include in the tests an input for every way in which the two orders differ, e.g., an input with two element groups. When a routine writes a packed array only into the first group, it overruns that group once a second group exists, and a test input with one group cannot show this. In the tests, compare the values that Python receives with those that the existing code prints in the same run, not with a second run or a reference result, as runs differ in the last digits.

#### Changes to the existing code

- Keep the changes to the existing code as one patch per upstream release, not as copies of whole files, and pin that release, as an unpinned clone can check out a newer default branch for which no patch exists. Let the build apply the patch so that a second build changes nothing: skip the patch when it is already applied, reverse an older version of it when the patch file has changed, and stop with an error when no patch exists for the release that the build uses.
- Once the program of the existing code links the dummy library, the install rule of the existing code must install that library too, as the installed program otherwise does not start. Run the regression suite of the existing code on the modified tree.
- Build trees carry an absolute `RUNPATH`. The programs of a renamed or moved build tree do not start, as their libraries are still searched for under the original path, and `ldd` shows the dummy library as "not found".
