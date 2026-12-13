# DL_PY2F

[![DOI](https://joss.theoj.org/papers/10.21105/joss.08992/status.svg)](https://doi.org/10.21105/joss.08992)
[![dl_py2f-example](https://github.com/stfc/dl_py2f/actions/workflows/example.yml/badge.svg?branch=main)](https://github.com/stfc/dl_py2f/actions/workflows/example.yml)

# About

[`DL_PY2F`](https://github.com/stfc/dl_py2f) is an open-source library for the creation of modern interfaces and data structures in Python that can interoperate with existing scientific software written in Fortran and manipulate their data.
`DL_PY2F` is intended for use with Python-based software packages where data are managed using Python/NumPy and need to be accessed for computations performed by Fortran code. 
A great advantage of `DL_PY2F` for the application developers is that the attributes of the Python instance are conveniently retrieved by querying their names in a dictionary-like way on the Fortran side.
`DL_PY2F` also provides utility tools to facilitate initialisation and enhancement of the Python instances. 

## License

`DL_PY2F` is open source and released under [GNU Lesser General Public License v3.0](https://www.gnu.org/licenses/lgpl-3.0.en.html). It is available for download from the [repository](https://github.com/stfc/dl_py2f).

## Authors

`DL_PY2F` was created and implemented by You Lu at [STFC Scientific Computing](https://www.sc.stfc.ac.uk).

## Citing `DL_PY2F`

Applications using `DL_PY2F` should cite:

You Lu and Thomas W. Keal, "DL_PY2F: A library for Python-Fortran interoperability", *Journal of Open Source Software*, **11**(123), 8992 (2026). https://doi.org/10.21105/joss.08992

## Documentation

A comprehensive [Reference Manual](REFERENCE_MANUAL.md) is available, covering installation, usage, supported data types, MPI patterns, and the API.

## Project status

The Python-to-Fortran interoperability of version 1.4.4 has been tested with gfortran 13.3.0, Flang 22.1.8, ifx 2026.2.1, and nvfortran 26.11. When the calling Fortran code is compiled with nvfortran 26.1 at `-O2` or `-O3`, or with 26.11 at `-O2`, a field of a NumPy structured array must be retrieved and altered in the "safe mode" (`readonly=.true.`) due to a compiler bug.

:warning: **Warning:** The Fortran-to-Python interoperability is still in beta. It has been tested with the GNU compiler **gfortran** 13.3.0 and 15.2.0, the Intel compiler **ifx** 2026.2.1, the LLVM compiler **Flang** 22.1.8, and the NVIDIA HPC compiler **nvfortran** 26.11 (see [section 3.2 of the Reference Manual](REFERENCE_MANUAL.md#fortran-to-python-tests)). Version 1.4.2 reads wrong values and writes into neighbouring variables without an error, or crashes, for many declarations with all four compilers. Check the Fortran-to-Python reads of your application with each compiler (see [section 2.5](REFERENCE_MANUAL.md#25-verifying-fortran-to-python-reads)).

# Getting started

## Required libraries and tools


| Tools & Libraries             | Min. version | Note |
|:------------------------------|:-------------|:-----|
| g++/gfortran                  | 11           |      |
| OR icpc/ifort                 | 17           |      |
| OR icpx/ifx                   | 2024         |      |
| OR clang++/flang              | 22           |      |
| OR nvc++/nvfortran            | 26.1         |      |
| cmake                         | 3.16         |      |
| python3-dev                   | 3.9          |      |
| python3-numpy                 | 1.21.5       |      |

:bulb: The above package names are based on Ubuntu Linux. They may vary on other
       operating systems.

## Using and testing `DL_PY2F`

`DL_PY2F` is a mixed ABI/API-level infrastructure and interoperability library rather than a standalone end-user application. It is designed to be embedded into, and driven by, host scientific software rather than invoked directly by users. For this reason, the primary usage documentation for `DL_PY2F` is provided in the form of a complete, executable example repository. This example demonstrates the full end-to-end workflow, including configuration, compilation, and runtime interaction between Python and Fortran, in a realistic context. The example repository therefore serves as *executable documentation* for the project:

https://github.com/stfc/dl_py2f-example

The [example](https://github.com/stfc/dl_py2f-example) also works as a test bench for validating `DL_PY2F`. Please follow the instructions therein to compile and run it.

Apart from the source code on the [github repository](https://github.com/stfc/dl_py2f), `DL_PY2F` has also been published and deployed in a [launchpad.net PPA](https://launchpad.net/~dl-py2f/+archive/ubuntu/ppa) and can be installed systemwide using `apt`:

`$ sudo add-apt-repository ppa:dl-py2f/ppa`

`$ sudo apt update`

`$ sudo apt install dl-py2f`

:warning: Since Debian PPA does not allow underscore `_`, the package name published on [launchpad.net](https://launchpad.net/~dl-py2f/+archive/ubuntu/ppa) is **`dl-py2f`** but not `dl_py2f`.

:warning: The PPA package (amd64 only) may lag behind the latest release, so please check the version published on [launchpad.net](https://launchpad.net/~dl-py2f/+archive/ubuntu/ppa) and use a matching revision of the [example](https://github.com/stfc/dl_py2f-example), or install from source or [PyPI](https://pypi.org/project/dl-py2f) which always track the latest release.

:bulb: `sudo` access is required for installing system-wide packages using `apt`.

Alternatively, `DL_PY2F` can be installed via [PyPI](https://pypi.org/project/dl-py2f) (the `pip` command):

`$ export FC=gfortran; export CXX=g++`

if you use GNU compilers, or using Intel ones

`$ export FC=ifx; export CXX=icpx`

or Flang/Clang++

`$ export FC=flang-22; export CXX=clang++-22`

or NVIDIA HPC compilers

`$ export FC=nvfortran; export CXX=nvc++`

`$ python3 -m venv .venv`

`$ source .venv/bin/activate`

`$ pip install --upgrade pip`

`$ pip cache remove dl_py2f || true`

`$ pip install dl_py2f`

:warning: `pip` compiles `DL_PY2F` with the compilers that `FC` and `CXX` name at install time, and the library and module file that it builds work only with these compilers. `pip` caches the wheel that it builds in a directory that does not depend on the compiler. Use one virtual environment per compiler, remove the cached wheel as above before installing with another compiler, and check that `pip` reports `Successfully installed dl_py2f-` with the version that you expect. `|| true` ignores the exit status 1 of `pip cache remove` when the cache of `pip` is disabled.

The use of system installed `DL_PY2F` is also demonstrated in the [example](https://github.com/stfc/dl_py2f-example) package.

For more information about the usage of `DL_PY2F` please also read the paper: [You Lu and Thomas W. Keal, *Journal of Open Source Software*, **11**(123), 8992 (2026)](https://doi.org/10.21105/joss.08992).

# Miscellaneous

## Support

Please raise an Issue on the [project's page](https://github.com/stfc/dl_py2f) if you have a question or find an issue about the code.

## Contributing

Contributions are welcome in the form of Issue/PR on [github.com](https://github.com/stfc/dl_py2f).

## Acknowledgements

The `DL_PY2F` library was created during the redevelopment of [ChemShell](https://chemshell.org) as a Python-based package, which was funded by EPSRC under the grant [EP/K038419/1](https://gtr.ukri.org/projects?ref=EP/K038419/1). Ongoing support for the development of `DL_PY2F` as part of ChemShell is provided under EPSRC grants [EP/R001847/1](https://gtr.ukri.org/projects?ref=EP%2FR001847%2F1) and [EP/W014378/1](https://gtr.ukri.org/projects?ref=EP%2FW014378%2F1), and the [Computational Science Centre for Research Communities (CoSeC)](https://www.cosec.ac.uk), via the support provided to the [Materials Chemistry Consortium](https://mcc.hec.ac.uk). We acknowledge helpful discussions and suggestions for improvement from Paul Sherwood, Joseph Thacker, and Thomas Durrant.
