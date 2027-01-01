# Petaca

Petaca collects modern Fortran modules for associative maps, state history,
hierarchical timers, dynamic loading, and hashing. The repository
also contains separate tridiagonal solver and WAVL tree projects.

Two independently maintained components are included in the collection:

* [ParameterList](https://github.com/nncarlson/parameter-list) provides
  hierarchical parameter lists and JSON input and output.
* [fYAJL](https://github.com/nncarlson/fyajl) provides the streaming JSON
  parser used by ParameterList.

One CMake target supplies all three libraries and their Fortran module paths:

```cmake
find_package(Petaca CONFIG REQUIRED)
target_link_libraries(my_app PRIVATE Petaca::petaca)
```

With the Fortran Package Manager (fpm), a single dependency on a local
Petaca checkout supplies the same modules:

```toml
[dependencies]
petaca = { path = "../petaca" }
```

Run `fpm test` and `fpm run --example collection` from the Petaca checkout.

See the [installation guide](doc/sphinx/installation.rst),
[collection example](example/collection.F90), and
[module documentation](https://petaca.readthedocs.io/).

## Minimum supported compiler versions

* GNU gfortran 14.3
* Intel ifx 2024.2
* NAG nagfor 7.2
* LLVM flang 19.1

Other Fortran 2018 compilers may work. Classic Intel ifort is no longer supported.
