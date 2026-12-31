# Petaca

Petaca collects modern Fortran modules for associative maps, state history,
hierarchical timers, dynamic loading, hashing, and assertions. The repository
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

See the [installation guide](doc/sphinx/installation.rst),
[collection example](examples/collection.F90), and
[module documentation](https://petaca.readthedocs.io/).

The compilers currently supported/tested are:
* NAG nagfor 7.0, 7.1, and 7.2 (recent builds of those versions)
* GNU gfortran 12, 13, 14, and 15
* Intel ifx OneAPI 2024, 2025; also classic ifort from OneAPI
* LLVM flang versions 19.1 and 20.1

Other compilers supporting the Fortran 2018 standard should work as well.
