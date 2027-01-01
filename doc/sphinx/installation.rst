Building and installing Petaca
==============================

Use Git and a Fortran 2018 compiler. Choose CMake (3.21 or later) or
the Fortran Package Manager (tested with fpm 0.13.0). The minimum
supported versions are GNU gfortran 14.3, Intel ifx 2024.2, NAG nagfor 7.2,
and LLVM flang 19.1. Classic Intel ifort is no longer supported. CMake does
not enforce these version minimums.

Use separate build directories and installation prefixes for each compiler,
build system, and incompatible set of ABI flags. Installing over an old
tree can leave obsolete module files behind.

CMake
-----

.. code-block:: sh

   cmake -S . -B build -DCMAKE_INSTALL_PREFIX="$HOME/opt/petaca"
   cmake --build build --parallel
   ctest --test-dir build --output-on-failure
   cmake --install build

A standalone build defaults to static libraries. Pass
``-DBUILD_SHARED_LIBS=ON`` to build three shared libraries. Static libraries
default to position-independent code so they can be used in plugins.
The compiler-specific ``.mod`` files are installed beside the libraries in
``lib/``. CMake package files go under ``lib/cmake/`` and licenses under
``share/licenses/``.

Release versions
----------------

Petaca uses calendar versions of the form ``YY.MM`` with an optional patch
number, such as ``23.11.1``. The top-level ``VERSION`` file supplies the
collection version for CMake, fpm, and this guide. Git tags add a leading
``v``. fpm displays numeric components without leading zeros, so ``27.01``
appears as ``27.1`` in its cache.
ParameterList and fYAJL have independent versions.

Use ``find_package(Petaca 26.12 CONFIG REQUIRED)`` to request that release
or any newer one. For an exact match, use the full version including the
zero-padded month, as in ``find_package(Petaca 27.01 EXACT CONFIG REQUIRED)``.
The calendar version does not imply ABI compatibility. Petaca's library
filenames remain unversioned.

Dependency sources
------------------

At configuration time CMake fetches ParameterList 1.0.2, which fetches
fYAJL 2.1.2. CMake reuses the sources under ``build/_deps/`` until you remove
the build tree. No prerequisite component installations are needed.
For an offline build or local development, supply both source trees explicitly.

.. code-block:: sh

   cmake -S . -B build \
     -DFETCHCONTENT_SOURCE_DIR_PARAMETER_LIST=/path/to/parameter-list \
     -DFETCHCONTENT_SOURCE_DIR_FYAJL=/path/to/fyajl

Using an installation
---------------------

Configure the application with ``-DCMAKE_PREFIX_PATH="$HOME/opt/petaca"``.
The imported target supplies all library and module search requirements.

.. code-block:: cmake

   cmake_minimum_required(VERSION 3.21)
   project(Example LANGUAGES Fortran)
   find_package(Petaca CONFIG REQUIRED)
   add_executable(my_app main.F90)
   target_link_libraries(my_app PRIVATE Petaca::petaca)

For an installed shared application, the executable must be able to locate
its direct library dependencies. When packaging the application in the same
prefix as Petaca, use this relocatable layout on Linux or macOS.

.. code-block:: cmake

   if(APPLE)
     set_property(TARGET my_app PROPERTY INSTALL_RPATH "@loader_path/../lib")
   elseif(UNIX)
     set_property(TARGET my_app PROPERTY INSTALL_RPATH "$ORIGIN/../lib")
   endif()
   install(TARGETS my_app RUNTIME DESTINATION bin)

Install the application with the same prefix. The entire tree can then move
together. ParameterList also searches its own directory for fYAJL.
Static applications need no Petaca library files at runtime.

Embedding Petaca
----------------

Use ``add_subdirectory(path/to/petaca)`` or ``FetchContent_MakeAvailable(petaca)``
in place of ``find_package``. Link the same ``Petaca::petaca`` target.
Petaca inherits the parent's ``BUILD_SHARED_LIBS`` selection. If unset in
an embedded build, CMake defaults to static libraries.

* ``PETACA_BUILD_TESTING`` and ``PETACA_ENABLE_INSTALL`` default to ON for a
  standalone build and OFF when embedded. A parent can enable its own tests
  independently. To run embedded tests, enable testing at the top level too.
* ``PETACA_ENABLE_INSTALL=ON`` includes the components fetched by Petaca.
  If the parent already provides ``ParameterList::parameter_list`` or
  ``fYAJL::fyajl``, the build reuses it. The parent owns installation of any
  targets it supplies and must make their CMake packages available.
* ``PETACA_BUILD_EXAMPLES`` and ``PETACA_BUILD_HTML`` default to OFF.
  HTML documentation requires Sphinx and the packages listed in
  ``doc/sphinx/requirements.txt``.

Fortran Package Manager
-----------------------

Using Petaca in an application
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Add a dependency to your application's ``fpm.toml``. For a local checkout,
give the path relative to the application's manifest.

.. code-block:: toml

   [dependencies]
   petaca = { path = "../petaca" }

For a Git dependency, select a published tag that contains the manifest.
Replace ``<tag>`` with the full tag, including the leading ``v``.

.. code-block:: toml

   [dependencies]
   petaca = { git = "https://github.com/nncarlson/petaca.git", tag = "<tag>" }

Petaca pulls in ParameterList 1.0.2, which pulls in fYAJL 2.1.2. An
application declaring only Petaca can directly use ``parameter_list_type``,
``parameter_list_json``, and ``fyajl_parser_type``. No separate installation
or CMake configuration is needed. To try the downstream example, run
``fpm run`` from ``test/packaging/fpm/``.

Building the collection
~~~~~~~~~~~~~~~~~~~~~~~

Run these commands from the Petaca source directory. Use a separate build
directory from CMake, for example by setting ``FPM_BUILD_DIR=build-fpm``
in your environment if CMake already uses ``build/``.

.. code-block:: sh

   fpm build --no-prune
   fpm test
   fpm test --profile release
   fpm run --example --all

Use ``--compiler nagfor``, ``--compiler ifx``, or ``--compiler flang`` to
select a compiler other than gfortran. The four fpm tests cover maps,
state history, hashing, and timers. The hash tests require ``md5sum`` and
``sha1sum``. The dynamic loader fixture and WAVL performance test use
CMake. Run ``fpm run --example collection`` to exercise JSON input and maps.

The release profile enables optimization and disables ``ASSERT`` checks.
The manifest enables the optional 128-bit real and complex hash interfaces
for gfortran, ifx, and nagfor on the assumption that they support
``real128``. CMake probes this capability at configuration time.
When Petaca is a dependency, fpm 0.13.0 uses the application's compiler
and linker flags. On systems where the dynamic loader requires a separate
library, pass ``--link-flag "-ldl"`` to the application build.

Installing with fpm
~~~~~~~~~~~~~~~~~~~

.. code-block:: sh

   fpm install --no-prune --prefix "$HOME/opt/petaca-fpm"

Keep ``--no-prune`` to include modules unused by the examples. This installs
a single static archive containing all three projects, with the module
files alongside it in ``lib/``. Use the CMake installation for shared
libraries or ``find_package(Petaca)`` support.

Migration
---------

Applications using ``parameter_list_type``, ``parameter_list_json``, and
``fyajl_parser_type`` retain those module names. Switch manual links against
``-lpetaca`` to the CMake target above, or explicitly link the required
libraries in dependency order (``-lpetaca -lparameter_list -lfyajl`` plus
platform libraries such as ``-ldl``). The experimental ``json`` DOM module
has been removed. ParameterList provides JSON input and output for parameter
lists, and fYAJL provides streaming callbacks.
