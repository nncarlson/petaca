Petaca
======

Petaca is a collection of modern Fortran modules for scientific applications.
You can use them independently or combine them in the same program. For
example, a time integrator can keep recent solutions in a state history
and use a timer tree to measure the cost of each stage of a time step.

Getting started
---------------

The :doc:`Installation Guide <installation>` explains how to use Petaca
with CMake or the Fortran Package Manager (fpm). Download a Fortran example
to try it in your own program.

* :download:`Read settings from JSON <../../example/collection.F90>`
* :download:`Store and retrieve values in a map <../../example/map_any_example.F90>`
* :download:`Time nested operations <../../example/timer_tree_example.F90>`

User guides
-----------

* :doc:`Associative Maps <map_any_type>` — store values of different types
  under string keys and iterate over the entries.
* :doc:`Dynamic Loading <fortran_dynamic_loader>` — open a shared library
  and access its procedures and variables at run time.
* :doc:`Secure Hashes <secure_hash>` — compute MD5 and SHA-1 checksums of
  Fortran data.
* :doc:`State History <state_history_type>` — record a sequence of state
  vectors and interpolate between times.
* :doc:`Timer Trees <timer_tree_type>` — measure elapsed time and distinguish
  calls to the same routine from different parts of a program.

Independent components
----------------------

Petaca also supplies two independently maintained libraries. Their modules
are available through the same CMake target or fpm dependency.

* `ParameterList <https://nncarlson.github.io/parameter-list/>`_ organizes
  application settings into hierarchical lists and reads and writes JSON.
* `fYAJL <https://fyajl.readthedocs.io/>`_ parses JSON incrementally and
  calls application procedures as it encounters each value.

The `Petaca source code <https://github.com/nncarlson/petaca>`_ and
`issue tracker <https://github.com/nncarlson/petaca/issues>`_ are on GitHub.

.. toctree::
   :hidden:
   :maxdepth: 1
   :caption: Getting started

   Installation Guide <installation>

.. toctree::
   :hidden:
   :maxdepth: 1
   :caption: User guides

   Associative Maps <map_any_type>
   Dynamic Loading <fortran_dynamic_loader>
   Secure Hashes <secure_hash>
   State History <state_history_type>
   Timer Trees <timer_tree_type>

.. toctree::
   :hidden:
   :maxdepth: 1
   :caption: Independent components

   ParameterList <https://nncarlson.github.io/parameter-list/>
   fYAJL <https://fyajl.readthedocs.io/>
