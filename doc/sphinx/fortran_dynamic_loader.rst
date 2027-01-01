Dynamic Loading
===============

The ``fortran_dynamic_loader`` module provides access to the system's
dynamic loader through a ``shlib`` object. Open a shared library, look up
a procedure or data symbol by name, and close the library when you are
finished using its symbols.

Calling a library function
--------------------------

This example loads the single-precision cube root function from the
C math library on Linux. Adjust the library name for your system.
Some systems provide ``libm.so`` as a linker script, so the example
uses the runtime name ``libm.so.6``.

.. code-block:: fortran

   program cube_root
     use iso_c_binding, only: c_float, c_funptr, c_f_procpointer
     use fortran_dynamic_loader, only: shlib, RTLD_NOW
     implicit none
     abstract interface
       function unary(x) bind(c) result(y)
         import c_float
         real(c_float), value :: x
         real(c_float) :: y
       end function
     end interface
     type(shlib) :: lib
     type(c_funptr) :: address
     procedure(unary), pointer :: cube

     call lib%open('libm.so.6', RTLD_NOW)
     call lib%func('cbrtf', address)
     call c_f_procpointer(address, cube)
     print *, cube(8.0_c_float)   ! 2.0
     nullify(cube)
     call lib%close()
   end program

The loader returns an address. The caller supplies the matching
interoperable interface, including the argument passing convention.
When linking manually, include the system dynamic loader library where
required (for example, ``-ldl`` on Linux).

Opening and closing a library
-----------------------------

.. method-doc::

   call lib%open(filename, mode [, stat] [, errmsg])

   Open the shared library named by ``filename``. A name containing a slash
   specifies a relative or absolute path. Otherwise the system uses its
   library search path. See the system documentation for ``dlopen``.

   Choose ``RTLD_NOW`` to resolve symbols before the call returns, or
   ``RTLD_LAZY`` to allow deferred resolution of function references.
   On Linux a nonempty ``LD_BIND_NOW`` overrides lazy binding.

   The default ``RTLD_LOCAL`` keeps the library's symbols local to the
   loading group. Use ``ior(RTLD_NOW, RTLD_GLOBAL)`` to make them
   available to subsequently loaded libraries.

.. method-doc::

   call lib%close([stat] [, errmsg])

   Release the reference acquired by ``open``. The system may unload
   the library when the last reference is released. Pair each successful
   open with one close. Stop using all pointers obtained from the library
   before closing it.

Looking up symbols
------------------

.. method-doc::

   call lib%func(symbol, funptr [, stat] [, errmsg])

   Look up a procedure by its exported name. Convert the returned
   ``type(c_funptr)`` address with ``c_f_procpointer``, as above.

.. method-doc::

   call lib%sym(symbol, symptr [, stat] [, errmsg])

   Look up a data object by its exported name. Convert the returned
   ``type(c_ptr)`` address with ``c_f_pointer`` from ``iso_c_binding``.
   Supply the shape when associating an array pointer.

Handling errors
---------------

Each method accepts an optional integer ``stat`` and a deferred-length
allocatable character variable ``errmsg``. With ``stat`` present, zero
indicates success. On failure the method returns a nonzero status and,
if requested, allocates ``errmsg`` with a diagnostic. Check the status
before using the result. Without ``stat``, a failure prints the diagnostic
on the error unit and terminates the program.
