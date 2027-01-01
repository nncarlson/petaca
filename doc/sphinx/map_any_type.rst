.. _map_any-module:

Associative Maps
================

The ``map_any_type`` module associates character keys with scalar values.
Each entry can have a different intrinsic or derived type. For example,
you can keep the number of steps and the name of an output file in a
single ``map_any`` object.

Looking up a value
------------------

A new map is empty. Insert a value with a key, then use ``value`` to
get a pointer to the stored copy. Check for a missing key before using
``select type`` to recover the value's dynamic type.

.. code-block:: fortran

   program settings
     use map_any_type, only: map_any
     implicit none
     type(map_any) :: map
     class(*), pointer :: item

     call map%insert('steps', 20)
     call map%insert('output', 'results.dat')
     item => map%value('steps')
     if (.not.associated(item)) error stop 'Missing steps'
     select type (item)
     type is (integer)
       print *, item
     class default
       error stop 'Expected an integer'
     end select
   end program

Map operations
--------------

.. method-doc::

   call map%insert(key, value)

   Store a copy of ``value``. Inserting an existing key replaces the previous
   value, even if the new value has a different type.

.. method-doc::

   map%mapped(key)
   map%value(key)

   The first returns true if the key exists. The second returns a
   ``class(*)`` pointer to the stored value, or a null pointer if the key
   is absent. Replacing or removing the entry invalidates the pointer.
   Never deallocate the target through this pointer.

.. method-doc::

   call map%remove(key)
   call map%clear()

   Remove one entry or all entries. Removing an absent key has no effect.
   Finalization releases the entries when the map goes out of scope.

.. method-doc::

   map%size()
   map%empty()

   Return the number of entries and whether that number is zero.

Copying a map
-------------

Scalar assignment ``backup = map`` replaces the contents of ``backup`` with
copies of the entries in ``map``. Clearing one map leaves the other intact.

.. caution::

   If a value contains pointer components, insertion and map assignment
   copy the pointer associations. The original and the copies share the
   same targets. Ensure those targets remain valid for as long as any
   copy uses them.

Iterating over the entries
--------------------------

Use ``map_any_iterator`` to visit each key and value once. For example,
the following loop prints all integer entries in a map.

.. code-block:: fortran

   program list_integers
     use map_any_type, only: map_any, map_any_iterator
     implicit none
     type(map_any) :: map
     type(map_any_iterator) :: iter

     call map%insert('steps', 20)
     call map%insert('output', 'results.dat')
     iter = map_any_iterator(map)
     do while (.not.iter%at_end())
       select type (item => iter%value())
       type is (integer)
         print *, iter%key(), item
       end select
       call iter%next()
     end do
   end program

.. method-doc::

   iter = map_any_iterator(map)

   Position the iterator at the first entry, or at the end for an empty
   map. Assigning one iterator to another copies its position in the same
   map. Advancing either iterator leaves the other in place.

.. method-doc::

   iter%at_end()
   call iter%next()

   Test whether the iterator has passed the last entry, or advance it
   by one entry. Advancing an iterator already at the end has no effect.

.. method-doc::

   iter%key()
   iter%value()

   Return the current character key or a ``class(*)`` pointer to its
   value. Both require a current entry. Keep the map alive and avoid
   removing entries during traversal.

The :download:`complete map example <../../example/map_any_example.F90>`
stores a derived type, replaces an entry, iterates over the map, and
makes a copy.
