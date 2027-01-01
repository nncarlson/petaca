Timer Trees
===========

The ``timer_tree_type`` module measures elapsed wall time for nested
operations. Each timer has a name and a parent. If two solvers call
the same routine, you can see how much time the routine takes in each
solver by giving it the same timer name in both calls.

Timing nested operations
------------------------

Start and stop timers in pairs. Stop the most recently started timer
first, even if the calls are in different procedures. Each parent
includes the time spent in its children. Adding the parent's time to
its children's times would count the same work twice.

.. code-block:: fortran

   program nested_timers
     use iso_fortran_env, only: output_unit
     use timer_tree_type
     implicit none

     call start_timer ('A')
       call start_timer ('B')
       call stop_timer  ('B')
       call start_timer ('C')
         call start_timer ('B')
         call stop_timer  ('B')
       call stop_timer ('C')
     call stop_timer  ('A')
     call start_timer ('B')
       call start_timer ('X')
       call stop_timer  ('X')
       call start_timer ('Y')
       call stop_timer  ('Y')
       call start_timer ('Z')
       call stop_timer  ('Z')
     call stop_timer  ('B')
     call start_timer ('A')
     call stop_timer  ('A')

     call write_timer_tree(output_unit, indent=2)
   end program

The two calls that start A at the top level accumulate time in a single
timer. B appears in three places, under A, under C, and at the top level.
Each B has its own total.

.. graphviz::
   :alt: The root has children A and B. A contains B and C, C contains B, and the top-level B contains X, Y and Z.

   digraph timers {
     graph [bgcolor="white", pad="0.2"]
     node [fontname="sans-serif"]
     root -> A -> B1;
     A -> C -> B2;
     root -> B -> X;
     B -> Y;
     B -> Z;
     B1 [label=B]
     B2 [label=B]
   }

The :download:`timer tree example <../../example/timer_tree_example.F90>`
adds work between the calls. A typical report gives elapsed seconds at each level::

   A: 4.90000E-02
     B: 1.00000E-02
     C: 1.90000E-02
       B: 9.00000E-03
   B: 2.80000E-02
     X: 9.00000E-03
     Y: 1.00000E-02
     Z: 9.00000E-03

The timing resolution depends on the Fortran intrinsic ``system_clock``.
Very short intervals may appear as zero.

The global tree
---------------

These module procedures share one tree across the application.

.. method-doc::

   call start_timer(name [, handle])

   Start the named child of the current timer, creating it if necessary.
   The child becomes current. The optional integer ``handle`` identifies
   this timer for subsequent reads and reports.

.. method-doc::

   call stop_timer(name [, stat] [, errmsg])

   Stop the current timer and return to its parent. A timer must be
   running. Supplying the wrong name causes a nesting error. With an integer ``stat`` present, zero means success.
   On error the procedure returns a nonzero status and an optional
   diagnostic in the deferred-length allocatable character variable
   ``errmsg``. Without ``stat``, an error terminates the program.

.. method-doc::

   call read_timer(handle, time)
   call write_timer_tree(unit, indent [, handle])

   Read one timer into a default real variable or write the tree to
   a Fortran output unit. Use a nonnegative number of spaces for
   ``indent``. A handle limits the report to that timer and its descendants.
   Both operations include elapsed time on running timers and leave them
   running. Start at least one timer before writing the tree.

.. method-doc::

   call reset_timer_tree()

   Discard the global tree and all accumulated times. Obtain fresh
   handles when you start timing again.

Saving and restoring a tree
---------------------------

.. method-doc::

   call serialize_timer_tree(tree, name, time)
   call deserialize_timer_tree(tree, name, time)

   Serialization allocates three rank-one arrays. The default integer
   array ``tree`` gives the nesting, the deferred-length character array
   ``name`` holds the names, and the default real array ``time`` holds the
   elapsed seconds. Running timers continue to run. Deserialization
   replaces the tree and restores the saved totals with all timers
   stopped. Handles from the previous tree are no longer valid.

Each number in ``tree`` occurs twice, marking the start and end of a
node's subtree. The first occurrences run from 1 to ``size(name)`` in
order. For example, ``[1, 2, 2, 3, 3, 1]`` describes a parent with two
children. The artificial root is omitted. This fragment prints each
timer on its first occurrence, indented by depth.

.. code-block:: fortran

   program report
     use timer_tree_type
     implicit none
     integer, allocatable :: tree(:)
     character(:), allocatable :: name(:)
     real, allocatable :: time(:)
     integer :: j, n, last, depth

     call start_timer('solve')
     call start_timer('update')
     call stop_timer('update')
     call stop_timer('solve')
     call serialize_timer_tree(tree, name, time)
     last = 0
     depth = 0
     do j = 1, size(tree)
       n = tree(j)
       if (n > last) then
         print *, repeat('  ', depth), trim(name(n)), time(n)
         last = n
         depth = depth + 1
       else
         depth = depth - 1
       end if
     end do
   end program

Independent trees
-----------------

Declare ``type(timer_tree) :: timers`` to collect timings independently of
the global tree. The following methods take the same arguments as their
global counterparts.

.. method-doc::

   call timers%start(name [, handle])
   call timers%stop(name [, stat] [, errmsg])
   call timers%read(handle, time)
   call timers%write(unit, indent [, handle])
   call timers%serialize(tree, name, time)
   call timers%deserialize(tree, name, time)

   Handles belong to a single tree. Finalization releases its nodes.
   Avoid intrinsic assignment because it copies internal pointers.
   To make an independent snapshot, serialize the source and deserialize
   the arrays into a second tree.
