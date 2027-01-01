State History
=============

The ``state_history_type`` module keeps a fixed number of recent state
vectors and their times. An ODE solver can use this history to estimate
a solution between time steps without retaining every previous solution.
The ``state_history`` type stores a table of divided differences and updates
it as new values arrive.

Interpolating a state
---------------------

Suppose a particle has position *t* squared and velocity twice *t*. Three
samples determine both components exactly by quadratic interpolation.

.. code-block:: fortran

   program interpolate
     use iso_fortran_env, only: real64
     use state_history_type, only: state_history
     implicit none
     type(state_history) :: h
     real(real64) :: x(2)

     call h%init(3, 0.0_real64, [0.0_real64, 0.0_real64])
     call h%record_state(1.0_real64, [1.0_real64, 2.0_real64])
     call h%record_state(2.0_real64, [4.0_real64, 4.0_real64])
     call h%interp_state(1.5_real64, x)
     print *, x   ! 2.25, 3.0
   end program

With ``order=1``, the same call would use just the last two samples and
return 2.5 for the position. To request only the velocity, pass a
one-element array and specify ``first=2``.

Building a history
------------------

All times, vector components and derivatives are ``real(real64)``.
A state is a rank-one array. A derivative, when supplied, has the same
length as the state and occupies a second slot at the same time.

.. method-doc::

   call h%init(mvec, vlen)
   call h%init(mvec, t, x [, xdot])
   call h%init(src)

   Initialize or replace the history. The first form reserves space for
   ``mvec`` vectors of length ``vlen`` and leaves the history empty. The
   second takes the length from ``x`` and records the first state. Use
   a positive capacity and a nonnegative length. The third form makes
   an independent copy of another history, including its capacity.
   Scalar assignment ``h = src`` also copies the history.

.. method-doc::

   call h%record_state(t, x [, xdot])

   Record a state at a new time. Choose a time distinct from the retained
   times to avoid division by zero. To supply the time derivative at the
   same time, include ``xdot`` in this call. A capacity of one keeps only
   the state. As the table fills, new entries displace the oldest data.
   When only one slot of an older pair can be kept, the state is retained.

.. method-doc::

   call h%flush(t, x [, xdot])

   Discard all previous entries and record a new initial state, keeping
   the vector length and capacity.

Reading and revising states
---------------------------

The following operations require at least one recorded state.

.. method-doc::

   call h%interp_state(t, x [, first] [, order])

   Fill ``x`` with the polynomial estimate at time ``t``. The degree
   ``order`` uses the most recent ``order + 1`` entries. It ranges from
   zero to ``h%depth() - 1`` and defaults to the upper limit. The output
   spans ``size(x)`` consecutive components starting at ``first`` (default
   1). The requested section must fit within the state.

.. method-doc::

   call h%get_last_state_copy(copy)
   call h%get_last_state_view(view)

   Copy the latest vector into an array of length ``h%state_size()``,
   or associate the rank-one pointer ``view`` with its internal storage.
   Treat the view as read-only. Never deallocate it. Obtain a new view
   after changing the history, and use a copy if the data must outlive it.

.. method-doc::

   call h%revise(index, x [, xdot])

   Replace the latest value of component ``index`` with the scalar ``x``
   and clear that component's higher divided differences. This is useful
   when switching equations for one component. Supplying the scalar
   ``xdot`` sets its first divided difference and requires at least two
   entries. Otherwise the first difference is also cleared.

Queries
-------

.. method-doc::

   h%depth()
   h%max_depth()
   h%state_size()

   Return the number of occupied slots, the capacity, and the number of
   components per state, respectively. Derivatives count toward depth.

.. method-doc::

   h%last_time()
   h%time_deltas()

   The first returns the latest recorded time and requires a nonempty
   history. The second requires at least two entries. It returns the
   latest time minus each earlier time, most recent first. For the example
   above the result is ``[1.0, 2.0]``. A derivative at the latest time
   gives a first difference in time of zero.

.. method-doc::

   h%real_kind()
   h%defined()

   The first returns the real kind used by the history. The second
   checks the internal storage and dimensions, including for an initialized
   history that still has zero entries.
