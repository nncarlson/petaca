Secure Hashes
=============

Use ``secure_hash_factory`` to compute an MD5 or SHA-1 checksum of
Fortran data. You can supply data in pieces, which is useful when a
simulation writes a large array one block at a time.

.. caution::

   Use these legacy algorithms for compatibility with existing checksums.
   Do not rely on them to authenticate data or detect deliberate tampering.

Computing a checksum
--------------------

Each call to ``update`` appends bytes to the same message. The following
program computes the checksum of the three characters ``abc`` twice.

.. code-block:: fortran

   program checksum
     use secure_hash_factory, only: secure_hash, new_secure_hash
     implicit none
     class(secure_hash), allocatable :: h
     character(:), allocatable :: first

     call new_secure_hash(h, 'sha1')
     call h%update('a')
     call h%update('bc')
     first = h%hexdigest()
     call h%update('abc')
     if (first /= h%hexdigest()) error stop 'Checksums differ'
     print *, first
   end program

Getting the digest also resets the object. The second checksum therefore
covers just the last call to ``update``.

Choosing an algorithm
---------------------

.. method-doc::

   call new_secure_hash(hash, hash_type)

   Allocate a polymorphic ``class(secure_hash)`` object for an empty
   message. Specify ``'md5'`` or ``'sha1'`` in lowercase. An unknown
   algorithm causes an assertion failure. The argument ``hash`` may be
   allocatable or a pointer. With a pointer, the caller is responsible
   for deallocating the target.

When the algorithm is fixed, you can instead declare ``type(md5_hash)``
from ``md5_hash_type`` or ``type(sha1_hash)`` from ``sha1_hash_type``.
Both extend the abstract type ``secure_hash`` from ``secure_hash_class``
and are ready to use immediately.

Updating and reading a digest
-----------------------------

.. method-doc::

   call h%update(data)

   Append a scalar or a rank-one, rank-two or rank-three array in
   Fortran array element order. Empty input adds no bytes.
   A noncontiguous section may require a temporary copy.

.. method-doc::

   text = h%hexdigest()

   Return a lowercase hexadecimal string of length 32 for MD5 or 40
   for SHA-1. The next update starts a new message.

.. method-doc::

   bytes = h%digest()

   With a concrete ``md5_hash`` or ``sha1_hash`` object, return the digest
   as an ``integer(int8)`` array of length 16 or 20, respectively.
   This also resets the object.

.. method-doc::

   call h%reset()

   Discard a partially accumulated message without computing a digest.

Data representation
-------------------

The generic ``update`` accepts default-kind characters, integers and
logicals of 8, 16, 32 and 64 bits, and real and complex values with
``real32`` or ``real64`` components. A build with ``HAVE_REAL128`` also
accepts ``real(real128)`` and ``complex(real128)``. The kind names here
come from ``iso_fortran_env``.

The implementation assumes a little-endian system. It uses the stored
bytes of each value, including trailing blanks in fixed-length strings.
It adds no array dimensions, type tags, separators or line endings.
For example, a checksum of the integer 123 generally differs from that
of the string ``'123'``. If the checksum must be reproducible across
compilers, supply explicitly formatted bytes, particularly for logical
values and extended precision numbers.
