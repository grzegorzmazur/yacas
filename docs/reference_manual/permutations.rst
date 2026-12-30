============
Permutations
============

This chapter describes functions for permutations of the positive integers,
which are called points here. **Products are applied from left to right**: the
product of ``p`` and ``q`` is the permutation which applies ``p`` first and then
``q``. Many textbooks use the opposite order.

A permutation is written as a product of disjoint cycles with :func:`Cycles`.
Points which aren't in any cycle don't move, so a permutation doesn't have a
fixed number of points, and equal permutations are equal expressions.

The functions stay unevaluated if an argument isn't a permutation yet, for
example because it is a variable.

.. note::

   These functions aren't available in the Java version of yacas.

.. function:: Cycles(list)

   permutation given by its cycles

   :param list: list of disjoint cycles, which are lists of positive integers

   Each point is mapped to the next one in its cycle, and the last point of a
   cycle to the first. The cycles are brought to a normal form: cycles of one
   point are left out, each cycle starts with its smallest point, and the cycles
   are ordered by their first points. ``Cycles({})`` is the identity.

   It is an error if a point occurs twice. To multiply cycles which are not
   disjoint, use :func:`PermutationProduct`.

   :Example:

   ::

      In> Cycles({{3,1,2},{6},{5,4}})
      Out> Cycles({{1,2,3},{4,5}});
      In> Cycles({{1,2,3}}) = Cycles({{2,3,1}})
      Out> True;

   .. seealso:: :func:`PermutationCycles`, :func:`PermutationProduct`

.. function:: IsPermutation(expr)

   test for a permutation

   :param expr: expression to test

   :Example:

   ::

      In> IsPermutation(Cycles({{1,2}}))
      Out> True;
      In> IsPermutation({2,1})
      Out> False;

   .. seealso:: :func:`Cycles`

.. function:: PermutationCycles(list)

   permutation given by the images of the points

   :param list: list of the images of 1, 2, ..., n

   :Example:

   ::

      In> PermutationCycles({2,3,1,5,4})
      Out> Cycles({{1,2,3},{4,5}});

   .. seealso:: :func:`PermutationList`, :func:`Cycles`

.. function:: PermutationList(p)
              PermutationList(p, n)

   list of the images of the points

   :param p: permutation
   :param n: number of points, by default the largest point which ``p`` moves

   :Example:

   ::

      In> PermutationList(Cycles({{1,3}}))
      Out> {3,2,1};
      In> PermutationList(Cycles({{1,3}}), 5)
      Out> {3,2,1,4,5};

   .. seealso:: :func:`PermutationCycles`

.. function:: PermutationProduct(p, q, ...)
              PermutationProduct(list)

   product of permutations, the first one applied first

   :param p, q: permutations
   :param list: list of permutations

   The operator ``*`` can't be used for permutations, because it takes its
   factors to be commutative.

   :Example:

   ::

      In> PermutationProduct(Cycles({{1,2}}), Cycles({{2,3}}))
      Out> Cycles({{1,3,2}});
      In> PermutationProduct(Cycles({{2,3}}), Cycles({{1,2}}))
      Out> Cycles({{1,2,3}});

   .. seealso:: :func:`PermutationPower`, :func:`InversePermutation`

.. function:: InversePermutation(p)

   inverse of a permutation

   :param p: permutation

   :Example:

   ::

      In> InversePermutation(Cycles({{1,2,3},{4,5}}))
      Out> Cycles({{1,3,2},{4,5}});

   .. seealso:: :func:`PermutationPower`, :func:`PermutationProduct`

.. function:: PermutationPower(p, n)

   power of a permutation

   :param p: permutation
   :param n: integer, which can be negative

   :Example:

   ::

      In> PermutationPower(Cycles({{1,2,3,4,5,6}}), 2)
      Out> Cycles({{1,3,5},{2,4,6}});
      In> PermutationPower(Cycles({{1,2,3}}), 10^50)
      Out> Cycles({{1,2,3}});

   .. seealso:: :func:`PermutationOrder`, :func:`InversePermutation`

.. function:: PermutationOrder(p)

   order of a permutation

   :param p: permutation

   The order is the smallest positive integer ``n`` for which the ``n``-th power
   of ``p`` is the identity.

   :Example:

   ::

      In> PermutationOrder(Cycles({{1,2,3},{4,5}}))
      Out> 6;

   .. seealso:: :func:`PermutationPower`, :func:`PermutationCycleType`

.. function:: PermutationSign(p)

   sign of a permutation

   :param p: permutation

   The sign is 1 if ``p`` is a product of an even number of exchanges of two
   points, and -1 if it is a product of an odd number of them.

   :Example:

   ::

      In> PermutationSign(Cycles({{1,2}}))
      Out> -1;
      In> PermutationSign(Cycles({{1,2,3}}))
      Out> 1;

   .. seealso:: :func:`LeviCivita`

.. function:: PermutationCycleType(p)
              PermutationCycleType(p, n)

   lengths of the cycles of a permutation

   :param p: permutation
   :param n: number of points

   The lengths are in descending order. With ``n``, the points up to ``n`` which
   ``p`` doesn't move are included as cycles of length 1.

   :Example:

   ::

      In> PermutationCycleType(Cycles({{1,2},{3,4,5}}))
      Out> {3,2};
      In> PermutationCycleType(Cycles({{1,2},{3,4,5}}), 7)
      Out> {3,2,1,1};

   .. seealso:: :func:`PermutationOrder`

.. function:: PermutationSupport(p)

   list of the points which a permutation moves

   :param p: permutation

   :Example:

   ::

      In> PermutationSupport(Cycles({{2,9},{4,7,5}}))
      Out> {2,4,5,7,9};

   .. seealso:: :func:`PermutationReplace`

.. function:: PermutationReplace(i, p)

   image of a point under a permutation

   :param i: positive integer, or a list of them
   :param p: permutation

   :Example:

   ::

      In> PermutationReplace(3, Cycles({{1,2,3}}))
      Out> 1;
      In> PermutationReplace({1,2,3,4}, Cycles({{1,2,3}}))
      Out> {2,3,1,4};

   .. seealso:: :func:`Permute`, :func:`PermutationSupport`

.. function:: Permute(list, p)

   rearrange a list with a permutation

   :param list: list
   :param p: permutation, which may move only points up to the length of
             ``list``

   The element at the position ``i`` moves to the position which is the image of
   ``i``. Permuting by ``p`` and then by ``q`` is the same as permuting by the
   product of ``p`` and ``q``.

   :Example:

   ::

      In> Permute({a,b,c}, Cycles({{1,3,2}}))
      Out> {b,c,a};

   .. seealso:: :func:`PermutationReplace`, :func:`Permutations`
