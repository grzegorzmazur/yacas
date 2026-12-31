============
Permutations
============

This chapter describes functions for permutations of the positive integers,
which are called points here, and for groups of permutations. **Products are applied from left to right**: the
product of ``p`` and ``q`` is the permutation which applies ``p`` first and then
``q``. Many textbooks use the opposite order.

A permutation is written as a product of disjoint cycles with :func:`Cycles`.
Points which aren't in any cycle don't move, so a permutation doesn't have a
fixed number of points, and equal permutations are equal expressions.

The functions stay unevaluated if an argument isn't a permutation or a group
yet, for example because it is a variable.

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

Groups of permutations
----------------------

A group is given by permutations which generate it, with
:func:`PermutationGroup`. It consists of all products of them. The generators
are kept as they are given, so ``=`` compares the generators and not the
groups: use :func:`IsSameGroup` instead.

The first question about a group can take a while if it has hundreds of points.
Further questions about the groups used last are answered at once. The groups
of all, or all even, permutations of some points are recognized and are fast
even with a thousand points. If generators move different points, each part of
the group is treated separately, so a direct product is about as fast as its
parts.

Where a function is about the points of a group, these are the points which the
group moves, unless others are given.

.. function:: PermutationGroup(list)

   group generated by permutations

   :param list: list of permutations, which can also be given as lists of the
                images of 1, 2, ..., n

   ``PermutationGroup({})`` is the group with the identity as its only element.

   :Example:

   ::

      In> PermutationGroup({Cycles({{1,2}}), Cycles({{1,2,3}})})
      Out> PermutationGroup({Cycles({{1,2}}),Cycles({{1,2,3}})});
      In> PermutationGroup({{2,1,3}, {2,3,1}})
      Out> PermutationGroup({Cycles({{1,2}}),Cycles({{1,2,3}})});

   .. seealso:: :func:`GroupOrder`, :func:`GroupGenerators`

.. function:: IsPermutationGroup(expr)

   test for a group of permutations

   :param expr: expression to test

   :Example:

   ::

      In> IsPermutationGroup(PermutationGroup({Cycles({{1,2}})}))
      Out> True;
      In> IsPermutationGroup(Cycles({{1,2}}))
      Out> False;

   .. seealso:: :func:`PermutationGroup`

.. function:: GroupGenerators(G)

   list of the permutations with which a group was given

   :param G: group of permutations

   :Example:

   ::

      In> GroupGenerators(PermutationGroup({{2,1,3}, {2,3,1}}))
      Out> {Cycles({{1,2}}),Cycles({{1,2,3}})};

   .. seealso:: :func:`PermutationGroup`

.. function:: GroupOrder(G)

   number of elements of a group

   :param G: group of permutations

   :Example:

   ::

      In> GroupOrder(PermutationGroup({Cycles({{1,2}}), Cycles({{1,2,3,4,5}})}))
      Out> 120;

   The moves of Rubik's cube, with numbers for its 48 movable stickers::

      In> cube := PermutationGroup({\
        Cycles({{1,3,8,6},{2,5,7,4},{9,33,25,17},{10,34,26,18},{11,35,27,19}}),\
        Cycles({{9,11,16,14},{10,13,15,12},{1,17,41,40},{4,20,44,37},{6,22,46,35}}),\
        Cycles({{17,19,24,22},{18,21,23,20},{6,25,43,16},{7,28,42,13},{8,30,41,11}}),\
        Cycles({{25,27,32,30},{26,29,31,28},{3,38,43,19},{5,36,45,21},{8,33,48,24}}),\
        Cycles({{33,35,40,38},{34,37,39,36},{3,9,46,32},{2,12,47,29},{1,14,48,27}}),\
        Cycles({{41,43,48,46},{42,45,47,44},{14,22,30,38},{15,23,31,39},{16,24,32,40}})});
      In> GroupOrder(cube)
      Out> 43252003274489856000;

   .. seealso:: :func:`IsGroupElement`, :func:`PermutationOrder`

.. function:: IsGroupElement(p, G)

   test whether a permutation is in a group

   :param p: permutation
   :param G: group of permutations

   :Example:

   ::

      In> A4 := PermutationGroup({Cycles({{1,2,3}}), Cycles({{2,3,4}})});
      In> IsGroupElement(Cycles({{1,2},{3,4}}), A4)
      Out> True;
      In> IsGroupElement(Cycles({{1,2}}), A4)
      Out> False;

   .. seealso:: :func:`IsSubgroup`

.. function:: IsSubgroup(H, G)

   test whether a group is contained in another one

   :param H, G: groups of permutations

   The result is ``True`` if all elements of ``H`` are in ``G``, also if the two
   groups are the same.

   :Example:

   ::

      In> C3 := PermutationGroup({Cycles({{1,2,3}})});
      In> S3 := PermutationGroup({Cycles({{1,2}}), Cycles({{2,3}})});
      In> IsSubgroup(C3, S3)
      Out> True;
      In> IsSubgroup(S3, C3)
      Out> False;

   .. seealso:: :func:`IsSameGroup`, :func:`IsGroupElement`

.. function:: IsSameGroup(G, H)

   test whether two groups have the same elements

   :param G, H: groups of permutations

   :Example:

   ::

      In> G := PermutationGroup({Cycles({{1,2}}), Cycles({{2,3}})});
      In> H := PermutationGroup({Cycles({{1,2}}), Cycles({{1,2,3}})});
      In> IsSameGroup(G, H)
      Out> True;
      In> G = H
      Out> False;

   .. seealso:: :func:`IsSubgroup`

.. function:: SymmetricGroup(n)

   group of all permutations of 1, 2, ..., n

   :param n: non-negative integer

   :Example:

   ::

      In> SymmetricGroup(4)
      Out> PermutationGroup({Cycles({{1,2}}),Cycles({{1,2,3,4}})});
      In> GroupOrder(SymmetricGroup(20)) = 20!
      Out> True;

   .. seealso:: :func:`AlternatingGroup`, :func:`Permutations`

.. function:: AlternatingGroup(n)

   group of all even permutations of 1, 2, ..., n

   :param n: non-negative integer

   :Example:

   ::

      In> GroupOrder(AlternatingGroup(5))
      Out> 60;

   .. seealso:: :func:`SymmetricGroup`, :func:`PermutationSign`

.. function:: CyclicGroup(n)

   group generated by the cycle of 1, 2, ..., n

   :param n: positive integer

   :Example:

   ::

      In> CyclicGroup(5)
      Out> PermutationGroup({Cycles({{1,2,3,4,5}})});

   .. seealso:: :func:`DihedralGroup`

.. function:: DihedralGroup(n)

   group of the symmetries of a regular polygon

   :param n: positive integer, the number of corners

   The group has ``2*n`` elements. The corners are numbered 1, 2, ..., n around
   the polygon. ``DihedralGroup(1)`` moves 2 points and ``DihedralGroup(2)``
   moves 4.

   :Example:

   ::

      In> DihedralGroup(4)
      Out> PermutationGroup({Cycles({{1,2,3,4}}),Cycles({{1,4},{2,3}})});
      In> GroupOrder(DihedralGroup(4))
      Out> 8;

   .. seealso:: :func:`CyclicGroup`

.. function:: GroupOrbits(G)
              GroupOrbits(G, points)

   orbits of a group

   :param G: group of permutations
   :param points: list of positive integers

   An orbit consists of all points to which the elements of the group move a
   point. Without ``points``, the result is the list of the orbits with more than
   one point. With ``points``, it is the list of the orbits of these points.

   :Example:

   ::

      In> G := PermutationGroup({Cycles({{1,5}}), Cycles({{2,3,4}})});
      In> GroupOrbits(G)
      Out> {{1,5},{2,3,4}};
      In> GroupOrbits(G, {3,4,6})
      Out> {{2,3,4},{6}};

   .. seealso:: :func:`IsTransitive`, :func:`GroupStabilizer`

.. function:: GroupStabilizer(G, i)
              GroupStabilizer(G, points)

   subgroup which doesn't move some points

   :param G: group of permutations
   :param i: positive integer
   :param points: list of positive integers

   With a list, the result is the subgroup whose elements move none of the
   points. Its generators depend only on the subgroup, and not on the generators
   of ``G``.

   :Example:

   ::

      In> GroupStabilizer(SymmetricGroup(5), 1)
      Out> PermutationGroup({Cycles({{4,5}}),Cycles({{3,4}}),Cycles({{2,3}})});
      In> GroupStabilizer(DihedralGroup(6), {1,2})
      Out> PermutationGroup({});

   .. seealso:: :func:`GroupOrbits`

.. function:: IsTransitive(G)
              IsTransitive(G, points)

   test whether a group can move each point to each other point

   :param G: group of permutations
   :param points: list of positive integers

   With ``points``, the result is ``True`` if these points are one orbit.

   :Example:

   ::

      In> IsTransitive(CyclicGroup(4))
      Out> True;
      In> IsTransitive(CyclicGroup(4), {1,2,3,4,5})
      Out> False;

   .. seealso:: :func:`GroupOrbits`, :func:`IsPrimitive`

.. function:: IsPrimitive(G)
              IsPrimitive(G, points)

   test for a primitive group

   :param G: group of permutations
   :param points: list of positive integers

   A group is primitive if it is transitive and there is no way to divide the
   points into blocks which are kept by all its elements, except for one block
   with all points and blocks of one point.

   :Example:

   The opposite corners of a square stay opposite::

      In> IsPrimitive(DihedralGroup(4))
      Out> False;
      In> IsPrimitive(DihedralGroup(5))
      Out> True;

   .. seealso:: :func:`IsTransitive`

.. function:: GroupElements(G)

   list of all elements of a group

   :param G: group of permutations

   The elements are in the lexicographic order of their lists of images. It is
   an error if there are more than 100000.

   :Example:

   ::

      In> GroupElements(CyclicGroup(4))
      Out> {Cycles({}),Cycles({{1,2,3,4}}),Cycles({{1,3},{2,4}}),Cycles({{1,4,3,2}})};

   .. seealso:: :func:`GroupOrder`, :func:`RandomPermutation`

.. function:: RandomPermutation(n)
              RandomPermutation(G)

   random permutation

   :param n: non-negative integer
   :param G: group of permutations

   The result is one of the permutations of 1, 2, ..., n, or one of the elements
   of ``G``, each with the same probability. It depends on :func:`RandomSeed`.

   :Example:

   ::

      In> IsGroupElement(RandomPermutation(DihedralGroup(6)), DihedralGroup(6))
      Out> True;

   .. seealso:: :func:`GroupElements`, :func:`Random`

.. function:: CycleIndexPolynomial(p, xs)
              CycleIndexPolynomial(p, xs, n)
              CycleIndexPolynomial(G, xs)
              CycleIndexPolynomial(G, xs, n)

   cycle index of a group

   :param p: permutation
   :param G: group of permutations
   :param xs: list of variables or other expressions
   :param n: non-negative integer, the number of points

   The cycle index of a permutation of the points 1, 2, ..., n is the product of
   ``xs[l]`` for each of its cycles, where ``l`` is the length of the cycle.
   Points which don't move are cycles of length 1. The cycle index of a group is
   the mean of those of its elements. Without ``n``, it is the largest point
   which is moved.

   It counts things which are the same if an element of the group turns one into
   the other (Pólya's theorem). If each point gets one of ``k`` colours, there
   are as many different ways to do this as the cycle index gives with ``k`` for
   all variables. To count them by how often a colour is used, take ``1+b``,
   ``1+b^2``, ... for the variables: the coefficient of ``b^m`` is the number of
   ways to paint ``m`` points black and the others white.

   It is an error if a cycle is longer than ``xs``, or if the result would have
   more than 8000 terms. Groups with more than 10000000 elements are possible if
   they are cyclic or dihedral, if they consist of all, or all even, permutations
   of some points, or if they are products of such groups which move different
   points, and each generator belongs to one of them.

   :Example:

   The rotations of a cube, as permutations of its faces. There are 57 ways to
   paint the faces with 3 colours, and 2 of the ways with black and white have 3
   black faces::

      In> G := PermutationGroup({Cycles({{1,2,3,4}}), Cycles({{1,5,3,6}})});
      In> CycleIndexPolynomial(G, {x1,x2,x3,x4})
      Out> (x1^6+3*x1^2*x2^2+6*x1^2*x4+6*x2^3+8*x3^2)/24;
      In> CycleIndexPolynomial(G, {3,3,3,3})
      Out> 57;
      In> Expand(CycleIndexPolynomial(G, {1+b,1+b^2,1+b^3,1+b^4}))
      Out> b^6+b^5+2*b^4+2*b^3+2*b^2+b+1;

   Necklaces with 6 beads of 2 colours, if they can be turned, and if they can be
   turned over as well::

      In> CycleIndexPolynomial(CyclicGroup(6), FillList(2, 6))
      Out> 14;
      In> CycleIndexPolynomial(DihedralGroup(6), FillList(2, 6))
      Out> 13;

   The points which don't move matter, too::

      In> CycleIndexPolynomial(Cycles({{1,2,3}}), {x1,x2,x3})
      Out> x3;
      In> CycleIndexPolynomial(Cycles({{1,2,3}}), {x1,x2,x3}, 5)
      Out> x1^2*x3;

   .. seealso:: :func:`PermutationCycleType`, :func:`GroupElements`

.. function:: NormalClosure(H, G)

   smallest normal subgroup which contains a group

   :param H, G: groups of permutations

   This is the smallest group which contains ``H`` and with each element ``h``
   also :math:`g^{-1} h g` for all ``g`` in ``G``. If ``H`` is a subgroup of
   ``G``, it is a normal subgroup of ``G``. So ``H`` itself is one if it is the
   same group as ``NormalClosure(H, G)``. ``H`` doesn't have to be a subgroup of
   ``G``.

   The generators of the result depend only on the subgroup and not on the
   generators of ``H`` and ``G``. The same is true for :func:`DerivedSubgroup`
   and :func:`GroupCenter`.

   :Example:

   ::

      In> H := PermutationGroup({Cycles({{1,2},{3,4}})});
      In> NormalClosure(H, SymmetricGroup(4))
      Out> PermutationGroup({Cycles({{1,2},{3,4}}),Cycles({{1,3},{2,4}})});
      In> IsSameGroup(NormalClosure(AlternatingGroup(5), SymmetricGroup(5)), AlternatingGroup(5))
      Out> True;

   .. seealso:: :func:`IsSubgroup`, :func:`DerivedSubgroup`

.. function:: DerivedSubgroup(G)

   group generated by all commutators

   :param G: group of permutations

   The commutators are the products :math:`a^{-1} b^{-1} a b` of elements of the
   group. The group which they generate is the smallest normal subgroup with an
   abelian quotient. It has only one element if ``G`` is abelian.

   :Example:

   ::

      In> DerivedSubgroup(SymmetricGroup(4))
      Out> PermutationGroup({Cycles({{2,3,4}}),Cycles({{1,2},{3,4}})});
      In> GroupOrder(DerivedSubgroup(SymmetricGroup(4)))
      Out> 12;
      In> DerivedSubgroup(CyclicGroup(4))
      Out> PermutationGroup({});

   .. seealso:: :func:`IsSolvable`, :func:`IsAbelian`, :func:`NormalClosure`

.. function:: GroupCenter(G)

   elements which commute with all others

   :param G: group of permutations

   :Example:

   Turning a square by 180 degrees commutes with all its symmetries. For a
   pentagon there is nothing like that::

      In> GroupCenter(DihedralGroup(4))
      Out> PermutationGroup({Cycles({{1,3},{2,4}})});
      In> GroupCenter(DihedralGroup(5))
      Out> PermutationGroup({});

   .. seealso:: :func:`IsAbelian`, :func:`DerivedSubgroup`

.. function:: IsAbelian(G)

   test whether all elements of a group commute

   :param G: group of permutations

   :Example:

   ::

      In> IsAbelian(CyclicGroup(6))
      Out> True;
      In> IsAbelian(SymmetricGroup(3))
      Out> False;

   .. seealso:: :func:`GroupCenter`, :func:`IsSolvable`

.. function:: IsSolvable(G)

   test for a solvable group

   :param G: group of permutations

   A group is solvable if one gets to the group with one element by taking the
   derived subgroup again and again. The name comes from Galois theory: the roots
   of a polynomial can be written with radicals if its Galois group is solvable.
   The groups of all permutations of 5 or more points aren't.

   :Example:

   ::

      In> IsSolvable(SymmetricGroup(4))
      Out> True;
      In> IsSolvable(SymmetricGroup(5))
      Out> False;

   .. seealso:: :func:`DerivedSubgroup`, :func:`IsAbelian`
