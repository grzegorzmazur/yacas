===================
Facts about symbols
===================

A symbol which isn't a variable stands for a real number, and nothing else is known
about it. So ``a>0`` stays as it is. The functions in this chapter say more about a
symbol. Then comparisons, and what depends on them, can be decided::

   In> a>0
   Out> 0<a
   In> Assuming(a>0, a>0)
   Out> True
   In> Assuming({a>0,b>2*a}, If(b>a,1,2))
   Out> 1

Comparisons, :func:`Element`, :func:`Abs`, :func:`Sign`, :func:`Sqrt`, :func:`Ln`,
:func:`Max`, :func:`Min`, powers, and products and quotients with ``Infinity`` use the
facts (see :ref:`facts-functions`).

.. function:: Assuming(facts, expr)

   evaluate an expression with facts about symbols

   :param facts: a fact, or a list of facts
   :param expr: expression to be evaluated

   The facts are added to what is known already, and hold only while ``expr`` is
   evaluated.

   These are facts:

   * comparisons with ``<``, ``>``, ``<=`` and ``>=``, such as ``x>0``, ``a<=b+1``
     and ``b^2<4*a*c``,
   * ``Element(n,ZZ)``, if ``n`` is in a set of numbers (see :func:`Element`),
   * several of them, connected with ``And``.

   Anything else is an error, and so is a fact which contradicts the others.
   Equations and ``!=`` aren't facts: ``x!=0`` is ``True`` for a symbol ``x``, because
   it compares the expressions.

   The sides of a comparison are evaluated. The value of a variable can also be a fact
   or a list of facts.

   **Variables of functions.** A fact is about the symbol outside of functions which
   have a variable of their own. In ``Assuming(x>0,Integrate(x,-1,1)f(x))`` the ``x``
   in the integral isn't the ``x`` with ``x>0``. The same applies to
   :func:`Limit`, :func:`Solve`, :func:`Sum`, :func:`Product`, :func:`Taylor` and
   others. A function of the user can declare its variable with :func:`BindArg`.
   :func:`Plot2D`, :func:`Plot3DS`, :func:`WriteCFunction` and
   :func:`WriteCppFunction` don't use any facts, because the symbols in their
   expressions are variables.

   This doesn't apply to a function which is written as a list, such as ``{{n},n<0}``.
   The list is evaluated with the facts about ``n`` before it is applied to anything.
   With :func:`Lambda` it isn't::

      In> Assuming(n>0, MapSingle({{n},n<0},{-1,2}))
      Out> {False,False}
      In> Assuming(n>0, MapSingle(Lambda({n},n<0),{-1,2}))
      Out> {True,False}

   :Example:

   ::

      In> Assuming({x>0,x<1}, {x^2<x,Ln(x)<0,1/x>1,x>1/2})
      Out> {True,True,True,1/2<x}
      In> Assuming({a<b,b<c}, {a<c,c<=a})
      Out> {True,False}
      In> Assuming({Element(n,ZZ),n>0}, n>=1)
      Out> True

   .. seealso:: :func:`Assume`, :func:`Refine`, :func:`Element`

.. function:: Assume(fact, ...)

   state facts about symbols

   :param fact: a fact, or a list of facts

   The facts hold until they are forgotten with :func:`Forget`, or until the end of the
   session. Inside of :func:`Assuming` they hold until its end. They are added to what
   is known already, and don't replace earlier facts about the same symbol.

   It's easy to forget a fact stated a long time ago, so :func:`Assuming` is safer.

   See :func:`Assuming` for what is a fact.

   :Example:

   ::

      In> Assume(a>0,b>a)
      Out> True
      In> b>0
      Out> True
      In> Assumptions()
      Out> {a>0,b>a}

   .. seealso:: :func:`Assuming`, :func:`Forget`, :func:`Assumptions`

.. function:: Forget([symbol, ...])

   forget facts about symbols

   :param symbol: a symbol, or a fact

   ``Forget()`` forgets everything. ``Forget(a)`` forgets all facts in which the symbol
   ``a`` occurs. ``Forget(a>0)`` forgets this fact, and keeps the others about ``a``. It
   is an error if this fact wasn't stated.

   :Example:

   ::

      In> Assume(a>0,a<5,b>a)
      Out> True
      In> Forget(a>0)
      Out> True
      In> Assumptions()
      Out> {a<5,b>a}
      In> Forget(a)
      Out> True
      In> Assumptions()
      Out> {}

   .. seealso:: :func:`Assume`, :func:`Assumptions`

.. function:: Assumptions([symbol])

   list the facts about symbols

   :param symbol: a symbol

   The result is a list of the facts as they were stated. With an argument these are
   only the ones in which ``symbol`` occurs.

   .. seealso:: :func:`Assume`, :func:`Forget`

.. function:: Refine(expr, facts)

   evaluate a value again, with facts about symbols

   :param expr: expression to be evaluated
   :param facts: a fact, or a list of facts

   This is for a result from before, which was calculated without the facts.

   :Example:

   ::

      In> r:={x>0,x>1}
      Out> {0<x,1<x}
      In> Assuming(x>1,r)
      Out> {0<x,1<x}
      In> Refine(r,x>1)
      Out> {True,True}

   .. seealso:: :func:`Assuming`

.. function:: Element(x, set)

   whether something is in a set of numbers

   :param x: an expression
   :param set: one of the sets ``NN``, ``ZZ``, ``QQ``, ``RR``, ``CC``

   The sets are:

   ======  ======================================================
   ``NN``  the natural numbers 0, 1, 2, ...
   ``ZZ``  the integers
   ``QQ``  the rational numbers
   ``RR``  the real numbers
   ``CC``  the complex numbers
   ======  ======================================================

   The result is ``True`` or ``False``, or the expression stays as it is if this isn't
   known. Used in :func:`Assume` or :func:`Assuming`, it is the fact that the symbol
   ``x`` is in this set. For now this isn't possible for ``CC``, all symbols are real.

   The five names mean the sets only here. They can still be used as names of variables,
   even if they have another value: ``set`` isn't evaluated if it is one of them.

   :func:`IsInteger` and similar functions are about numbers only, so ``IsInteger(n)`` is
   ``False`` for a symbol, whatever is known about it.

   :Example:

   ::

      In> {Element(-3,ZZ),Element(-3,NN),Element(Pi,ZZ),Element(n,ZZ)}
      Out> {True,False,False,Element(n,ZZ)}
      In> Assuming(Element(n,NN), {Element(2*n+1,NN),Element(n/2,QQ),Element(n/2,ZZ)})
      Out> {True,True,Element(n/2,ZZ)}

   .. seealso:: :func:`Assuming`, :func:`IsInteger`, :func:`IsRational`

.. _facts-functions:

Functions which use the facts
-----------------------------

If the sign of ``x`` is known, ``Abs(x)`` and ``Sign(x)`` have a value, and in a product
the factors with a known sign are taken out. Roots and logarithms of powers become
simpler if the base is known to be positive, or if the exponent is even and the base is
known to be real::

   In> Assuming(x>0, {Abs(x),Abs(x*y),Sqrt(x^2),Sqrt(x^2*y),Ln(x^a),Sign(-x)})
   Out> {x,x*Abs(y),x,x*Sqrt(y),a*Ln(x),-1}
   In> Assuming(Element(x,RR), {Sqrt(x^2),Ln(x^2),(x^4)^(1/4)})
   Out> {Abs(x),2*Ln(Abs(x)),Abs(x)}
   In> Assuming(a<b, {Max(a,b),Abs(a-b),Sqrt((a-b)^2)})
   Out> {b,b-a,b-a}

Without a fact about ``x``, ``Sqrt(x^2)`` stays as it is, because it is used with complex
values of ``x``, too.

The square root and the logarithm of something negative are complex, as they are for
numbers::

   In> Assuming(x<0, {Sqrt(x),Ln(x)})
   Out> {Complex(0,Sqrt(-x)),Complex(Ln(-x),Pi)}

Roots and logarithms of products aren't split::

   In> Assuming({x>0,y>0}, {Sqrt(x*y),Ln(x*y)})
   Out> {Sqrt(x*y),Ln(x*y)}

If the sign of ``a`` is known, ``a*Infinity``, ``Infinity^a`` and ``0^a`` have a value,
and so does ``a^Infinity`` if it is known whether ``a`` is smaller or greater than 1.
Many integrals, limits and infinite sums with parameters depend on it::

   In> Assuming(a>0, Integrate(x,0,Infinity) Exp(-a*x))
   Out> 1/a
   In> Assuming(a>0, Limit(x,Infinity) x^3*Exp(-a*x))
   Out> 0
   In> Assuming(Abs(a)<1, Sum(k,0,Infinity,a^k))
   Out> 1/(1-a)

What is decided
---------------

For each symbol yacas keeps an interval with its possible values. For other comparisons,
such as ``a<b``, it keeps the expression which is positive, ``b-a``. To decide whether
``n<m``, it calculates the interval of ``m-n``, and if this isn't enough, it tries to
write ``m-n`` as a sum or product of expressions whose signs are known.

A comparison which stays as it is can still be true for all possible values. These two
are::

   In> Assuming(x>0, x^2-2*x+2>0)
   Out> 0<x^2-2*x+2
   In> Assuming({a>0,a<b}, a^2<b^2)
   Out> a^2<b^2

Only comparisons in which a symbol with a fact occurs are treated in this way. All others
give the same result as without facts.
