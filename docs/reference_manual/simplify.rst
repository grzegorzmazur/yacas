=============================
Simplification of expressions
=============================

Simplification of expression is a big and non-trivial
subject. Simplification implies that there is a preferred form. In
practice the preferred form depends on the calculation at hand. This
chapter describes the functions offered that allow simplification of
expressions.

.. function:: Simplify(expr)

   try to simplify an expression

   This function writes ``expr`` as a rational function: one fraction,
   cancelled, with the common factor of the numerator and of the denominator
   pulled out. Subexpressions which aren't sums, products, quotients or
   integer powers, such as ``Sin(x)`` or ``Sqrt(x)``, are treated like
   variables. If ``expr`` itself is smaller (has fewer leaves in its
   expression tree), it is returned as it is: ``Simplify((x+1)^6)`` gives
   ``(x+1)^6``. So equal expressions can give different results; for a form
   which is the same for all of them, use :func:`Together`.

   In an equation or inequality, if the difference of the two sides is a
   number, the relation is decided: ``Simplify(x+1>x)`` gives ``True``.
   Otherwise each side is simplified. Lists are simplified element by
   element.

   :Example:

   ::

      In> a*b*a^2/b-a^3
      Out> (b*a^3)/b-a^3;
      In> Simplify(a*b*a^2/b-a^3)
      Out> 0;
      In> Simplify((x^2-1)/(x+1))
      Out> x-1;
      In> Simplify(x^3*y+x*y)
      Out> x*y*(x^2+1);
      In> Simplify((x+1)^6)
      Out> (x+1)^6;


   .. seealso:: :func:`Together`, :func:`FactorialSimplify`, :func:`LnCombine`, :func:`LnExpand`, :func:`RadSimp`, :func:`TrigSimpCombine`

.. function:: Together(expr)

   write a rational expression as one fraction

   This function writes ``expr`` as one fraction, with numerator and
   denominator expanded and without common factors. Subexpressions which
   aren't sums, products, quotients or integer powers, such as ``Sin(x)``
   or ``Sqrt(x)``, are treated like variables. If the coefficients are
   rational, numerator and denominator have integer coefficients without a
   common factor, and the leading coefficient of the denominator is
   positive. So two rational expressions which are equal give the same
   result, and an expression which is zero gives 0. Lists, equations and
   inequalities are done element by element, or side by side.

   :Example:

   ::

      In> Together(1/x+1/(x+1))
      Out> (2*x+1)/(x^2+x);
      In> Together(x/2+1/3)
      Out> (3*x+2)/6;
      In> Together((x^2-1)/(x+1)-x)
      Out> -1;

   .. seealso:: :func:`Simplify`

.. function:: RadSimp(expr)

   simplify expression with nested radicals

   This function tries to write the expression ``expr`` as a sum of roots  of
   integers: :math:`\sqrt{e_1} + \sqrt{e_2} + ...`, where :math:`e_1,e_2` and so
   on are natural numbers. The expression ``expr`` may not contain  free
   variables.

   It does this by trying all possible combinations for :math:`e_1,e_2,\ldots`.
   Every possibility is numerically evaluated using :func:`N` and compared with
   the numerical evaluation of ``expr``. If the approximations are equal (up to
   a certain margin), this possibility is returned. Otherwise, the expression is
   returned unevaluated.

   .. note::
     Due to the use of numerical approximations, there is a small chance that
     the expression returned by :func:`RadSimp` is close but not equal to
     ``expr``::

      In> RadSimp(Sqrt(1+10^(-6)))
      Out> 1;

   .. note::
     If the numerical value of ``expr`` is large, the
     number of possibilities becomes exorbitantly big so the evaluation may take
     very long.

   :Example:

   ::

      In> RadSimp(Sqrt(9+4*Sqrt(2)))
      Out> Sqrt(8)+1;
      In> RadSimp(Sqrt(5+2*Sqrt(6)) + Sqrt(5-2*Sqrt(6)))
      Out> Sqrt(12);
      In> RadSimp(Sqrt(14+3*Sqrt(3+2*Sqrt(5-12*Sqrt(3-2*Sqrt(2))))))
      Out> Sqrt(2)+3;

   .. seealso:: :func:`Simplify`, :func:`N`, :func:`Sqrt`

.. function:: FactorialSimplify(expression)

   simplify hypergeometric expressions containing factorials

   :func:`FactorialSimplify` takes an expression that may contain factorials,
   and tries to simplify it. An expression like :math:`\frac{(n+1)!}{n!}` would
   simplify to :math:`(n+1)`.

   .. seealso:: :func:`Simplify`, :func:`!`

.. function:: LnExpand(expr)

   expand a logarithmic expression using standard logarithm rules

   :func:`LnExpand` takes an expression of the form :math:`\ln(expr)`, and
   applies logarithm  rules to expand this into multiple :func:`Ln` expressions
   where possible.  An  expression like :math:`\ln(ab^n)` would be expanded to
   :math:`\ln(a)+n\ln(b)`. If the logarithm of an integer is discovered, it is
   factorised using :func:`Factors` and expanded as though :func:`LnExpand` had
   been given the factorised form.  So :math:`\ln(18)` goes to
   :math:`\ln(2)+2\ln(3)`.

   .. seealso:: :func:`LnCombine`, :func:`Simplify`, :func:`Ln`, :func:`Expand`

.. function:: LnCombine(expr)

   combine logarithmic expressions using standard logarithm rules

   :func:`LnCombine` finds :func:`Ln` terms in the expression it is given, and
   combines them  using logarithm rules.  It is intended to be the converse of
   :func:`LnExpand`.

   .. seealso:: :func:`LnExpand`, :func:`Simplify`, :func:`Ln`

.. function:: TrigSimpCombine(expr)

   combine products of trigonometric functions

   This function applies the product rules of trigonometry, e.g.
   :math:`\cos{u}\sin{v} = \frac{1}{2}(\sin(v-u) + \sin(v+u))`. As a result, all
   products of the trigonometric functions :func:`Cos` and :func:`Sin`
   disappear. The function also tries to simplify the resulting expression as
   much as  possible by combining all similar terms. This function is used in
   for instance :func:`Integrate`, to bring down the expression into a simpler
   form that hopefully can be  integrated easily.

   :Example:

   ::

      In> PrettyPrinter'Set("PrettyForm");
      True
      In> TrigSimpCombine(Cos(a)^2+Sin(a)^2)
      1
      In> TrigSimpCombine(Cos(a)^2-Sin(a)^2)
      Cos( -2 * a )
      Out>
      In> TrigSimpCombine(Cos(a)^2*Sin(b))
      Sin( b )   Sin( -2 * a + b )
      -------- + -----------------
         2               4
        Sin( -2 * a - b )
      - -----------------
               4


   .. seealso:: :func:`Simplify`, :func:`Integrate`, :func:`Expand`, :func:`Sin`, :func:`Cos`, :func:`Tan`

