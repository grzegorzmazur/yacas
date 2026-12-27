****************
Rubi test sample
****************

``sample.tsv`` holds 2,000 problems from Rubi's integration test suite,
converted to yacas syntax, for the Rubi integrator's CI (see issue #421).

:Source: https://github.com/RuleBasedIntegration/MathematicaSyntaxTestSuite,
         commit ``32b79cedb8a5a80e82e6db9f67e9cdf88cf11217`` (2018-10-25)
:License: MIT, see ``LICENSE``

The suite has 72,254 problems in 215 files. The sample takes problems from
every file in proportion to its size (at least one each), at random with a
fixed seed. Regenerate it, or convert the whole suite, with::

    git clone https://github.com/RuleBasedIntegration/MathematicaSyntaxTestSuite
    git -C MathematicaSyntaxTestSuite checkout 32b79cedb8a5a80e82e6db9f67e9cdf88cf11217
    python3 utils/rubi/rubi_convert.py tests MathematicaSyntaxTestSuite tests/rubi/sample.tsv --sample 2000
    python3 utils/rubi/rubi_convert.py tests MathematicaSyntaxTestSuite full.tsv

The full conversion takes about 80 seconds and writes 29 MB.

Columns
=======

Tab-separated, with a header row:

``file``
    Test file, relative to the suite root, without ``.m``.
``index``
    Position of the problem in that file, counting from 1.
``var``
    Integration variable.
``steps``
    Rubi's step count. These come from Rubi 4.16; the 4.17.3 rules may take
    a different number of steps. Zero (2,626 problems in the suite) goes
    with an optimal antiderivative that is ``Unintegrable(...)`` or
    ``CannotIntegrate(...)``, i.e. none is expected. 143 problems have a
    negative count, which the suite does not explain.
``integrand``, ``optimal``
    The integrand and the optimal antiderivative.
``alternative``
    Another form of the antiderivative (872 problems in the suite), or empty.

Conversion
==========

* Mathematica names become yacas ones where yacas has the function:
  ``Log`` → ``Ln`` (``Log[b, x]`` → ``Ln(x)/Ln(b)``), ``E^u`` → ``Exp(u)``,
  ``ProductLog`` → ``LambertW``, ``Expand`` → ``ExpandBrackets``. Other
  functions and constants keep their names (``EulerGamma``, ``ArcSech``,
  ``PolyLog``, ``EllipticF``, ``Hypergeometric2F1``, ...); yacas leaves the
  ones it does not know unevaluated.
* ``Derivative[n][f][x]`` → ``(Deriv(x, n) f(x))`` for a positive integer
  ``n``; otherwise the inert ``Derivative(n, f, x)``. ``Int[u, x]`` →
  ``(Integrate(x) (u))``. Rubi's ``Subst`` becomes ``RubiSubst``, because
  yacas's ``Subst`` takes different arguments. ``Unintegrable`` and
  ``CannotIntegrate`` stay as they are.
* Optimal antiderivatives that depend on the Mathematica version
  (``If[$VersionNumber >= 8, ...]``) take the branch for version 13.
* Negative exponents and other operands are bracketed for yacas's
  precedences: yacas reads ``x^-1*3`` as ``x^(-3)``.

Checks
======

``utils/rubi/check_tests.py syntax`` parses every expression with yacas:
all 4,027 in the sample and all 145,380 in the full suite parse, with nothing
left over. ``utils/rubi/check_tests.py numeric`` evaluates the original
Mathematica expressions and the converted ones at random points: in the
sample, all 3,050 expressions made of elementary functions agree.

Rule files for the engine's tests
=================================

``tests/rubirules.yts`` reads these, in the engine's FullForm rule format
(``cyacas/libyacas/include/yacas/rubirules.h``):

``test-rules-linear.m``
    Eight of Rubi 4.17.3's rules (seven from ``1.1.1.1 (a+b x)^m``, and the
    sum rule from ``1.4.1 Algebraic function simplification``), written by
    hand with their numbers in Rubi's load order. Rubi is MIT licensed too.
``test-rules-sin.m``, ``test-rules-first.m``
    One made-up rule each, for lazy loading.
