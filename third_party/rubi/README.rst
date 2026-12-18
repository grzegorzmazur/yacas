****
Rubi
****

Rubi, the rule-based integrator by Albert D. Rich, as input for the yacas
port (see issue #421).

:Source: https://github.com/RuleBasedIntegration/Rubi
:Version: 4.17.3, tag ``4.17.3.0``, commit
          ``f7fa0fd7bfacd326bc9e125473c5bad41cfad4e4`` (2023-12-15,
          "Albert's posthumous release from files on his computer")
:License: MIT, see ``LICENSE``

Do not edit these files. To update them from an upstream checkout::

    python3 utils/rubi/vendor_rubi.py /path/to/Rubi

The files are byte-for-byte copies; most have CRLF line endings, so
``.gitattributes`` here turns off line-ending conversion.

Contents
========

``IntegrationRules/``
    The 199 rule files that ``Rubi.m`` loads, in upstream's directory
    layout: 7,391 ``Int`` definitions.
``IntegrationUtilityFunctions.m``
    Rubi's utility functions.
``Rubi.m``
    The Mathematica package; it sets the order in which the rule files are
    loaded, which matters.
``LICENSE``
    Upstream license.

Left out
========

* ``4 Trig functions/4.7 Miscellaneous/(a sin(m x) + b cos(n x))^p.m``,
  which ``Rubi.m`` does not load.
* The rest of the Mathematica package (``ShowStepRoutines.m``,
  ``ShowStepFormatting.m``, ``RubiPackageTools.m``, ``PacletInfo.m``,
  ``Kernel/``) and the notebooks.

Why not upstream master
=======================

Upstream master after this tag (up to ``61e9c18``, 2024-02-22) is not a
consistent rule set:

* Commit ``f8f4069`` ("Partial fix for issue #52", 2024-01-30) added the
  4.17.3 notebooks under ``Rubi/IntegrationRules/`` and rebuilt the ``.m``
  rule files with ``RubiPackageTools.m``. That tool reads the 2018
  notebooks in the top-level ``IntegrationRuleNotebooks/`` folder, so most
  rule files went back to 4.16-era rules (``1.1.1.1 (a+b x)^m.m`` is
  byte-identical to tag ``4.16.1.0``) and 21 old-named files that
  ``Rubi.m`` does not load were added.
* Those rebuilt rules call ``Dist`` 186 times, but the 4.17.3 utility
  functions no longer define ``Dist`` (4.17.3 rules use the ``\[Star]``
  operator instead).

The other post-release upstream changes are left out as well. They don't
change any rule: argument-count checks and ``Message`` instead of
``Print`` in the utility functions, a warning about definite integration
in ``Rubi.m``.

Known upstream defects
======================

Four rule conditions call ``EqQ`` or ``NeQ`` with one argument; both take
two (upstream issue #52). They are kept as they are here:

* ``1.2.1.4 (a+b x+c x^2)^p (d+e x+f x^2)^q.m``: ``NeQ[e^2-4*d*f]``
* ``1.2.4.2 (d x)^m (a x^q+b x^n+c x^(2 n-q))^p.m``: ``EqQ[m+1/2]``
* ``6.1.12 (e x)^m (a+b sinh(c+d x^n))^p.m``: ``EqQ[m-2*n+1]`` (twice)

Format notes
============

* The rule files were written by the Mathematica front end from Albert's
  notebooks: definitions span several lines, are separated by blank lines
  and ``(* ::Code:: *)`` markers, and some rules are commented out.
* The integration variable is ``x_Symbol`` in 7,272 rules and plain ``x_``
  in 119.
* ``u \[Star] v`` is 4.17's inert multiplication (``Star`` in the utility
  functions); it replaces 4.16's ``Dist``.
* 22 rules are wrapped in ``If[TrueQ[$LoadShowSteps], ...]``.
