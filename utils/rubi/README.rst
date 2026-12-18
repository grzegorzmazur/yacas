**************
Rubi converter
**************

Tools that turn the vendored Rubi sources (``third_party/rubi``) into yacas
code. Work in progress, tracked in issue #421. Python 3, standard library
only.

``vendor_rubi.py UPSTREAM``
    Copies Rubi from an upstream checkout into ``third_party/rubi``.

``rubi_convert.py stats``
    Parses all rule files (in ``Rubi.m``'s load order) and the utility
    functions, and prints counts plus notes on suspicious rules.

``rubi_convert.py fullform`` / ``rubi_convert.py utilities``
    Prints every ``Int`` definition (or utility statement) in FullForm, one
    per line, for diffing against a ``DownValues`` export (issue #424).

``rubi_convert.py tests SUITE OUT [--sample N]``
    Converts Rubi's test suite to a TSV file in yacas syntax (issue #426);
    see ``tests/rubi/README.rst``.

``check_tests.py syntax|numeric``
    Checks a converted suite with a yacas binary: every expression parses,
    and converted expressions evaluate to the same numbers as the originals.

``check_rubiform.py TSV [--evaluate]``
    Round-trips a converted suite through the engine form
    (``ToRubiForm``/``FromRubiForm``, issue #428) with a yacas binary.

Modules:

``mparse.py``
    Parser for the subset of Mathematica InputForm that Rubi uses. Gives
    FullForm trees as Mathematica's parser would, before evaluation.

``rubi_source.py``
    Load order, statement splitting, ``ShowStep`` unwrapping, rule records.

``yacas_print.py``
    Prints FullForm trees as yacas expressions: names, bracketing for
    yacas's operator precedences.

``rubi_tests.py``
    Reads the test suite, picks the CI sample, writes the TSV file.

Tests::

    python3 -m unittest discover -s utils/rubi
