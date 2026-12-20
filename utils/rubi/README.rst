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

``rubi_convert.py rules [OUT]``
    Writes the rules in the engine's rule-file format (issue #425) under
    ``OUT``, by default ``scripts/rubi.rep``, where the generated files are
    committed: ``rules/<number>.m`` for each rule file of Rubi (its ``Int``
    rules, numbered in Rubi's load order, and its other definitions),
    ``rules/values.m`` for the values the rule files assign, and
    ``rules.ys``, which lists the files in load order with the functions
    that lazy loading waits for (``RubiDeclareRules``). Rerun it after
    changing the converter or the vendored Rubi;
    ``test_rubi_rules.py`` fails while the committed files are out of date.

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

``rubi_rules.py``
    Rubi's names and shapes in the engine's (``Log`` to ``Ln``, ``Sqrt`` and
    ``Exp`` to ``Power``, ...), the functions a rule requires, the rule
    files.

``rubi_tests.py``
    Reads the test suite, picks the CI sample, writes the TSV file.

Tests::

    python3 -m unittest discover -s utils/rubi
