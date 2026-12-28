**************
Rubi converter
**************

Tools that turn the vendored Rubi sources (``third_party/rubi``) into yacas
code, and test the result. Rubi is yacas's default integrator (issue #445); the
chapter "Integration" of the book of algorithms gives an overview.
Python 3, standard library only, except for the harness's numeric check.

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
    The workflow ``.github/workflows/rubi-generated.yml`` runs the tests here
    and converts the test sample again on pull requests that touch these
    files (issue #427).

``check_tests.py syntax|numeric``
    Checks a converted suite with a yacas binary: every expression parses,
    and converted expressions evaluate to the same numbers as the originals.

``check_rubiform.py TSV [--evaluate]``
    Round-trips a converted suite through the engine form
    (``ToRubiForm``/``FromRubiForm``, issue #428) with a yacas binary.

``harness.py run TSV --yacas BIN --scripts DIR -o RESULTS`` / ``harness.py report RESULTS``
    The test harness (issue #438): integrates the problems of a converted
    suite with Rubi and with the legacy ``Integrate``, in parallel yacas
    processes with a time limit per problem, and grades each result: a
    derivative check (yacas's ``Simplify``, then numerically with mpmath),
    Rubi's step count against the suite's, and the result's LeafCount
    against the optimal antiderivative's. ``report`` turns the results into
    a Markdown report per section. ``harness.ys`` is its yacas side. The
    numeric check needs ``mpmath`` (``pip install mpmath``); everything else
    uses the standard library. The CI workflow ``rubi-harness.yml`` runs it
    on ``tests/rubi/sample.tsv``.

``dump_downvalues.wls [RUBI]`` / ``downvalue_order.py ORDER``
    The order in which Mathematica tries Rubi's rules (issue #424). It puts
    a definition before earlier ones whose patterns it finds more general,
    so its order can differ from ``Rubi.m``'s load order, which the engine
    follows. ``dump_downvalues.wls`` needs the Wolfram Engine
    (``wolframscript -file utils/rubi/dump_downvalues.wls > order.txt``)
    and prints each rule's load index in Mathematica's order;
    ``downvalue_order.py order.txt`` lists the rules tried before rules
    loaded earlier.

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
