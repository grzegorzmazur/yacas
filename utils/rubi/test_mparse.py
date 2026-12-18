"""Unit tests for mparse. Run: python3 -m unittest discover -s utils/rubi"""

import unittest

from mparse import ParseError, fullform, parse, parse_statements


CASES = [
    # arithmetic as Mathematica's parser writes it
    ('a+b+c', 'Plus[a, b, c]'),
    ('a-b', 'Plus[a, Times[-1, b]]'),
    ('a-2', 'Plus[a, -2]'),
    ('a-2*b', 'Plus[a, Times[-2, b]]'),
    ('a-b*c', 'Plus[a, Times[-1, b, c]]'),
    ('-x^2', 'Times[-1, Power[x, 2]]'),
    ('-a*b', 'Times[-1, a, b]'),
    ('x^-1', 'Power[x, -1]'),
    ('a^b^c', 'Power[a, Power[b, c]]'),
    ('a/b', 'Times[a, Power[b, -1]]'),
    ('a*b/c', 'Times[a, b, Power[c, -1]]'),
    ('1/2', 'Times[1, Power[2, -1]]'),
    ('(a*b)*c', 'Times[Times[a, b], c]'),
    ('2.', '2.'),
    ('x_^2.', 'Power[Pattern[x, Blank[]], 2.]'),
    # implicit multiplication
    ('a b', 'Times[a, b]'),
    ('u (d+e)', 'Times[u, Plus[d, e]]'),
    ('Sec[d+e x]', 'Sec[Plus[d, Times[e, x]]]'),
    ('2 x y', 'Times[2, x, y]'),
    # \[Star]: between Times and Plus
    ('a \\[Star] Int[u,x]', 'Star[a, Int[u, x]]'),
    ('f/e \\[Star] Int[u,x] - d*f \\[Star] Int[v,x]',
     'Plus[Star[Times[f, Power[e, -1]], Int[u, x]], Times[-1, Star[Times[d, f], Int[v, x]]]]'),
    # patterns
    ('x_', 'Pattern[x, Blank[]]'),
    ('x_Symbol', 'Pattern[x, Blank[Symbol]]'),
    ('a_.', 'Optional[Pattern[a, Blank[]]]'),
    ('_', 'Blank[]'),
    ('_Integer', 'Blank[Integer]'),
    ('args___', 'Pattern[args, BlankNullSequence[]]'),
    ('u__', 'Pattern[u, BlankSequence[]]'),
    ('n_:1', 'Optional[Pattern[n, Blank[]], 1]'),
    ('a_.*x_^m_.', 'Times[Optional[Pattern[a, Blank[]]], Power[Pattern[x, Blank[]], Optional[Pattern[m, Blank[]]]]]'),
    ('F_^(c_.*v_)', 'Power[Pattern[F, Blank[]], Times[Optional[Pattern[c, Blank[]]], Pattern[v, Blank[]]]]'),
    ("g_'[x_]", 'Derivative[1][Pattern[g, Blank[]]][Pattern[x, Blank[]]]'),
    ("f''[x]", 'Derivative[2][f][x]'),
    ('Derivative[n_][f_][x_]', 'Derivative[Pattern[n, Blank[]]][Pattern[f, Blank[]]][Pattern[x, Blank[]]]'),
    # definitions and conditions
    ('f[x_] := x /; x > 0', 'SetDelayed[f[Pattern[x, Blank[]]], Condition[x, Greater[x, 0]]]'),
    ('With[{q=Rt[a,2]}, q /; q>0]', 'With[List[Set[q, Rt[a, 2]]], Condition[q, Greater[q, 0]]]'),
    ('FalseQ[False] = True', 'Set[FalseQ[False], True]'),
    ('Star::error = "x"', 'Set[MessageName[Star, "error"], "x"]'),
    ('MatchQ[u, a_*v_ /; FreeQ[a, x]]', 'MatchQ[u, Condition[Times[Pattern[a, Blank[]], Pattern[v, Blank[]]], FreeQ[a, x]]]'),
    # logic and comparisons
    ('a && b || c', 'Or[And[a, b], c]'),
    ('a || b && c', 'Or[a, And[b, c]]'),
    ('!a && b', 'And[Not[a], b]'),
    ('a && b && c', 'And[a, b, c]'),
    ('a == b == c', 'Equal[a, b, c]'),
    ('a < b <= c', 'Inequality[a, Less, b, LessEqual, c]'),
    ('a === b', 'SameQ[a, b]'),
    ('a =!= b', 'UnsameQ[a, b]'),
    ('a != b', 'Unequal[a, b]'),
    # other operators
    ('(a+b)!', 'Factorial[Plus[a, b]]'),
    ('f[#]&', 'Function[f[Slot[1]]]'),
    ('#2+##', 'Plus[Slot[2], SlotSequence[1]]'),
    ('u[[1]]', 'Part[u, 1]'),
    ('u[[1,2]]', 'Part[u, 1, 2]'),
    ('u[[f[x]]]', 'Part[u, f[x]]'),
    ('f[g[x]]', 'f[g[x]]'),
    ('f[]', 'f[]'),
    ('{a, {b}}', 'List[a, List[b]]'),
    ('x -> y', 'Rule[x, y]'),
    ('x :> y', 'RuleDelayed[x, y]'),
    ('u /. x -> y', 'ReplaceAll[u, Rule[x, y]]'),
    ('f /@ u', 'Map[f, u]'),
    ('f @@ u', 'Apply[f, u]'),
    ('f @ x', 'f[x]'),
    ('x // f', 'f[x]'),
    ('a; b;', 'CompoundExpression[a, b, Null]'),
    ('a (* c (* nested *) *) + b', 'Plus[a, b]'),
    ('"a\\"b"', '"a\\"b"'),
    ('Global`x', 'Global`x'),
]


class TestExpressions(unittest.TestCase):
    def test_cases(self):
        for src, expected in CASES:
            with self.subTest(src=src):
                self.assertEqual(fullform(parse(src)), expected)

    def test_round_trip(self):
        for src, _ in CASES:
            with self.subTest(src=src):
                e = parse(src)
                self.assertEqual(parse(fullform(e)), e)


class TestStatements(unittest.TestCase):
    def test_newline_ends_complete_statement(self):
        src = 'a :=\n  b /;\nc\nd\n'
        self.assertEqual([fullform(e) for _, e in parse_statements(src)],
                         ['SetDelayed[a, Condition[b, c]]', 'd'])

    def test_newlines_inside_brackets(self):
        stmts = parse_statements('f[a,\n b](* x *)\n\n(* y *)\ng[\n]\n')
        self.assertEqual([(line, fullform(e)) for line, e in stmts],
                         [(1, 'f[a, b]'), (5, 'g[]')])

    def test_crlf(self):
        self.assertEqual(len(parse_statements('a\r\nb\r\n')), 2)

    def test_errors(self):
        for src in ('f[a', 'a +', 'f[a]]', '(a', 'a \\[Foo] b', '"abc'):
            with self.subTest(src=src):
                with self.assertRaises(ParseError):
                    parse_statements(src)


if __name__ == '__main__':
    unittest.main()
