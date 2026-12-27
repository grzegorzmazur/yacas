"""Unit tests for rubi_rules. Run: python3 -m unittest discover -s utils/rubi"""

import os
import re
import tempfile
import unittest

import rubi_rules as rr
import rubi_source as rs
from mparse import Symbol, fullform, parse, parse_statements

REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


def engine(text):
    return fullform(rr.engine(parse(text)))


def required(text):
    out = set()
    rr.required(parse(text), out)
    return out


class TestEngine(unittest.TestCase):
    def test_names(self):
        self.assertEqual(engine('Log[a+b x]'), 'Ln[Plus[a, Times[b, x]]]')
        self.assertEqual(engine('ProductLog[x]'), 'LambertW[x]')
        self.assertEqual(engine('Gamma[n, x] + EulerGamma'), 'Plus[Gamma[n, x], EulerGamma]')
        self.assertEqual(engine('Sin[x]'), 'Sin[x]')

    def test_constants(self):
        self.assertEqual(engine('I*x'), 'Times[Complex[0, 1], x]')
        self.assertEqual(engine('E^x'), 'Power[E, x]')

    def test_shapes(self):
        self.assertEqual(engine('Sqrt[a+b x]'), 'Power[Plus[a, Times[b, x]], Rational[1, 2]]')
        self.assertEqual(engine('Exp[a x]'), 'Power[E, Times[a, x]]')
        self.assertEqual(engine('Log[b, x]'), 'Times[Ln[x], Power[Ln[b], -1]]')
        self.assertEqual(engine('Derivative[1][f][x]'), 'Derivative[1, f, x]')
        # nested: the shapes apply inside each other and inside patterns
        self.assertEqual(engine('Sqrt[Log[x_]]'),
                         'Power[Ln[Pattern[x, Blank[]]], Rational[1, 2]]')
        self.assertEqual(engine('Exp[Sqrt[x]]'), 'Power[E, Power[x, Rational[1, 2]]]')

    def test_left_alone(self):
        # Sqrt with two arguments is not Mathematica's Sqrt
        self.assertEqual(engine('Sqrt[a, b]'), 'Sqrt[a, b]')
        self.assertEqual(engine('Int[u_, x_Symbol]'),
                         'Int[Pattern[u, Blank[]], Pattern[x, Blank[Symbol]]]')


class TestRequired(unittest.TestCase):
    def test_heads(self):
        self.assertEqual(required('Sin[c_. + d_. x_]'), {'Sin'})
        self.assertEqual(required('Log[c_. x_^n_.]^p_.'), {'Log'})
        self.assertEqual(required('(a_. + b_. x_)^m_.'), set())
        self.assertEqual(required('u_ * Sin[x_] * Cos[x_]'), {'Sin', 'Cos'})

    def test_patterns(self):
        self.assertEqual(required('u_'), set())
        self.assertEqual(required('u_Sin'), set())
        self.assertEqual(required('u:Sin[x_]'), {'Sin'})
        self.assertEqual(required('Sin[x_] /; FreeQ[x, Cos]'), {'Sin'})

    def test_optional(self):
        # what an optional argument stands for may be its default
        self.assertEqual(required('x_ * Sin[a_]^p_.'), {'Sin'})
        self.assertEqual(required('f[Optional[Sin[x_]]]'), {'f'})
        self.assertEqual(required('1/2'), set())


class TestRecords(unittest.TestCase):
    def test_number(self):
        self.assertEqual(rr.number('1 Algebraic functions/1.1 Binomial products/'
                                   '1.1.1 Linear/1.1.1.1 (a+b x)^m'), '1.1.1.1')
        self.assertEqual(rr.number('9 Miscellaneous/9.1 Integrand simplification rules'), '9.1')

    def test_record(self):
        text = rr.record(12, '1.1.1.1 (a+b x)^m:29', parse('Int[x_^m_., x_Symbol]'),
                         parse('x^(m+1)/(m+1) /; FreeQ[m, x]'))
        self.assertEqual(text.splitlines()[0], 'RubiRule[12, "1.1.1.1 (a+b x)^m:29",')
        e = parse(text)
        self.assertEqual(e.head, Symbol('RubiRule'))
        self.assertEqual(len(e.args), 4)
        self.assertEqual(e.args[0], 12)
        self.assertEqual(fullform(e.args[2]), 'Int[Power[Pattern[x, Blank[]], '
                         'Optional[Pattern[m, Blank[]]]], Pattern[x, Blank[Symbol]]]')

    def test_name_quoting(self):
        with self.assertRaises(ValueError):
            rr.record(1, 'a "b"', Symbol('x'), Symbol('y'))


@unittest.skipUnless(os.path.isdir(rs.DEFAULT_ROOT), 'third_party/rubi not present')
class TestConversion(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.files, cls.values, cls.count = rr.convert()

    def test_counts(self):
        self.assertEqual(len(self.files), 199)
        self.assertEqual(self.count, 7391)
        self.assertEqual(self.values, ['RubiValue[$UseGamma, False]\n'])

    def test_records(self):
        orders = []
        definitions = {}
        for num, (source, text, triggers) in self.files.items():
            for _, e in parse_statements(text):
                self.assertEqual(e.head, Symbol('RubiRule'), num)
                self.assertEqual(len(e.args), 4, num)
                f = e.args[2].head.name
                if f == 'Int':
                    orders.append(e.args[0])
                else:
                    definitions.setdefault(f, []).append(e.args[0])
                    self.assertEqual(triggers, [], num)
                for a in e.args[2:]:
                    self.assertIsNone(re.search(r'(?<![A-Za-z$])(Sqrt|Log|Exp|ProductLog)\[',
                                                fullform(a)), num)
        # Int rules numbered in Rubi's load order
        self.assertEqual(orders, list(range(1, self.count + 1)))
        self.assertEqual(definitions, {'IntLinearQ': [1], 'IntBinomialQ': [1, 2, 3],
                                       'IntQuadraticQ': [1]})

    def test_triggers(self):
        any_file = [num for num, (_, _, t) in self.files.items() if not t]
        self.assertIn('1.1.1.1', any_file)
        # Rubi's trig rules are for its inert sin, cos, ... (DeactivateTrig)
        self.assertEqual(self.files['4.1.1.1'][2], ['cos', 'sin'])
        self.assertEqual(self.files['3.1.5'][2], ['Ln', 'PolyLog'])
        self.assertEqual(len(any_file), 82)

    def test_utilities(self):
        text = rr.utilities()
        defined = {}
        values = 0
        for _, e in parse_statements(text):
            if e.head == Symbol('RubiValue'):
                values += 1
                continue
            self.assertEqual(e.head, Symbol('RubiRule'))
            f = e.args[2].head.name
            defined.setdefault(f, []).append(e.args[0])
        # what the rules use, and UTILITIES, with what they use
        for f in rr.UTILITIES + ['Simp', 'Star', 'Subst', 'Rt', 'Coeff', 'ExpandIntegrand', 'NormalizeIntegrand']:
            self.assertIn(f, defined)
        for f in rr.HAND_PORTED:
            self.assertNotIn(f, defined)
        self.assertEqual(len(defined), 276)
        self.assertEqual(sum(len(v) for v in defined.values()), 674)
        self.assertEqual(values, 10)
        self.assertIn('RubiValue[$TrigFunctions, List[Sin, Cos, Tan, Cot, Sec, Csc]]', text)
        # a default value, If[Not[NumberQ[$TimeLimit]], $TimeLimit=5.0] (#689)
        self.assertIn('RubiValue[$TimeLimit, 5.0]', text)
        # numbered per function, in source order
        for f, orders in defined.items():
            self.assertEqual(orders, list(range(1, len(orders) + 1)), f)
        self.assertEqual(len(defined['GtQ']), 2)
        self.assertIn('Or[Quiet[PossibleZeroQ[Plus[u, Times[-1, v]]]], SameQ[Refine[Equal[u, v]], True]]', text)

    def test_committed_files_are_current(self):
        out = os.path.join(REPO, 'scripts', 'rubi.rep')
        if not os.path.isdir(out):
            self.skipTest('scripts/rubi.rep not present')
        with tempfile.TemporaryDirectory() as tmp:
            rr.write(tmp)
            for root, _, names in os.walk(tmp):
                for name in names:
                    path = os.path.join(root, name)
                    rel = os.path.relpath(path, tmp)
                    with open(path, encoding='utf-8') as f, \
                            open(os.path.join(out, rel), encoding='utf-8') as g:
                        self.assertTrue(f.read() == g.read(),
                                        '%s is out of date: run utils/rubi/rubi_convert.py rules' % rel)
            self.assertEqual(sorted(os.listdir(os.path.join(tmp, 'rules'))),
                             sorted(os.listdir(os.path.join(out, 'rules'))))


if __name__ == '__main__':
    unittest.main()
