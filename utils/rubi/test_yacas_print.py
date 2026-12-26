"""Tests for yacas_print and rubi_tests. Run: python3 -m unittest discover -s utils/rubi"""

import unittest

import rubi_tests as rt
from mparse import Symbol, parse
from yacas_print import YacasPrintError, to_yacas

X = Symbol('x')

CASES = [
    ('a+b*x', 'a + b*x'),
    ('(a+b*x)^m', '(a + b*x)^m'),
    ('-x^2', '-x^2'),
    ('a-b*c', 'a - b*c'),
    ('a-b-c', 'a - b - c'),
    ('a-(b-c)', 'a - (b - c)'),
    ('a*b/c', 'a*b/c'),
    ('(a + b*x)^(m + 1)/(b*(m + 1))', '(a + b*x)^(m + 1)/(b*(m + 1))'),
    ('x^-1*3', '3/x'),                       # yacas would read x^-1*3 as x^(-3)
    ('x^(-1/2)', 'x^(-1/2)'),
    ('(-1)^(1/2)', '(-1)^(1/2)'),
    ('a^b^c', 'a^b^c'),
    ('(a^b)^c', '(a^b)^c'),
    ('a/(b/c)', 'a/(b/c)'),
    ('-(a+b)', '-(a + b)'),
    ('-1/x', '-1/x'),
    ('x*(-1)', 'x*(-1)'),
    ('1/2*x', 'x/2'),
    ('Sin[x]^2*Cos[x]^(-3)', 'Sin(x)^2/Cos(x)^3'),
    ('2.*x', '2.0*x'),
    # names
    ('E^x', 'Exp(x)'),
    ('E', 'Exp(1)'),
    ('Log[x]', 'Ln(x)'),
    ('Log[2,x]', 'Ln(x)/Ln(2)'),
    ('EulerGamma*Log[x]', 'EulerGamma*Ln(x)'),
    ('ProductLog[x]', 'LambertW(x)'),
    ('Expand[(d+e*x)^4]', 'ExpandBrackets((d + e*x)^4)'),
    ('Factorial[a+b*x]^n', 'Factorial(a + b*x)^n'),
    ('HypergeometricPFQ[{-m, 1}, {2}, x]', 'HypergeometricPFQ({-m, 1}, {2}, x)'),
    ('D*x+C', 'D*x + C'),
    # constructs with special forms
    ('Derivative[1][f][x]', '(Deriv(x) f(x))'),
    ('Derivative[2][g][x]*h[x]', '(Deriv(x, 2) g(x))*h(x)'),
    ('Derivative[m][f][x]', 'Derivative(m, f, x)'),
    ('Defer[Subst][Unintegrable[u,x],x,Sqrt[x]]', 'RubiSubst(Unintegrable(u, x), x, Sqrt(x))'),
    ('Int[x^2,x]+1', '(Integrate(x) (x^2)) + 1'),
]


class TestPrinter(unittest.TestCase):
    def test_cases(self):
        for src, expected in CASES:
            with self.subTest(src=src):
                self.assertEqual(to_yacas(parse(src), X), expected)

    def test_unsupported(self):
        with self.assertRaises(YacasPrintError):
            to_yacas(parse('Foo[1][x]'), X)


class TestSuite(unittest.TestCase):
    def test_version(self):
        e = rt.resolve_version(parse('If[$VersionNumber>=8, a, b] + If[$VersionNumber<9, c, d]'))
        self.assertEqual(to_yacas(e), 'a + d')

    def test_sample(self):
        probs = [rt.Problem('f%d' % (i % 7), i, 0, None, X, 1, None, None) for i in range(1000)]
        probs += [rt.Problem('small', 1, 0, None, X, 1, None, None)]
        s = rt.sample(probs, 100, seed=3)
        self.assertEqual(len(s), 100)
        self.assertEqual(s, rt.sample(probs, 100, seed=3))
        self.assertIn('small', [p.file for p in s])
        self.assertLessEqual(max(sum(p.file == f for p in s) for f in set(p.file for p in s)), 15)


if __name__ == '__main__':
    unittest.main()
