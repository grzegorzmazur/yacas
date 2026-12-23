#!/usr/bin/env python3
"""Tests for harness.py. The run test needs a yacas binary: $YACAS, or
build/cyacas/yacas/yacas in the repository; the numeric checks need mpmath."""

import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import harness  # noqa: E402
from harness import NumericWorker  # noqa: E402

REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
YACAS = os.environ.get('YACAS', os.path.join(REPO, 'build', 'cyacas', 'yacas', 'yacas'))
PROBLEM = {'file': '1 Algebraic functions/1.1 Binomial products/1.1.1 Linear/1.1.1.1 (a+b x)^m', 'index': '1'}


def row(integrator, status, check='', steps='', suite_steps='2', leaf='10', optimal_leaf='10',
        file=PROBLEM['file']):
    return dict(file=file, index='1', var='x', integrator=integrator, status=status, check=check,
                suite_steps=suite_steps, steps=steps, leaf=leaf, optimal_leaf=optimal_leaf, seconds='0',
                integrand='x', result='x^2/2')


@unittest.skipIf(harness.numeric_checker() is None, 'needs mpmath')
class NumericCheck(unittest.TestCase):
    # results in yacas's FullForm, integrands in infix
    def setUp(self):
        self.check = harness.numeric_checker()

    def test_right(self):
        self.assertEqual(self.check('(/ (/ (- (/ 1 2)) b) (^ (+ a (* b x)) 2))', '1/(a+b*x)^3', 'x', PROBLEM),
                         'numeric')
        self.assertEqual(self.check('(/ (* -2 (ArcTanh (/ (Sqrt (+ a (* b x))) (Sqrt a)))) (Sqrt a))',
                                    '1/(x*Sqrt(a+b*x))', 'x', PROBLEM), 'numeric')
        self.assertEqual(self.check('(+ (* (Complex 0 1) x) (/ (* I (^ x 2)) 2))', 'I*(1+x)', 'x', PROBLEM),
                         'numeric')
        # (Cos(x)^2)^(-1/2)*Sin(x): yacas prints the power as Cos(x)^2^((-1)/2)
        self.assertEqual(self.check('(* (^ (^ (Cos x) 2) (/ -1 2)) (Sin x))', '1/Cos(x)^2', 'x', PROBLEM),
                         'numeric')

    def test_expand_brackets(self):
        # the converter writes Mathematica's Expand as ExpandBrackets (#551)
        self.assertEqual(self.check('(/ (^ (+ 1 x) 3) 3)', 'ExpandBrackets((1+x)^2)', 'x', PROBLEM), 'numeric')
        # and n! as yacas writes it
        self.assertEqual(self.check('(/ (^ (! x) 2) 2)', 'Factorial(x)^2*PolyGamma(0,1+x)', 'x', PROBLEM),
                         'numeric')

    def test_special_functions(self):
        # d/dx EllipticF(ArcSin(x), m) = 1/(Sqrt(1-x^2)*Sqrt(1-m*x^2))
        self.assertEqual(self.check('(EllipticF (ArcSin x) m)', '1/(Sqrt(1-x^2)*Sqrt(1-m*x^2))', 'x', PROBLEM),
                         'numeric')
        self.assertEqual(self.check('(* x (Hypergeometric2F1 (/ 1 2) n (/ 3 2) (- (^ x 2))))', '(1+x^2)^(-n)',
                                    'x', PROBLEM), 'numeric')

    def test_branch_cuts(self):
        # mpmath's inverse functions take Mathematica's values on the branch
        # cuts, as yacas's do (#447): ArcSin(2) is the limit from below
        for result, value in [('(ArcSin 2)', 'Pi/2-I*Ln(2+Sqrt(3))'), ('(ArcCos -2)', 'Pi-I*Ln(2+Sqrt(3))'),
                              ('(ArcTanh 2)', 'Ln(3)/2-I*Pi/2'), ('(ArcCosh -2)', 'Ln(2+Sqrt(3))+I*Pi'),
                              ('(ArcTan (Complex 0 -2))', '-Pi/2-I*Ln(3)/2'),
                              ('(ArcSinh (Complex 0 -2))', '-Ln(2+Sqrt(3))-I*Pi/2'),
                              ('(ArcCoth (/ 1 2))', 'Ln(3)/2-I*Pi/2'), ('(ArcSec (/ 1 2))', 'I*Ln(2+Sqrt(3))'),
                              ('(ArcCsc (/ -1 2))', '-Pi/2+I*Ln(2+Sqrt(3))'), ('(Ln -2)', 'Ln(2)+I*Pi'),
                              ('(^ -8 (/ 1 3))', '1+I*Sqrt(3)')]:
            self.assertEqual(self.check('(* %s x)' % result, value, 'x', PROBLEM), 'numeric', result)

    def test_wrong(self):
        self.assertEqual(self.check('(/ -1 (* b (^ (+ a (* b x)) 2)))', '1/(a+b*x)^3', 'x', PROBLEM), 'wrong')
        problem = dict(PROBLEM, optimal='-1/(2*b*(a+b*x)^2)')
        self.assertEqual(self.check('(/ -1 (* b (^ (+ a (* b x)) 2)))', '1/(a+b*x)^3', 'x', problem), 'wrong')
        # where the optimal antiderivative fails the check too, it can't tell
        problem = dict(PROBLEM, optimal='-1/(b*(a+b*x)^2)')
        self.assertEqual(self.check('(/ -1 (* b (^ (+ a (* b x)) 2)))', '1/(a+b*x)^3', 'x', problem), 'unknown')

    def test_unknown(self):
        self.assertEqual(self.check('(Foo x)', 'x', 'x', PROBLEM), 'unknown')
        self.assertEqual(self.check("(* Rubi'Var'E x)", 'x', 'x', PROBLEM), 'unknown')
        self.assertEqual(self.check('(Ln (- x x))', '1/(x-x)', 'x', PROBLEM), 'unknown')
        self.assertEqual(self.check('(+ x', 'x', 'x', PROBLEM), 'unknown')
        self.assertEqual(self.check('x', 'Foo(x)', 'x', PROBLEM), 'unknown')

    def test_more_points(self):
        # an antiderivative that holds only for x > 1: the first points,
        # in (0.1, 0.9), are on ArcSin's branch cut, where mpmath's value
        # is the conjugate of Mathematica's (#512)
        result = '(/ (* (- (Sqrt (+ 3 x))) (EllipticF (ArcSin (/ 2 (Sqrt (+ 3 x)))) (/ 5 4))) (Sqrt (- (- 3) x)))'
        problem = dict(PROBLEM, optimal='-(Sqrt(3 + x)*EllipticF(ArcSin(2/Sqrt(3 + x)), 5/4))/Sqrt(-3 - x)')
        integrand = '1/(Sqrt(-1 + x)*Sqrt(-2 + x)*Sqrt(-3 - x))'
        self.assertEqual(self.check(result, integrand, 'x', problem), 'numeric')
        rounds = harness.Rounds
        harness.Rounds = 1
        try:
            self.assertEqual(self.check(result, integrand, 'x', problem), 'unknown')
        finally:
            harness.Rounds = rounds

    def test_no_convergence(self):
        # a function mpmath can't evaluate there (#505)
        import mpmath

        class Context(mpmath.MPContext):
            def __init__(self):
                super().__init__()

                def appellf1(*args):
                    raise self.NoConvergence('maxterms exceeded in hyper2d')
                self.appellf1 = appellf1

        saved = mpmath.MPContext
        mpmath.MPContext = Context
        try:
            check = harness.numeric_checker()
        finally:
            mpmath.MPContext = saved
        self.assertEqual(check('(AppellF1 1 1 1 2 x x)', 'x', 'x', PROBLEM), 'unknown')
        problem = dict(PROBLEM, optimal='AppellF1(1, 1, 1, 2, x, x)')
        self.assertEqual(check('(^ x 3)', 'x', 'x', problem), 'unknown')


def sleepy_serve(conn):
    """A numeric check that never ends on `slow`, for NumericWorker."""
    import time
    while True:
        try:
            result, _, _, _ = conn.recv()
        except EOFError:
            return
        if result == 'slow':
            time.sleep(60)
        conn.send('numeric')


class NumericTimeout(unittest.TestCase):
    def test_timeout(self):
        # a check over the time is unknown, and the next one gets a new
        # process (#505)
        worker = NumericWorker(2, sleepy_serve)
        try:
            self.assertEqual(worker('x', 'x', 'x', PROBLEM), 'numeric')
            self.assertEqual(worker('slow', 'x', 'x', PROBLEM), 'unknown')
            self.assertEqual(worker('x', 'x', 'x', PROBLEM), 'numeric')
        finally:
            worker.stop()

    @unittest.skipIf(harness.numeric_checker() is None, 'needs mpmath')
    def test_check(self):
        worker = NumericWorker(60)
        try:
            self.assertEqual(worker('(/ (/ (- (/ 1 2)) b) (^ (+ a (* b x)) 2))', '1/(a+b*x)^3', 'x', PROBLEM),
                             'numeric')
            self.assertEqual(worker('(Foo x)', 'x', 'x', PROBLEM), 'unknown')
        finally:
            worker.stop()


class Report(unittest.TestCase):
    def test_held(self):
        # Rubi gets the integrand unevaluated (#535), unless yacas has to
        # evaluate it
        self.assertEqual(harness.held('Sec(x)^2'), 'Hold(Sec(x)^2)')
        self.assertEqual(harness.held('ExpandBrackets((1+x)^2)/x'), 'ExpandBrackets((1+x)^2)/x')

    def test_summarize(self):
        rows = [row('rubi', 'result', 'symbolic', steps='2'),
                row('rubi', 'result', 'numeric', steps='3', leaf='30'),
                row('rubi', 'result', 'wrong'),
                row('rubi', 'unevaluated'),
                row('rubi', 'limit'),
                row('rubi', 'timeout')]
        s = harness.summarize(rows)
        self.assertEqual((s['problems'], s['verified'], s['A'], s['B'], s['steps'], s['wrong'], s['unevaluated'],
                          s['limit'], s['timeout']), (6, 2, 1, 1, 1, 1, 1, 1, 1))

    def test_report(self):
        rows = [row('rubi', 'result', 'numeric', steps='2'), row('legacy', 'error'),
                row('rubi', 'result', 'wrong', file='4 Trig functions/4.1 Sine/4.1.0 (a sin)^m'),
                row('legacy', 'result', 'symbolic', file='4 Trig functions/4.1 Sine/4.1.0 (a sin)^m')]
        with tempfile.TemporaryDirectory() as d:
            results, out = os.path.join(d, 'r.tsv'), os.path.join(d, 'r.md')
            harness.write_tsv(results, rows, harness.COLUMNS)
            harness.main(['report', results, '-o', out])
            with open(out, encoding='utf-8') as f:
                text = f.read()
        self.assertIn('| all | 2 | 1 | 1 | 1 | 1 | 0 | 0 | 0 | 0 | 1 | 1 | 0 | 0 | 0 | 1 | 0 |', text)
        self.assertIn('| 4 Trig functions/4.1 Sine | 1 |', text)
        self.assertIn('## Wrong results: rubi', text)


@unittest.skipUnless(os.access(YACAS, os.X_OK), 'needs a yacas binary')
class Run(unittest.TestCase):
    def test_run(self):
        problems = [dict(PROBLEM, index='1', var='x', steps='1', integrand='1/(a+b*x)^3',
                         optimal='-1/(2*b*(a+b*x)^2)', alternative=''),
                    dict(PROBLEM, index='2', var='x', steps='2', integrand='x^2*(8*x^3 + 27)^(2/3)',
                         optimal='1/40*(27 + 8*x^3)^(5/3)', alternative='')]
        with tempfile.TemporaryDirectory() as d:
            tsv, results = os.path.join(d, 'p.tsv'), os.path.join(d, 'r.tsv')
            harness.write_tsv(tsv, problems, ['file', 'index', 'var', 'steps', 'integrand', 'optimal', 'alternative'])
            harness.main(['run', tsv, '--yacas', YACAS, '--scripts', os.path.join(REPO, 'scripts'), '--jobs', '1',
                          '-o', results])
            rows = harness.read_tsv(results)
        got = {(r['index'], r['integrator']): r for r in rows}
        r = got[('1', 'rubi')]
        self.assertEqual((r['status'], r['check'], r['steps'], r['leaf'], r['optimal_leaf']),
                         ('result', 'symbolic', '1', '14', '14'))
        self.assertEqual(r['result'], '-1/2/b/(a+b*x)^2')
        # the legacy integrator fails on symbolic coefficients (#440)
        self.assertEqual(got[('1', 'legacy')]['status'], 'error')
        r = got[('2', 'rubi')]
        self.assertEqual((r['status'], r['check'], r['leaf'], r['optimal_leaf']), ('result', 'symbolic', '15', '15'))
        self.assertEqual(got[('2', 'legacy')]['status'], 'unevaluated')

    def test_timeout(self):
        w = harness.Worker(YACAS, os.path.join(REPO, 'scripts'))
        try:
            self.assertIsNone(w.send('While(True) True;', 1))
            self.assertIsNone(w.process)
            self.assertEqual(w.send('WriteString("@a 1\\n");', 30), {'a': '1'})
        finally:
            w.stop()


if __name__ == '__main__':
    unittest.main()
