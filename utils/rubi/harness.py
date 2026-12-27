#!/usr/bin/env python3
"""Test harness for the Rubi integrator (issue #438).

usage:
  harness.py run TSV --yacas BIN --scripts DIR [options] -o RESULTS
      integrate the problems of TSV (from `rubi_convert.py tests`, e.g.
      tests/rubi/sample.tsv) with Rubi (RubiIntegrate's engine), the legacy
      integrator alone (Integrate'Legacy), Integrate as it is (Rubi, then
      the legacy integrator where Rubi gives no antiderivative) or several,
      and grade each result; write one row per problem and integrator to
      RESULTS
  harness.py report RESULTS [-o REPORT]
      a Markdown report of RESULTS, per section of the test suite

Options of run:
  --integrator rubi|legacy|default|both|all
                    (default both: rubi and legacy; all: the three)
  --timeout S       seconds for one integration (default 30)
  --check-timeout S seconds for the symbolic derivative check (default 5)
  --numeric-timeout S  seconds for the numeric check (default 60)
  --jobs N          yacas processes working in parallel (default: CPUs)
  --match REGEX     only problems whose file matches REGEX
  --limit N         only the first N problems (after --match)

Each yacas process loads harness.ys and takes problems one at a time; one
that runs over its time is killed and replaced. Grades:

status   result, unevaluated (Rubi's result still holds Int, Unintegrable
         or CannotIntegrate; Integrate's holds Integrate or AntiDeriv),
         error, limit (Rubi's step limit), timeout
check    for results: `symbolic` when yacas's Simplify takes D(x) result -
         integrand to 0; else `numeric` when the derivative of the result,
         computed with mpmath, equals the integrand at one of three random
         points (parameters in (0.3, 1.7), the variable in (0.1, 0.9)),
         or of up to five more rounds of three, the variable in (-3, 3),
         while neither the result nor the optimal antiderivative passes;
         `wrong` when, in a round, it differs at every point where both
         can be evaluated and the suite's optimal antiderivative passes
         there; `unknown` when neither check could tell, or the numeric
         check ran over its time (mpmath can take minutes over some
         special functions)
steps    Rubi's steps, and the suite's (from Rubi 4.16: a mismatch is a
         hint, not a failure)
leaf     LeafCount of the result in the engine's form (Mathematica's
         LeafCount), and of the optimal antiderivative; a verified result is
         graded A when it is at most twice the optimal's, else B

mpmath is needed for the numeric check (pip install mpmath); without it,
results that Simplify can't verify are `unknown`.
"""

import argparse
import collections
import csv
import multiprocessing
import os
import queue
import random
import re
import subprocess
import sys
import threading
import time
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
HARNESS_YS = os.path.join(HERE, 'harness.ys')

# Harness'Rubi, Harness'Legacy and Harness'Default in harness.ys
INTEGRATORS = ('rubi', 'legacy', 'default')

COLUMNS = ['file', 'index', 'var', 'integrator', 'status', 'check', 'suite_steps', 'steps', 'leaf', 'optimal_leaf',
           'seconds', 'integrand', 'result']


def read_tsv(path):
    with open(path, encoding='utf-8', newline='') as f:
        rows = list(csv.reader(f, delimiter='\t', quoting=csv.QUOTE_NONE))
    return [dict(zip(rows[0], r)) for r in rows[1:]]


class TsvWriter:
    def __init__(self, path, columns):
        self.file = open(path, 'w', encoding='utf-8', newline='')
        self.writer = csv.writer(self.file, delimiter='\t', quoting=csv.QUOTE_NONE, escapechar='\\',
                                 lineterminator='\n')
        self.columns = columns
        self.writer.writerow(columns)

    def write(self, row):
        self.writer.writerow([str(row.get(c, '')).replace('\t', ' ').replace('\n', ' ') for c in self.columns])
        self.file.flush()

    def close(self):
        self.file.close()


def write_tsv(path, rows, columns):
    w = TsvWriter(path, columns)
    for r in rows:
        w.write(r)
    w.close()


# ------------------------------------------------------------------ yacas

class Worker:
    """A yacas process reading problems from its standard input."""

    def __init__(self, yacas, scripts):
        self.command = [yacas, '--rootdir', scripts, '-pc']
        self.process = None
        self.lines = None

    def start(self):
        self.process = subprocess.Popen(self.command, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                        stderr=subprocess.STDOUT, text=True, bufsize=1)
        self.lines = queue.Queue()
        threading.Thread(target=self._read, args=(self.process, self.lines), daemon=True).start()
        path = HARNESS_YS.replace('\\', '/')
        if self.send('Load("%s");' % path, 60) is None:
            raise RuntimeError('yacas did not load ' + path)

    @staticmethod
    def _read(process, lines):
        with process.stdout:
            for line in process.stdout:
                lines.put(line.rstrip('\n'))
        lines.put(None)

    def stop(self):
        if self.process:
            self.process.kill()
            self.process.wait()
            try:
                self.process.stdin.close()
            except OSError:
                pass
            self.process = None

    def send(self, statements, timeout):
        """Run the statements; their @tag lines as a dict, None on timeout or exit."""
        if self.process is None:
            self.start()
        marker = '@done %d' % random.randrange(10 ** 9)
        try:
            self.process.stdin.write('%s\nWriteString("%s\\n");\n' % (statements, marker))
            self.process.stdin.flush()
        except OSError:
            self.stop()
            return None
        tags, block = {}, None
        deadline = time.monotonic() + timeout
        while True:
            try:
                line = self.lines.get(timeout=max(0.0, deadline - time.monotonic()))
            except queue.Empty:
                line = None
            if line is None:
                self.stop()
                return None
            if line == marker:
                return tags
            if block is not None:
                if line == '@end ' + block[0]:
                    tags[block[0]] = ' '.join(block[1])
                    block = None
                else:
                    block[1].append(line.strip())
            elif line.startswith('@begin '):
                block = (line[7:].strip(), [])
            elif line.startswith('@'):
                tag, _, value = line[1:].partition(' ')
                tags[tag] = value.strip()


def held(f):
    """The integrand for Rubi: unevaluated, as in Mathematica, where yacas's
    evaluation would change it (Sec(x) to 1/Cos(x), Erfi(u) to -I*Erf(I*u),
    a/b + c/b to (a + c)/b; #535). ExpandBrackets is the converter's name for
    Mathematica's Expand, which yacas has to evaluate."""
    return f if 'ExpandBrackets' in f else 'Hold(%s)' % f


def integrate(worker, problem, integrator, timeout, check_timeout, numeric):
    x, f = problem['var'], problem['integrand']
    row = {k: problem[k] for k in ('file', 'index', 'var', 'integrand')}
    row.update(integrator=integrator, suite_steps=problem['steps'], check='')
    function = 'Harness\'' + integrator.capitalize()
    start = time.monotonic()
    tags = worker.send('%s(%s, %s, Hold(%s));' % (function, x, held(f) if integrator == 'rubi' else f,
                                                 problem['optimal']), timeout)
    row['seconds'] = '%.2f' % (time.monotonic() - start)
    if tags is None:
        row['status'] = 'timeout'
        return row
    row['status'] = tags.get('status', 'error')
    for t, c in (('steps', 'steps'), ('leaf', 'leaf'), ('optleaf', 'optimal_leaf'), ('result', 'result')):
        if t in tags:
            row[c] = tags[t]
    if row['status'] != 'result':
        return row
    sym = worker.send('Harness\'Check(%s, %s);' % (x, f), check_timeout)
    if sym is not None and sym.get('symbolic') == 'zero':
        row['check'] = 'symbolic'
    else:
        row['check'] = numeric(tags.get('lisp', ''), f, x, problem) if numeric else 'unknown'
    return row


# ---------------------------------------------------------- numeric check

# rounds of three points the numeric check tries at most (#512)
Rounds = 6


def numeric_checker():
    """check(result, integrand, x, problem) with mpmath, or None without it."""
    try:
        import mpmath
    except ImportError:
        return None
    # a context of its own: mpmath's functions change the working precision
    # of their context, so threads can't share one
    ctx = mpmath.MPContext()
    ctx.dps = 30

    def incomplete_beta(z, a, b):
        return ctx.betainc(a, b, 0, z)

    functions = {
        'Sqrt': ctx.sqrt, 'Exp': ctx.exp, 'Ln': ctx.log, 'Abs': abs,
        'Sin': ctx.sin, 'Cos': ctx.cos, 'Tan': ctx.tan, 'Cot': ctx.cot, 'Sec': ctx.sec, 'Csc': ctx.csc,
        'Sinh': ctx.sinh, 'Cosh': ctx.cosh, 'Tanh': ctx.tanh, 'Coth': ctx.coth, 'Sech': ctx.sech,
        'Csch': ctx.csch,
        'ArcSin': ctx.asin, 'ArcCos': ctx.acos, 'ArcTan': ctx.atan, 'ArcCot': ctx.acot, 'ArcSec': ctx.asec,
        'ArcCsc': ctx.acsc, 'ArcSinh': ctx.asinh, 'ArcCosh': ctx.acosh, 'ArcTanh': ctx.atanh,
        'ArcCoth': ctx.acoth, 'ArcSech': ctx.asech, 'ArcCsch': ctx.acsch,
        'Complex': lambda a, b: ctx.mpc(a, b),
        'Erf': ctx.erf, 'Erfc': ctx.erfc, 'Erfi': ctx.erfi,
        'FresnelS': ctx.fresnels, 'FresnelC': ctx.fresnelc,
        'ExpIntegralEi': ctx.ei, 'ExpIntegralE': ctx.expint, 'LogIntegral': ctx.li,
        'SinIntegral': ctx.si, 'CosIntegral': ctx.ci, 'SinhIntegral': ctx.shi, 'CoshIntegral': ctx.chi,
        'Gamma': lambda a, *z: ctx.gamma(a) if not z else ctx.gammainc(a, *z),
        'LogGamma': ctx.loggamma,
        'PolyGamma': lambda n, *z: ctx.digamma(n) if not z else ctx.psi(n, z[0]),
        'Zeta': ctx.zeta, 'PolyLog': ctx.polylog,
        'LambertW': ctx.lambertw, 'ProductLog': lambda *a: ctx.lambertw(a[-1], *a[:-1]),
        'EllipticE': ctx.ellipe, 'EllipticF': ctx.ellipf, 'EllipticK': ctx.ellipk, 'EllipticPi': ctx.ellippi,
        'Hypergeometric2F1': ctx.hyp2f1, 'Hypergeometric1F1': ctx.hyp1f1, 'HypergeometricU': ctx.hyperu,
        'HypergeometricPFQ': ctx.hyper, 'AppellF1': ctx.appellf1,
        'Beta': lambda *a: ctx.beta(*a) if len(a) == 2 else incomplete_beta(*a),
        'BesselJ': ctx.besselj, 'BesselY': ctx.bessely, 'BesselI': ctx.besseli, 'BesselK': ctx.besselk,
        # the converter's name for Mathematica's Expand (#551)
        'ExpandBrackets': lambda u: u,
        'Factorial': lambda z: ctx.gamma(z + 1),
    }
    constants = {'Pi': ctx.pi, 'E': ctx.e, 'I': ctx.mpc(0, 1), 'EulerGamma': ctx.euler, 'Catalan': ctx.catalan}
    token = re.compile(r'\s*(?:(\d+\.\d*(?:[eE][-+]?\d+)?|\d+)|([A-Za-z][A-Za-z0-9]*)|(\S))')

    def compile_(text):
        """A function of a dict of variable values, and the variables."""
        out, names, pos = [], set(), 0
        while pos < len(text):
            m = token.match(text, pos)
            if not m:
                break
            pos = m.end()
            number, name, op = m.groups()
            if number:
                out.append('M(%r)' % number)
            elif name:
                call = text[pos:pos + 1] == '('
                if call:
                    if name not in functions:
                        raise KeyError(name)
                    out.append('F[%r]' % name)
                elif name in constants:
                    out.append('C[%r]' % name)
                else:
                    names.add(name)
                    out.append('V[%r]' % name)
            elif op in '+-*/(),':
                out.append(op)
            elif op == '^':
                out.append('**')
            elif op == '{':
                out.append('[')
            elif op == '}':
                out.append(']')
            else:
                raise KeyError(op)
        code = compile(' '.join(out), '<expression>', 'eval')
        env = {'M': ctx.mpf, 'F': functions, 'C': constants, '__builtins__': {}}
        return (lambda values: eval(code, env, {'V': values})), names

    lisp_token = re.compile(r'\s*([()]|[^\s()]+)')
    operators = {'+': lambda *a: a[0] if len(a) == 1 else a[0] + a[1],
                 '-': lambda *a: -a[0] if len(a) == 1 else a[0] - a[1],
                 '*': lambda a, b: a * b, '/': lambda a, b: a / b, '^': lambda a, b: a ** b,
                 'List': lambda *a: list(a), '!': lambda a: ctx.gamma(a + 1)}
    number = re.compile(r'-?(\d+\.?\d*|\.\d+)([eE][-+]?\d+)?$')

    def compile_lisp(text):
        """compile_ for yacas's FullForm: (+ a (* 2 x)), ..."""
        tokens = lisp_token.findall(text)
        pos = [0]
        names = set()

        def parse():
            t = tokens[pos[0]]
            pos[0] += 1
            if t != '(':
                if t == ')':
                    raise SyntaxError(text)
                if number.match(t):
                    n = ctx.mpf(t)
                    return lambda values: n
                if t in constants:
                    c = constants[t]
                    return lambda values: c
                if not re.fullmatch(r'[A-Za-z][A-Za-z0-9]*', t):
                    raise KeyError(t)
                names.add(t)
                return lambda values: values[t]
            head = tokens[pos[0]]
            pos[0] += 1
            f = operators.get(head) or functions.get(head)
            if f is None:
                raise KeyError(head)
            args = []
            while tokens[pos[0]] != ')':
                args.append(parse())
            pos[0] += 1
            return lambda values: f(*[a(values) for a in args])

        try:
            e = parse()
        except IndexError:
            raise SyntaxError(text)
        if pos[0] != len(tokens):
            raise SyntaxError(text)
        return e, names

    def compare(big, fx, x, params, xs):
        """('numeric' | 'wrong' | 'unknown'): d/dx big against fx at the points"""
        agree = differ = 0
        for x0 in xs:
            try:
                d = ctx.diff(lambda t: big(dict(params, **{x: t})), x0)
                v = fx(dict(params, **{x: x0}))
            except (ArithmeticError, ValueError, TypeError, KeyError, NameError, ctx.NoConvergence):
                continue
            if not (ctx.isfinite(d) and ctx.isfinite(v)):
                continue
            if abs(d - v) <= ctx.mpf('1e-15') * max(abs(v), abs(d), ctx.mpf('1e-30')):
                agree += 1
            else:
                differ += 1
        return 'numeric' if agree else 'wrong' if differ else 'unknown'

    def check(result, integrand, x, problem):
        """result in FullForm, integrand in infix. A result that fails where
        the suite's optimal antiderivative fails too is `unknown`: the
        points hit a branch cut, or a convention of mpmath's"""
        try:
            big, fx = compile_lisp(result), compile_(integrand)
        except (KeyError, SyntaxError):
            return 'unknown'
        rng = random.Random('%s %s' % (problem['file'], problem['index']))
        names = sorted((big[1] | fx[1]) - {x})
        opt = None
        # three points, then more rounds, x in a wider range, while neither
        # the result nor the optimal antiderivative passes (#512):
        # antiderivatives with elliptic integrals or AppellF1 often hold on
        # part of the line only
        for round_ in range(Rounds):
            low, high = (0.1, 0.9) if round_ == 0 else (-3, 3)
            params = {n: ctx.mpf(round(rng.uniform(0.3, 1.7), 4)) for n in names}
            xs = [ctx.mpf(round(rng.uniform(low, high), 4)) for _ in range(3)]
            verdict = compare(big[0], fx[0], x, params, xs)
            if verdict == 'numeric':
                return verdict
            if verdict == 'wrong':
                if not problem.get('optimal'):
                    return verdict
                if opt is None:
                    try:
                        opt = compile_(problem['optimal'])
                    except (KeyError, SyntaxError):
                        return 'unknown'
                if compare(opt[0], fx[0], x, dict({n: ctx.mpf(1) for n in opt[1]}, **params), xs) == 'numeric':
                    return verdict
        return 'unknown'

    return check


def serve_numeric(conn):
    """The numeric check of NumericWorker's process: (result, integrand, x,
    problem) in, the verdict out."""
    check = numeric_checker()
    while True:
        try:
            task = conn.recv()
        except EOFError:
            return
        try:
            verdict = check(*task)
        except Exception:  # whatever mpmath raises
            verdict = 'unknown'
        conn.send(verdict)


class NumericWorker:
    """numeric_checker()'s check in a process of its own, stopped and
    replaced when a check runs over the time: the verdict is then
    `unknown`. mpmath can't be interrupted otherwise."""

    def __init__(self, timeout, serve=serve_numeric):
        self.timeout = timeout
        self.serve = serve
        self.process = None
        self.conn = None

    def start(self):
        context = multiprocessing.get_context('spawn')
        self.conn, child = context.Pipe()
        self.process = context.Process(target=self.serve, args=(child,), daemon=True)
        self.process.start()
        child.close()

    def stop(self):
        if self.process is not None:
            self.process.kill()
            self.process.join()
            self.conn.close()
            self.process = None

    def __call__(self, result, integrand, x, problem):
        if self.process is None:
            self.start()
        self.conn.send((result, integrand, x, problem))
        try:
            if self.conn.poll(self.timeout):
                return self.conn.recv()
        except EOFError:
            pass
        self.stop()
        return 'unknown'


def run(args):
    problems = read_tsv(args.tsv)
    if args.match:
        problems = [p for p in problems if re.search(args.match, p['file'])]
    if args.limit:
        problems = problems[:args.limit]
    integrators = {'both': ['rubi', 'legacy'], 'all': list(INTEGRATORS)}.get(args.integrator, [args.integrator])
    checks = numeric_checker() is not None
    if not checks:
        print('mpmath not found: no numeric checks', file=sys.stderr)
    tasks = [(p, i) for p in problems for i in integrators]
    local = threading.local()
    workers = []
    lock = threading.Lock()
    done = [0]

    # rows are written as they come, so that a long run can be looked at
    out = TsvWriter(args.output, COLUMNS)

    def work(task):
        if not hasattr(local, 'worker'):
            local.worker = Worker(args.yacas, args.scripts)
            local.numeric = NumericWorker(args.numeric_timeout) if checks else None
            with lock:
                workers.append(local.worker)
                if local.numeric:
                    workers.append(local.numeric)
        row = integrate(local.worker, task[0], task[1], args.timeout, args.check_timeout, local.numeric)
        with lock:
            out.write(row)
            done[0] += 1
            if args.progress and done[0] % args.progress == 0:
                print('%d/%d' % (done[0], len(tasks)), file=sys.stderr, flush=True)

    start = time.monotonic()
    try:
        with ThreadPoolExecutor(max_workers=args.jobs) as pool:
            list(pool.map(work, tasks))
    finally:
        for w in workers:
            w.stop()
        out.close()
    print('%d problems, %d runs in %.0f s; results in %s' % (len(problems), len(tasks), time.monotonic() - start,
                                                            args.output))
    return 0


# ----------------------------------------------------------------- report

def section(file):
    """The section a test file belongs to: its directory in the suite."""
    return os.path.dirname(file) or file


def grade(r):
    """A, B, or '' for a result that isn't verified."""
    if r['check'] not in ('symbolic', 'numeric'):
        return ''
    try:
        return 'A' if int(r['leaf']) <= 2 * int(r['optimal_leaf']) else 'B'
    except ValueError:
        return 'A'


def summarize(rows):
    s = collections.Counter()
    for r in rows:
        s['problems'] += 1
        if r['status'] == 'result':
            s[r['check'] if r['check'] in ('wrong', 'unknown') else 'verified'] += 1
            s[grade(r)] += 1
        else:
            s[r['status']] += 1
        if r['integrator'] == 'rubi' and r['status'] == 'result' and r['steps'] == r['suite_steps']:
            s['steps'] += 1
    return s


def table(groups, integrators):
    head = ['section', 'problems']
    for i in integrators:
        head += ['%s %s' % (i, c) for c in
                 (['verified', 'A', 'steps'] if i == 'rubi' else ['verified', 'A'])]
        head += ['%s %s' % (i, c) for c in ('wrong', 'unknown', 'unevaluated', 'error', 'timeout')]
    lines = ['| ' + ' | '.join(head) + ' |', '|' + '---|' + '---:|' * (len(head) - 1)]
    for name, rows in groups:
        by = {i: summarize([r for r in rows if r['integrator'] == i]) for i in integrators}
        cells = [name, str(max(s['problems'] for s in by.values()))]
        for i in integrators:
            s = by[i]
            keys = ['verified', 'A', 'steps'] if i == 'rubi' else ['verified', 'A']
            keys += ['wrong', 'unknown', 'unevaluated', 'error', 'timeout']
            cells += [str(s[k] + (s['limit'] if k == 'error' else 0)) for k in keys]
        lines.append('| ' + ' | '.join(cells) + ' |')
    return lines


def report(args):
    rows = read_tsv(args.results)
    integrators = [i for i in INTEGRATORS if any(r['integrator'] == i for r in rows)]
    sections = collections.OrderedDict()
    for r in sorted(rows, key=lambda r: (section(r['file']), r['file'], int(r['index']))):
        sections.setdefault(section(r['file']), []).append(r)
    out = ['# Rubi test harness report', '',
           'From `%s`. Per problem and integrator: *verified* results passed the derivative check (symbolic '
           'or numeric), *A* of them are at most twice the optimal antiderivative\'s LeafCount, *steps* '
           'took as many steps as the suite says Rubi 4.16 did; *wrong* failed the numeric check, '
           '*unknown* could not be checked; *unevaluated* came back with the integral still in it; *error* '
           'includes step limits; *timeout* ran over the time limit.' % os.path.basename(args.results), '',
           '## Total', '']
    out += table([('all', rows)], integrators)
    tops = collections.OrderedDict()
    for name, rs in sections.items():
        tops.setdefault(name.split('/')[0], []).extend(rs)
    out += ['', '## Chapters', '']
    out += table(list(tops.items()), integrators)
    out += ['', '## Sections', '']
    out += table(list(sections.items()), integrators)
    for i in integrators:
        wrong = [r for r in rows if r['integrator'] == i and r['check'] == 'wrong']
        if wrong:
            out += ['', '## Wrong results: %s' % i, '']
            out += ['- `%s` #%s: `%s` → `%s`' % (r['file'], r['index'], r['integrand'], r['result'])
                    for r in wrong]
    text = '\n'.join(out) + '\n'
    if args.output:
        with open(args.output, 'w', encoding='utf-8') as f:
            f.write(text)
    else:
        sys.stdout.write(text)
    return 0


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest='cmd', required=True)
    r = sub.add_parser('run')
    r.add_argument('tsv')
    r.add_argument('--yacas', required=True)
    r.add_argument('--scripts', required=True)
    r.add_argument('--integrator', choices=INTEGRATORS + ('both', 'all'), default='both')
    r.add_argument('--timeout', type=float, default=30)
    r.add_argument('--check-timeout', type=float, default=5)
    r.add_argument('--numeric-timeout', type=float, default=60)
    r.add_argument('--jobs', type=int, default=os.cpu_count() or 1)
    r.add_argument('--match')
    r.add_argument('--limit', type=int)
    r.add_argument('--progress', type=int, default=0, help='print progress every N runs')
    r.add_argument('-o', '--output', required=True)
    p = sub.add_parser('report')
    p.add_argument('results')
    p.add_argument('-o', '--output')
    args = ap.parse_args(argv)
    return run(args) if args.cmd == 'run' else report(args)


if __name__ == '__main__':
    sys.exit(main())
