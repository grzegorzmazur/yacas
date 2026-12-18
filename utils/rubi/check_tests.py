#!/usr/bin/env python3
"""Check a converted test suite (TSV from `rubi_convert.py tests`) with yacas.

usage:
  check_tests.py syntax TSV --yacas BIN --scripts DIR
      every integrand, optimal and alternative must parse in yacas, with
      nothing left over
  check_tests.py numeric TSV SUITE --yacas BIN --scripts DIR
      evaluate the original Mathematica expressions (from the suite checked
      out in SUITE) and the yacas text at the same random point, and compare;
      only expressions built from elementary functions are compared

BIN is the yacas executable, DIR its scripts directory.
"""

import argparse
import cmath
import csv
import math
import os
import random
import re
import subprocess
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

from mparse import Expr, Real, Symbol      # noqa: E402

EXPR_COLUMNS = (4, 5, 6)                   # integrand, optimal, alternative


def read_tsv(path):
    with open(path, encoding='utf-8', newline='') as f:
        rows = list(csv.reader(f, delimiter='\t', quoting=csv.QUOTE_NONE))
    return rows[1:]


def run_yacas(program, args):
    with tempfile.NamedTemporaryFile('w', suffix='.ys', delete=False) as f:
        f.write(program)
        f.write('WriteString("DONE\\n");\n')
        path = f.name
    try:
        p = subprocess.run([args.yacas, '--rootdir', args.scripts, '-pc', path],
                           capture_output=True, text=True)
    finally:
        os.unlink(path)
    out = p.stdout + p.stderr
    if 'DONE' not in out:
        sys.exit('yacas stopped early:\n' + out[-2000:])
    return out


def syntax(args):
    rows = read_tsv(args.tsv)
    lines, n = [], 0
    for i, r in enumerate(rows):
        for c in EXPR_COLUMNS:
            e = r[c]
            if not e:
                continue
            if '"' in e or '\\' in e:
                sys.exit('row %d: quote or backslash in expression' % (i + 1))
            n += 1
            lines.append('TrapError(FromString("%s;") [Read(); If(Not(Equals(Read(), EndOfFile)), '
                         'WriteString("TRAILING %d %d\\n"));], WriteString("ERROR %d %d\\n"));\n'
                         % (e, i, c, i, c))
    out = run_yacas(''.join(lines), args)
    errors = [ln.split() for ln in out.splitlines() if ln.startswith(('ERROR ', 'TRAILING '))]
    for kind, i, c in errors:
        r = rows[int(i)]
        print('%s %s #%s column %s: %s' % (kind.lower(), r[0], r[1], c, r[int(c)]))
    print('%d expressions, %d not parsed' % (n, len(errors)))
    return 1 if errors else 0


# ------------------------------------------------------------- numeric check

class Skip(Exception):
    pass


CONSTANTS = {'Pi': math.pi, 'E': math.e, 'I': 1j, 'EulerGamma': 0.5772156649015329}
FUNCTIONS = {
    'Sqrt': cmath.sqrt, 'Exp': cmath.exp,
    'Sin': cmath.sin, 'Cos': cmath.cos, 'Tan': cmath.tan,
    'Cot': lambda z: 1 / cmath.tan(z), 'Sec': lambda z: 1 / cmath.cos(z),
    'Csc': lambda z: 1 / cmath.sin(z),
    'Sinh': cmath.sinh, 'Cosh': cmath.cosh, 'Tanh': cmath.tanh,
    'Coth': lambda z: 1 / cmath.tanh(z), 'Sech': lambda z: 1 / cmath.cosh(z),
    'Csch': lambda z: 1 / cmath.sinh(z),
    'ArcSin': cmath.asin, 'ArcCos': cmath.acos, 'ArcTan': cmath.atan,
    'ArcSinh': cmath.asinh, 'ArcTanh': cmath.atanh,
}


def _unsigned(z):
    # no signed zeros, so that branch cuts are taken as for exact numbers
    return complex(z.real + 0.0, z.imag + 0.0)


def evaluate(e, env):
    """Numeric value of a Mathematica tree (principal branches)."""
    if isinstance(e, int):
        return complex(e)
    if isinstance(e, Real):
        return complex(float(e.text))
    if isinstance(e, Symbol):
        return complex(CONSTANTS[e.name]) if e.name in CONSTANTS else env[e.name]
    if not (isinstance(e, Expr) and isinstance(e.head, Symbol)):
        raise Skip()
    h = e.head.name
    a = [_unsigned(evaluate(x, env)) for x in e.args]
    if h == 'Plus':
        return sum(a)
    if h == 'Times':
        r = 1
        for x in a:
            r *= x
        return r
    if h == 'Power' and len(a) == 2:
        b, p = a
        if p.imag == 0 and p.real == int(p.real) and abs(p.real) < 50:
            return b ** int(p.real)
        return cmath.exp(p * cmath.log(b))
    if h == 'Log':
        return cmath.log(a[0]) if len(a) == 1 else cmath.log(a[1]) / cmath.log(a[0])
    if h in FUNCTIONS and len(a) == 1:
        return FUNCTIONS[h](a[0])
    raise Skip()


def variables(e, out):
    if isinstance(e, Symbol) and e.name not in CONSTANTS:
        out.add(e.name)
    elif isinstance(e, Expr):
        for x in e.args:
            variables(x, out)
    return out


def parse_number(s):
    s = s.strip()
    m = re.fullmatch(r'Complex\(([-0-9.eE]+),([-0-9.eE]+)\)', s)
    if m:
        return complex(float(m.group(1)), float(m.group(2)))
    try:
        return complex(float(s))
    except ValueError:
        return None


def numeric(args):
    import rubi_tests as rt
    problems = {(p.file, p.index): p for p in rt.read_suite(args.suite)}
    rng = random.Random(args.seed)
    items = []
    for r in read_tsv(args.tsv):
        p = problems[(r[0], int(r[1]))]
        for tree, text, col in ((p.integrand, r[4], 'integrand'), (p.optimal, r[5], 'optimal')):
            env = {n: complex(round(rng.uniform(0.2, 0.95), 3)) for n in sorted(variables(tree, set()))}
            try:
                val = evaluate(tree, env)
            except (Skip, ZeroDivisionError, ValueError, OverflowError, KeyError):
                continue
            if cmath.isfinite(val) and abs(val) < 1e12:
                items.append((r[0], r[1], col, text, env, val))
    lines = []
    for k, (_, _, _, text, env, _) in enumerate(items):
        where = ', '.join('%s==%s' % (n, v.real) for n, v in env.items())
        e = '(%s) Where {%s}' % (text, where) if env else '(%s)' % text
        lines.append('TrapError(WriteString(ToString() Write(%d, N(%s, 20))), WriteString("%d failed"));'
                     'WriteString("\\n");\n' % (k, e, k))
    out = run_yacas(''.join(lines), args)
    got = {}
    for ln in out.splitlines():
        m = re.match(r'(\d+)(.*)$', ln)
        if m:
            got[int(m.group(1))] = parse_number(m.group(2))
    bad = unknown = 0
    for k, (f, i, col, text, env, val) in enumerate(items):
        y = got.get(k)
        if y is None:
            unknown += 1
        elif abs(y - val) > 1e-7 * max(1, abs(val)):
            bad += 1
            print('differs: %s #%s %s: expected %s, yacas %s: %s' % (f, i, col, val, y, text))
    print('%d expressions compared, %d differ, %d not numeric in yacas' % (len(items), bad, unknown))
    return 1 if bad or unknown else 0


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest='cmd', required=True)
    s = sub.add_parser('syntax')
    s.add_argument('tsv')
    n = sub.add_parser('numeric')
    n.add_argument('tsv')
    n.add_argument('suite')
    n.add_argument('--seed', type=int, default=7)
    for p in (s, n):
        p.add_argument('--yacas', required=True)
        p.add_argument('--scripts', required=True)
    args = ap.parse_args()
    sys.exit(syntax(args) if args.cmd == 'syntax' else numeric(args))


if __name__ == '__main__':
    main()
