"""Convert Rubi's integration test suite to yacas syntax.

The suite is https://github.com/RuleBasedIntegration/MathematicaSyntaxTestSuite
(MIT). Each problem is {integrand, x, steps, optimal} or, in 872 cases,
{integrand, x, steps, optimal, alternative}. Its step counts were produced
by Rubi 4.16 (2018).

Output is a tab-separated file with a header row and these columns:
  file         test file, relative to the suite root, without .m
  index        position of the problem in that file, from 1
  var          integration variable
  steps        Rubi's step count
  integrand    yacas syntax
  optimal      yacas syntax
  alternative  yacas syntax, or empty
"""

import os
import random
import subprocess
from collections import namedtuple

from mparse import Expr, Real, Symbol, parse_statements
from yacas_print import to_yacas

PINNED_COMMIT = '32b79cedb8a5a80e82e6db9f67e9cdf88cf11217'
UPSTREAM = 'https://github.com/RuleBasedIntegration/MathematicaSyntaxTestSuite'

# Some optimal antiderivatives depend on the Mathematica version, as
# If[$VersionNumber >= 8, new, old]; take the branch for this version.
VERSION = 13

COLUMNS = ('file', 'index', 'var', 'steps', 'integrand', 'optimal', 'alternative')

Problem = namedtuple('Problem', 'file index line integrand var steps optimal alternative')

_IF, _VERSION = Symbol('If'), Symbol('$VersionNumber')
_COMPARE = {
    'Less': lambda a, b: a < b, 'LessEqual': lambda a, b: a <= b,
    'Greater': lambda a, b: a > b, 'GreaterEqual': lambda a, b: a >= b,
}


class SuiteError(Exception):
    pass


def suite_files(root):
    files = []
    for d, dirs, fs in os.walk(root):
        dirs[:] = [x for x in dirs if not x.startswith('.')]
        files += [os.path.relpath(os.path.join(d, f), root) for f in fs if f.endswith('.m')]
    return sorted(files)


def suite_commit(root):
    try:
        return subprocess.run(['git', '-C', root, 'rev-parse', 'HEAD'], capture_output=True,
                              text=True, check=True).stdout.strip()
    except (OSError, subprocess.CalledProcessError):
        return None


def resolve_version(e):
    """Replace If[$VersionNumber <op> k, a, b] by the branch VERSION takes."""
    if not isinstance(e, Expr):
        return e
    if e.head is _IF and len(e.args) == 3:
        c = e.args[0]
        if (isinstance(c, Expr) and isinstance(c.head, Symbol) and c.head.name in _COMPARE
                and len(c.args) == 2 and c.args[0] is _VERSION and isinstance(c.args[1], (int, Real))):
            k = c.args[1] if isinstance(c.args[1], int) else float(c.args[1].text)
            return resolve_version(e.args[1] if _COMPARE[c.head.name](VERSION, k) else e.args[2])
        raise SuiteError('unsupported If condition: %r' % (c,))
    return Expr(resolve_version(e.head), *(resolve_version(a) for a in e.args))


def read_suite(root):
    """All problems, file by file in sorted order."""
    out = []
    for f in suite_files(root):
        with open(os.path.join(root, f), encoding='utf-8') as fh:
            text = fh.read()
        try:
            stmts = parse_statements(text)
        except Exception as exc:
            raise SuiteError('%s: %s' % (f, exc)) from exc
        for i, (line, e) in enumerate(stmts, 1):
            if not (isinstance(e, Expr) and e.head is Symbol('List') and len(e.args) in (4, 5)):
                raise SuiteError('%s:%d: not a test problem' % (f, line))
            args = [resolve_version(a) for a in e.args]
            if not isinstance(args[2], int):
                raise SuiteError('%s:%d: step count is not an integer' % (f, line))
            out.append(Problem(f[:-2], i, line, args[0], args[1], args[2], args[3],
                               args[4] if len(args) == 5 else None))
    return out


def to_row(p):
    """The output columns for a problem, as strings."""
    cells = [p.file, str(p.index), to_yacas(p.var), str(p.steps), to_yacas(p.integrand, p.var),
             to_yacas(p.optimal, p.var), '' if p.alternative is None else to_yacas(p.alternative, p.var)]
    for c in cells:
        if '\t' in c or '\n' in c:
            raise SuiteError('%s #%d: tab or newline in output' % (p.file, p.index))
    return cells


def sample(problems, n, seed=1):
    """About n problems, from every file in proportion to its size (at least
    one each), in suite order. Deterministic for a given seed."""
    by_file = {}
    for p in problems:
        by_file.setdefault(p.file, []).append(p)
    total = len(problems)
    quota = {f: n * len(ps) / total for f, ps in by_file.items()}
    take = {f: max(1, int(q)) for f, q in quota.items()}
    rest = n - sum(take.values())
    for f in sorted(quota, key=lambda f: (int(quota[f]) - quota[f], f))[:max(0, rest)]:
        take[f] += 1
    rng = random.Random(seed)
    chosen = []
    for f in sorted(by_file):
        ps = by_file[f]
        chosen += sorted(rng.sample(ps, min(take[f], len(ps))), key=lambda p: p.index)
    return chosen


def write_tsv(rows, path):
    with open(path, 'w', encoding='utf-8', newline='\n') as f:
        f.write('\t'.join(COLUMNS) + '\n')
        for r in rows:
            f.write('\t'.join(r) + '\n')
