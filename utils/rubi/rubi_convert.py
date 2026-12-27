#!/usr/bin/env python3
"""Rubi converter: reads the vendored Rubi sources in third_party/rubi.

usage:
  rubi_convert.py stats [ROOT]       parse everything and print statistics
  rubi_convert.py fullform [ROOT]    print every Int definition in FullForm,
                                     one per line, in load order
  rubi_convert.py utilities [ROOT]   the same for the utility functions
  rubi_convert.py tests SUITE OUT [--sample N] [--seed S]
                                     convert the test suite checked out in
                                     SUITE to a TSV file OUT in yacas syntax;
                                     with --sample, about N problems
  rubi_convert.py rules [OUT] [--root ROOT]
                                     write the rules in the engine's format
                                     under OUT (default scripts/rubi.rep)

ROOT defaults to third_party/rubi.
"""

import collections
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

from mparse import Expr, Real, Symbol, fullform      # noqa: E402
import rubi_source as rs                              # noqa: E402

SECTIONS = {
    '1': 'Algebraic functions', '2': 'Exponentials', '3': 'Logarithms',
    '4': 'Trig functions', '5': 'Inverse trig functions',
    '6': 'Hyperbolic functions', '7': 'Inverse hyperbolic functions',
    '8': 'Special functions', '9': 'Miscellaneous',
}

PATTERN = Symbol('Pattern')
BLANK = Symbol('Blank')
OPTIONAL = Symbol('Optional')
POWER = Symbol('Power')


def is_function_pattern(x):
    """F_[...] or F_^u: a pattern variable standing for a function or base."""
    if not isinstance(x, Expr):
        return False
    if isinstance(x.head, Expr) and x.head.head is PATTERN:
        return True
    if x.head is POWER and x.args and isinstance(x.args[0], Expr) and x.args[0].head is PATTERN:
        name = x.args[0].args[0].name
        return name[:1].isupper()
    return False


def stats(root):
    rules, others, wrapped = rs.read_rules(root)
    sec = collections.Counter(r.file[0] for r in rules)
    files = len(set(r.file for r in rules))
    var = collections.Counter()
    feat = collections.Counter()
    notes = []
    for r in rules:
        v = r.lhs.args[-1] if r.lhs.args else None
        var[fullform(v)] += 1
        body, conds = rs.strip_condition(r.rhs)
        feat['condition'] += bool(conds)
        feat['optional'] += rs.contains(r.lhs, rs.has_head('Optional'))
        feat['function pattern'] += rs.contains(r.lhs, is_function_pattern)
        feat['With'] += isinstance(body, Expr) and body.head is Symbol('With')
        feat['Module'] += isinstance(body, Expr) and body.head is Symbol('Module')
        feat['Star'] += rs.contains(r.rhs, rs.has_head('Star'))
        feat['Dist'] += rs.contains(r.rhs, rs.has_head('Dist'))
        for x in rs.walk(r.rhs):
            if isinstance(x, Expr) and x.head in (Symbol('EqQ'), Symbol('NeQ')) and len(x.args) != 2:
                notes.append('%s:%d: %s with %d argument(s): %s'
                             % (r.file, r.line, x.head.name, len(x.args), fullform(x)))
        if any(isinstance(x, Real) for x in rs.walk(r.lhs)):
            notes.append('%s:%d: real number in left-hand side: %s'
                         % (r.file, r.line, ', '.join(repr(x) for x in rs.walk(r.lhs) if isinstance(x, Real))))
        for x in rs.walk(r.rhs):
            if isinstance(x, Expr) and x.head is Symbol('Star') and len(x.args) != 2:
                notes.append('%s:%d: Star with %d arguments' % (r.file, r.line, len(x.args)))
    print('Rule files: %d' % files)
    print('Int definitions: %d (%d had a ShowStep variant)' % (len(rules), wrapped))
    print('Other definitions in rule files: %d (%s)' % (len(others), ', '.join(
        sorted(set(rs.defined_symbol(d.expr.args[0]).name for d in others)))))
    for k in sorted(sec):
        print('  %s %-30s %5d' % (k, SECTIONS.get(k, '?'), sec[k]))
    print('Integration variable pattern:')
    for k, n in var.most_common():
        print('  %-40s %5d' % (k, n))
    print('Rules with:')
    for k in ('condition', 'optional', 'function pattern', 'With', 'Module', 'Star', 'Dist'):
        print('  %-20s %5d' % (k, feat[k]))

    utils = rs.read_utilities(root)
    kinds = collections.Counter()
    defined = set()
    for _, e in utils:
        if isinstance(e, Expr) and e.head in (rs.SET_DELAYED, rs.SET):
            lhs = e.args[0]
            if isinstance(lhs, Expr) and lhs.head is Symbol('MessageName'):
                kinds['message'] += 1
                continue
            kinds['definition'] += 1
            s = rs.defined_symbol(lhs)
            if s:
                defined.add(s.name)
        else:
            kinds[e.head.name if isinstance(e, Expr) and isinstance(e.head, Symbol) else 'other'] += 1
    print('Utility functions: %d statements, %d definitions of %d symbols, %d messages'
          % (len(utils), kinds.pop('definition', 0), len(defined), kinds.pop('message', 0)))
    if kinds:
        print('  other statements: ' + ', '.join('%s %d' % kv for kv in sorted(kinds.items())))
    if notes:
        print('Notes:')
        for n in notes:
            print('  ' + n)


def write_rules(argv):
    import argparse
    import rubi_rules
    ap = argparse.ArgumentParser(prog='rubi_convert.py rules')
    ap.add_argument('out', nargs='?', default=os.path.join(REPO, 'scripts', 'rubi.rep'))
    ap.add_argument('--root', default=rs.DEFAULT_ROOT)
    a = ap.parse_args(argv)
    files, count = rubi_rules.write(a.out, a.root)
    print('%d rules in %d files written to %s' % (count, files, a.out))


def tests(argv):
    import argparse
    import rubi_tests as rt
    ap = argparse.ArgumentParser(prog='rubi_convert.py tests')
    ap.add_argument('suite')
    ap.add_argument('out')
    ap.add_argument('--sample', type=int)
    ap.add_argument('--seed', type=int, default=1)
    a = ap.parse_args(argv)
    commit = rt.suite_commit(a.suite)
    if commit != rt.PINNED_COMMIT:
        print('warning: suite is at %s, not the pinned %s' % (commit, rt.PINNED_COMMIT), file=sys.stderr)
    try:
        problems = rt.read_suite(a.suite)
        chosen = rt.sample(problems, a.sample, a.seed) if a.sample else problems
        rows = [rt.to_row(p) for p in chosen]
    except rt.SuiteError as exc:
        sys.exit('error: %s' % exc)
    rt.write_tsv(rows, a.out)
    print('%d of %d problems from %d files written to %s'
          % (len(rows), len(problems), len(set(p.file for p in problems)), a.out))


def main(argv):
    if len(argv) >= 2 and argv[1] == 'tests':
        return tests(argv[2:])
    if len(argv) >= 2 and argv[1] == 'rules':
        return write_rules(argv[2:])
    if len(argv) < 2 or argv[1] not in ('stats', 'fullform', 'utilities'):
        sys.exit(__doc__)
    root = argv[2] if len(argv) > 2 else rs.DEFAULT_ROOT
    try:
        if argv[1] == 'stats':
            stats(root)
        elif argv[1] == 'fullform':
            rules, _, _ = rs.read_rules(root)
            for r in rules:
                print(fullform(Expr(rs.SET_DELAYED, r.lhs, r.rhs)))
        else:
            for _, e in rs.read_utilities(root):
                print(fullform(e))
    except rs.SourceError as exc:
        sys.exit('error: %s' % exc)
    except BrokenPipeError:                 # e.g. piped into head
        os.dup2(os.open(os.devnull, os.O_WRONLY), sys.stdout.fileno())
        sys.exit(1)


if __name__ == '__main__':
    main(sys.argv)
