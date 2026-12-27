#!/usr/bin/env python3
"""Round-trip the expressions of a converted Rubi test suite through the
engine form (ToRubiForm/FromRubiForm, issue #428).

usage: check_rubiform.py TSV --yacas BIN --scripts DIR
                         [--columns integrand,optimal] [--evaluate]
                         [--timeout SECONDS] [--jobs N]

TSV is the output of `rubi_convert.py tests` (e.g. tests/rubi/sample.tsv),
BIN a yacas built with the engine, DIR its scripts directory. For every
expression e, as parsed, it checks that ToRubiForm(FromRubiForm(r)) = r for
r = ToRubiForm(e). This needs no evaluation and takes seconds.

With --evaluate it also checks, for each e:
  - that FromRubiForm(ToRubiForm(e)) and e evaluate to the same number at a
    random point (where yacas gives numbers for both);
  - the same round trip for e as yacas evaluates it.
That pass evaluates with yacas, which can be slow, so expressions run in
batches of 25 with a time limit; a batch that runs out of time is rerun one
expression at a time, and expressions that still run out of time are listed.
"""

import argparse
import concurrent.futures
import csv
import os
import random
import re
import subprocess
import sys
import tempfile

COLUMNS = {'integrand': 4, 'optimal': 5, 'alternative': 6}
IDENT = re.compile(r'[A-Za-z][A-Za-z0-9]*')
NOT_VARIABLES = {'Pi', 'I', 'EulerGamma', 'Infinity'}


def variables(text):
    """Identifiers that are not function names or constants."""
    out = []
    for m in IDENT.finditer(text):
        name, rest = m.group(0), text[m.end():].lstrip()
        if name in NOT_VARIABLES or rest.startswith('('):
            continue
        if name not in out:
            out.append(name)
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


def run_yacas(a, program, timeout=None):
    """yacas's standard output, or None if it ran out of time or stopped early."""
    with tempfile.NamedTemporaryFile('w', suffix='.ys', delete=False) as f:
        f.write(program + 'WriteString("DONE\\n");\n')
        path = f.name
    try:
        p = subprocess.run([a.yacas, '--rootdir', a.scripts, '-pc', path],
                           capture_output=True, text=True, timeout=timeout)
    except subprocess.TimeoutExpired:
        return None
    finally:
        os.unlink(path)
    return p.stdout if 'DONE' in p.stdout else None


def collect(out, got):
    for line in out.splitlines():
        m = re.match(r'(\d+) (parsed|evaluated|original|back) (.*)$', line)
        if m:
            got[(int(m.group(1)), m.group(2))] = m.group(3).strip()


# the yacas variables these programs use must not clash with the
# expressions' symbols (a, b, ..., e, ..., r, s, t): Eval or Subst would
# pick up their values
def parsed_check(k, text):
    return ('TrapError([Rubi\'r := ToRubiForm(FromString("%s;") Read());'
            ' WriteString(ConcatStrings("%d parsed ", ToString() Write('
            'Equals(ToRubiForm(FromRubiForm(Rubi\'r)), Rubi\'r)), "\\n"));],'
            ' WriteString("%d parsed error\\n"));\n' % (text, k, k))


def evaluated_check(k, text, values):
    # numbers go into the unevaluated tree (Subst on a variable's value does
    # not evaluate it), so yacas only does numeric work
    subst = ''.join(' Rubi\'t := Subst(%s, %s) Rubi\'t;' % (v, x) for v, x in values)
    value = lambda x: '[Rubi\'t := %s;%s N(Eval(Rubi\'t), 20);]' % (x, subst)
    return ('TrapError([Rubi\'e := FromString("%s;") Read(); Rubi\'b := FromRubiForm(ToRubiForm(Rubi\'e));'
            ' TrapError(WriteString(ConcatStrings("%d original ", ToString() Write(%s), "\\n")), True);'
            ' TrapError(WriteString(ConcatStrings("%d back ", ToString() Write(%s), "\\n")), True);'
            ' TrapError([Rubi\'s := ToRubiForm(Eval(Rubi\'e));'
            ' WriteString(ConcatStrings("%d evaluated ", ToString() Write('
            'Equals(ToRubiForm(FromRubiForm(Rubi\'s)), Rubi\'s)), "\\n"));],'
            ' WriteString("%d evaluated error\\n"));],'
            ' WriteString("%d evaluated error\\n"));\n'
            % (text, k, value("Rubi'e"), k, value("Rubi'b"), k, k, k))


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('tsv')
    ap.add_argument('--yacas', required=True)
    ap.add_argument('--scripts', required=True)
    ap.add_argument('--columns', default='integrand')
    ap.add_argument('--evaluate', action='store_true')
    ap.add_argument('--timeout', type=float, default=20, help='seconds for one expression')
    ap.add_argument('--jobs', type=int, default=2)
    ap.add_argument('--seed', type=int, default=11)
    a = ap.parse_args()

    with open(a.tsv, encoding='utf-8', newline='') as f:
        rows = list(csv.reader(f, delimiter='\t', quoting=csv.QUOTE_NONE))[1:]
    items = []
    for r in rows:
        for col in a.columns.split(','):
            if r[COLUMNS[col]]:
                items.append((r[0], r[1], col, r[COLUMNS[col]]))
    for _, _, _, text in items:
        if '"' in text or '\\' in text:
            sys.exit('quote or backslash in an expression')

    got = {}
    out = run_yacas(a, ''.join(parsed_check(k, it[3]) for k, it in enumerate(items)))
    if out is None:
        sys.exit('yacas stopped early in the round trip of the parsed expressions')
    collect(out, got)
    failures = 0
    for k, (f, i, col, text) in enumerate(items):
        if got.get((k, 'parsed')) != 'True':
            failures += 1
            print('round trip fails (%s): %s #%s %s: %s' % (got.get((k, 'parsed')), f, i, col, text))
    print('%d expressions as parsed: %d round trips fail' % (len(items), failures))
    if not a.evaluate:
        sys.exit(1 if failures else 0)

    rng = random.Random(a.seed)
    prog = []
    for k, (_, _, _, text) in enumerate(items):
        values = [(v, round(rng.uniform(0.2, 0.95), 3)) for v in variables(text)]
        prog.append(evaluated_check(k, text, values))

    def run(ks):
        return ks, run_yacas(a, ''.join(prog[k] for k in ks), a.timeout * len(ks) ** 0.5)

    timeouts = []
    batches = [list(range(i, min(i + 25, len(items)))) for i in range(0, len(items), 25)]
    with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
        retry = []
        for ks, out in pool.map(run, batches):
            if out is None:
                retry += ks
            else:
                collect(out, got)
        for ks, out in pool.map(run, [[k] for k in retry]):
            if out is None:
                timeouts += ks
            else:
                collect(out, got)

    bad = errors = compared = differ = 0
    for k, (f, i, col, text) in enumerate(items):
        if k in timeouts:
            print('timed out: %s #%s %s: %.100s' % (f, i, col, text))
            continue
        v = got.get((k, 'evaluated'))
        if v == 'error':
            errors += 1
            print('yacas could not evaluate: %s #%s %s: %.100s' % (f, i, col, text))
        elif v != 'True':
            bad += 1
            print('evaluated round trip fails (%s): %s #%s %s: %s' % (v, f, i, col, text))
        x, y = parse_number(got.get((k, 'original'), '')), parse_number(got.get((k, 'back'), ''))
        if x is not None and y is not None:
            compared += 1
            if abs(x - y) > 1e-8 * max(1, abs(x)):
                differ += 1
                print('values differ (%s vs %s): %s #%s %s: %s' % (x, y, f, i, col, text))
    print('%d expressions as evaluated: %d round trips fail, %d could not be evaluated, %d timed out; '
          '%d compared numerically, %d differ' % (len(items), bad, errors, len(timeouts), compared, differ))
    sys.exit(1 if failures or bad or differ else 0)


if __name__ == '__main__':
    main()
