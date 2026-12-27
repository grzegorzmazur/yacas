#!/usr/bin/env python3
"""Check the Rubi engine's canonical evaluator (RubiCanonical, issue #429)
on the expressions of a converted Rubi test suite.

usage: check_canonical.py TSV --yacas BIN --scripts DIR
                          [--columns integrand,optimal] [--evaluate]
                          [--show N] [--range LOW,HIGH] [--timeout SECONDS]
                          [--jobs N]

TSV is the output of `rubi_convert.py tests` (e.g. tests/rubi/sample.tsv),
BIN a yacas built with the engine, DIR its scripts directory. For every
expression e, as parsed, with r = ToRubiForm(e) and c = RubiCanonical(r):
  - c is a fixed point: RubiCanonical(c) = c;
  - the order of the terms of every sum in r, and of the factors of every
    product (numbers and denominators left out), agrees with RubiOrder
    after each term or factor is made canonical. The expressions were
    printed by Mathematica, mostly from evaluated results, so this measures
    how close RubiOrder is to Mathematica's order; it is reported, and the
    first N disagreements are shown, but it does not fail the check.

With --evaluate it also checks that e and FromRubiForm(c) evaluate to the
same number at a random point (where yacas gives numbers for both), in
batches like check_rubiform.py. The variables get values from --range;
negative values test the rules for powers on their branch cuts.
"""

import argparse
import collections
import concurrent.futures
import csv
import os
import random
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from check_rubiform import COLUMNS, parse_number, run_yacas, variables  # noqa: E402

# yacas helpers; names start with Rubi' so they do not clash with the
# symbols of the expressions
PRELUDE = r"""
Function("Rubi'Show", {Rubi'x})
[
  Local(Rubi's);
  Rubi's := ToString() Write(Rubi'x);
  While(Length(Rubi's) > 0 And StringMid'Get(1, 1, Rubi's) = " ") Rubi's := StringMid'Get(2, Length(Rubi's) - 1, Rubi's);
  Rubi's;
];

// consecutive elements out of order: Rubi'k is the expression's number.
// Elements only ever pass through variables, so they are not evaluated
// (yacas would turn Csc(x) into 1/Sin(x))
Function("Rubi'CheckList", {Rubi'k, Rubi'kind, Rubi'l})
[
  Local(Rubi'c, Rubi'i, Rubi't);
  Rubi'c := {};
  ForEach(Rubi't, Rubi'l) Rubi'c := Append(Rubi'c, RubiCanonical(Rubi't));
  For(Rubi'i := 1, Rubi'i < Length(Rubi'c), Rubi'i++)
  [
    If(RubiOrder(Rubi'c[Rubi'i], Rubi'c[Rubi'i + 1]) < 0,
      WriteString(ConcatStrings(ToString() Write(Rubi'k), " ", Rubi'kind, " ok\n")),
      WriteString(ConcatStrings(ToString() Write(Rubi'k), " ", Rubi'kind, " bad ",
        Rubi'Show(Rubi'c[Rubi'i]), " | ", Rubi'Show(Rubi'c[Rubi'i + 1]), "\n")));
  ];
];

// a factor that Mathematica prints in a numerator: not a number, no
// negative numeric exponent
Function("Rubi'IsNumerator", {Rubi'f})
  Not(IsNumber(Rubi'f) Or Type(Rubi'f) = "Rational" Or Type(Rubi'f) = "Complex"
      Or (Type(Rubi'f) = "Power" And (IsNumber(Rubi'f[2]) Or Type(Rubi'f[2]) = "Rational")
          And RubiOrder(Rubi'f[2], 0) < 0));

Function("Rubi'Walk", {Rubi'k, Rubi'x})
[
  If(Not(IsAtom(Rubi'x)),
  [
    Local(Rubi'h, Rubi'a, Rubi'n, Rubi'y);
    Rubi'h := Type(Rubi'x);
    Rubi'a := Tail(Listify(Rubi'x));
    If(Rubi'h = "Plus", Rubi'CheckList(Rubi'k, "plus", Rubi'a));
    If(Rubi'h = "Times",
    [
      Rubi'n := {};
      ForEach(Rubi'y, Rubi'a) If(Rubi'IsNumerator(Rubi'y), Rubi'n := Append(Rubi'n, Rubi'y));
      Rubi'CheckList(Rubi'k, "times", Rubi'n);
    ]);
    ForEach(Rubi'y, Rubi'a) Rubi'Walk(Rubi'k, Rubi'y);
  ]);
];
"""


def structural_check(k, text):
    return ('TrapError([Rubi\'r := ToRubiForm(FromString("%s;") Read());'
            ' Rubi\'c := RubiCanonical(Rubi\'r);'
            ' WriteString(ConcatStrings("%d fixed ", ToString() Write(Equals(RubiCanonical(Rubi\'c), Rubi\'c)), "\\n"));'
            ' Rubi\'Walk(%d, Rubi\'r);],'
            ' WriteString("%d fixed error\\n"));\n' % (text, k, k, k))


def evaluated_check(k, text, values):
    subst = ''.join(' Rubi\'t := Subst(%s, %s) Rubi\'t;' % (v, x) for v, x in values)
    value = lambda x: '[Rubi\'t := %s;%s N(Eval(Rubi\'t), 20);]' % (x, subst)
    return ('TrapError([Rubi\'e := FromString("%s;") Read();'
            ' Rubi\'b := FromRubiForm(RubiCanonical(ToRubiForm(Rubi\'e)));'
            ' TrapError(WriteString(ConcatStrings("%d original ", ToString() Write(%s), "\\n")), True);'
            ' TrapError(WriteString(ConcatStrings("%d canonical ", ToString() Write(%s), "\\n")), True);],'
            ' True);\n' % (text, k, value("Rubi'e"), k, value("Rubi'b")))


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('tsv')
    ap.add_argument('--yacas', required=True)
    ap.add_argument('--scripts', required=True)
    ap.add_argument('--columns', default='integrand,optimal')
    ap.add_argument('--evaluate', action='store_true')
    ap.add_argument('--show', type=int, default=20, help='order disagreements to show')
    ap.add_argument('--timeout', type=float, default=20, help='seconds for one expression')
    ap.add_argument('--jobs', type=int, default=2)
    ap.add_argument('--seed', type=int, default=11)
    ap.add_argument('--range', default='0.2,0.95', help='interval of the random values, LOW,HIGH')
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

    out = run_yacas(a, PRELUDE + ''.join(structural_check(k, it[3]) for k, it in enumerate(items)))
    if out is None:
        sys.exit('yacas stopped early in the structural checks')
    fixed = {}
    order = collections.Counter()
    shown = collections.Counter()
    bad_pairs = collections.Counter()
    for line in out.splitlines():
        m = re.match(r'(\d+) fixed (.*)$', line)
        if m:
            fixed[int(m.group(1))] = m.group(2).strip()
            continue
        m = re.match(r'(\d+) (plus|times) (ok|bad)(?: (.*))?$', line)
        if m:
            k, kind, verdict = int(m.group(1)), m.group(2), m.group(3)
            order[(kind, verdict)] += 1
            if verdict == 'bad':
                bad_pairs[m.group(4)] += 1
                if shown[kind] < a.show:
                    shown[kind] += 1
                    f, i, col, _ = items[k]
                    print('%s order differs: %s  (%s #%s %s)' % (kind, m.group(4), f, i, col))

    failures = 0
    for k, (f, i, col, text) in enumerate(items):
        if fixed.get(k) != 'True':
            failures += 1
            print('not a fixed point (%s): %s #%s %s: %s' % (fixed.get(k), f, i, col, text))
    print('%d expressions: %d canonical forms are not fixed points' % (len(items), failures))
    for kind in ('plus', 'times'):
        ok, bad = order[(kind, 'ok')], order[(kind, 'bad')]
        print('%s: %d neighbouring pairs, %d (%.2f%%) in RubiOrder'
              % (kind, ok + bad, ok, 100.0 * ok / max(1, ok + bad)))
    if not a.evaluate:
        sys.exit(1 if failures else 0)

    rng = random.Random(a.seed)
    low, high = (float(x) for x in a.range.split(','))
    prog = []
    for k, (_, _, _, text) in enumerate(items):
        values = [(v, round(rng.uniform(low, high), 3)) for v in variables(text)]
        prog.append(evaluated_check(k, text, values))

    def run(ks):
        return ks, run_yacas(a, ''.join(prog[k] for k in ks), a.timeout * len(ks) ** 0.5)

    got = {}

    def collect(text):
        for line in text.splitlines():
            m = re.match(r'(\d+) (original|canonical) (.*)$', line)
            if m:
                got[(int(m.group(1)), m.group(2))] = m.group(3).strip()

    timeouts = []
    batches = [list(range(i, min(i + 25, len(items)))) for i in range(0, len(items), 25)]
    with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
        retry = []
        for ks, text in pool.map(run, batches):
            if text is None:
                retry += ks
            else:
                collect(text)
        for ks, text in pool.map(run, [[k] for k in retry]):
            if text is None:
                timeouts += ks
            else:
                collect(text)

    compared = differ = 0
    for k, (f, i, col, text) in enumerate(items):
        if k in timeouts:
            print('timed out: %s #%s %s: %.100s' % (f, i, col, text))
            continue
        x, y = parse_number(got.get((k, 'original'), '')), parse_number(got.get((k, 'canonical'), ''))
        if x is not None and y is not None:
            compared += 1
            if abs(x - y) > 1e-8 * max(1, abs(x)):
                differ += 1
                print('values differ (%s vs %s): %s #%s %s: %s' % (x, y, f, i, col, text))
    print('%d expressions: %d timed out, %d compared numerically, %d differ'
          % (len(items), len(timeouts), compared, differ))
    sys.exit(1 if failures or differ else 0)


if __name__ == '__main__':
    main()
