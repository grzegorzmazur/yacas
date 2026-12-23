"""Compare the order in which Mathematica tries Rubi's rules with the load
order the engine follows (#424).

    python3 downvalue_order.py ORDER [--root RUBI]

ORDER is the output of dump_downvalues.wls: the load index of each rule in
the order Mathematica tries them. Prints the rules Mathematica tries before
rules loaded earlier, each with the first such rule it overtakes, and how
many rules keep their place.
"""

import argparse
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import rubi_source as rs  # noqa: E402


def read_order(path):
    """The load indices, in the order Mathematica tries the rules."""
    with open(path, encoding='ascii') as f:
        order = [int(line) for line in f if line.strip()]
    if sorted(order) != list(range(len(order))):
        raise ValueError('%s is not a permutation of 0 .. %d' % (path, len(order) - 1))
    return order


def overtakes(order):
    """[(rule, earliest rule it is tried before), ...] in the order tried,
    for each rule tried before a rule loaded earlier."""
    # the earliest loaded rule among those tried after each position
    after = [None] * len(order)
    low = None
    for p in range(len(order) - 1, -1, -1):
        after[p] = low
        low = order[p] if low is None else min(low, order[p])
    return [(r, after[p]) for p, r in enumerate(order) if after[p] is not None and after[p] < r]


def name(rule):
    return '%s:%d' % (os.path.basename(rule.file), rule.line)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('order')
    ap.add_argument('--root', default=rs.DEFAULT_ROOT)
    args = ap.parse_args(argv)
    rules, _, _ = rs.read_rules(args.root)
    order = read_order(args.order)
    if len(order) != len(rules):
        print('%s has %d rules, the rule files %d' % (args.order, len(order), len(rules)), file=sys.stderr)
        return 1
    moved = overtakes(order)
    print('%d rules, %d tried before rules loaded earlier' % (len(order), len(moved)))
    for r, first in moved:
        print('%s before %s' % (name(rules[r]), name(rules[first])))
    return 0


if __name__ == '__main__':
    sys.exit(main())
