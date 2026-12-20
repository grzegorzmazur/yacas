"""Parses the vendored Rubi (third_party/rubi). Run: python3 -m unittest discover -s utils/rubi"""

import collections
import os
import unittest

import rubi_source as rs
from mparse import fullform, parse


@unittest.skipUnless(os.path.isdir(rs.DEFAULT_ROOT), 'third_party/rubi not present')
class TestRubiSources(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.rules, cls.others, cls.wrapped = rs.read_rules()
        cls.utilities = rs.read_utilities()

    def test_counts(self):
        self.assertEqual(len(set(r.file for r in self.rules)), 199)
        self.assertEqual(len(self.rules), 7391)
        self.assertEqual(self.wrapped, 22)
        self.assertEqual(len(self.others), 6)
        sections = collections.Counter(r.file[0] for r in self.rules)
        self.assertEqual([sections[k] for k in '123456789'],
                         [2647, 125, 334, 2095, 667, 390, 716, 310, 107])
        self.assertEqual(len(self.utilities), 993)

    def test_load_order(self):
        self.assertEqual(self.rules[0].file,
                         '1 Algebraic functions/1.1 Binomial products/1.1.1 Linear/1.1.1.1 (a+b x)^m')
        self.assertEqual([r.index for r in self.rules], list(range(len(self.rules))))

    def test_round_trip(self):
        for r in self.rules:
            for e in (r.lhs, r.rhs):
                self.assertEqual(parse(fullform(e)), e, '%s:%d' % (r.file, r.line))
        for line, e in self.utilities:
            self.assertEqual(parse(fullform(e)), e, 'utilities:%d' % line)


if __name__ == '__main__':
    unittest.main()
