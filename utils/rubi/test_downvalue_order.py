import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import downvalue_order as dv  # noqa: E402


class Order(unittest.TestCase):
    def test_overtakes(self):
        self.assertEqual(dv.overtakes([0, 1, 2, 3]), [])
        # 3 is tried before 1 and 2, 2 before 1
        self.assertEqual(dv.overtakes([0, 3, 2, 1]), [(3, 1), (2, 1)])
        self.assertEqual(dv.overtakes([2, 0, 1]), [(2, 0)])

    def test_read_order(self):
        with tempfile.NamedTemporaryFile('w', suffix='.txt', delete=False) as f:
            f.write('1\n0\n2\n')
        try:
            self.assertEqual(dv.read_order(f.name), [1, 0, 2])
            with open(f.name, 'w') as g:
                g.write('1\n1\n')
            with self.assertRaises(ValueError):
                dv.read_order(f.name)
        finally:
            os.unlink(f.name)

    def test_names(self):
        # the rule files' rules, as the converter numbers them
        rules, _, _ = dv.rs.read_rules()
        self.assertEqual(len(rules), 7391)
        self.assertEqual(dv.name(rules[0]), '1.1.1.1 (a+b x)^m:29')


if __name__ == '__main__':
    unittest.main()
