#!/usr/bin/env python3
"""Copy the parts of Rubi that yacas uses from an upstream checkout.

usage: vendor_rubi.py UPSTREAM [DEST]

UPSTREAM is a checkout of https://github.com/RuleBasedIntegration/Rubi,
DEST defaults to third_party/rubi next to this script's repository root.

Copied: the rule files that Rubi/Rubi.m loads (in the same relative paths),
Rubi/IntegrationUtilityFunctions.m, Rubi/Rubi.m and LICENSE. Rule files in
Rubi/IntegrationRules that Rubi.m does not load are left out and listed.
"""

import os
import re
import shutil
import subprocess
import sys

LOAD_RE = re.compile(r'LoadRules\[FileNameJoin\[\{("[^}]*)\}\]\]')


def load_list(rubi_m):
    with open(rubi_m, encoding='ascii') as f:
        src = f.read()
    return [os.path.join(*re.findall(r'"([^"]*)"', c)) + '.m'
            for c in LOAD_RE.findall(src)]


def main():
    if len(sys.argv) not in (2, 3):
        sys.exit(__doc__)
    upstream = sys.argv[1]
    root = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
    dest = sys.argv[2] if len(sys.argv) == 3 else os.path.join(root, 'third_party', 'rubi')

    pkg = os.path.join(upstream, 'Rubi')
    rules_dir = os.path.join(pkg, 'IntegrationRules')
    rule_files = load_list(os.path.join(pkg, 'Rubi.m'))

    missing = [f for f in rule_files if not os.path.isfile(os.path.join(rules_dir, f))]
    if missing:
        sys.exit('Rubi.m loads files that do not exist:\n  ' + '\n  '.join(missing))
    if len(set(rule_files)) != len(rule_files):
        sys.exit('Rubi.m loads some files twice')

    if os.path.exists(dest):
        shutil.rmtree(dest)
    for f in rule_files:
        target = os.path.join(dest, 'IntegrationRules', f)
        os.makedirs(os.path.dirname(target), exist_ok=True)
        shutil.copyfile(os.path.join(rules_dir, f), target)
    for f in ('IntegrationUtilityFunctions.m', 'Rubi.m'):
        shutil.copyfile(os.path.join(pkg, f), os.path.join(dest, f))
    shutil.copyfile(os.path.join(upstream, 'LICENSE'), os.path.join(dest, 'LICENSE'))

    loaded = set(rule_files)
    stale = sorted(os.path.relpath(os.path.join(d, f), rules_dir)
                   for d, _, fs in os.walk(rules_dir) for f in fs
                   if f.endswith('.m') and os.path.relpath(os.path.join(d, f), rules_dir) not in loaded)

    try:
        commit = subprocess.run(['git', '-C', upstream, 'rev-parse', 'HEAD'],
                                capture_output=True, text=True, check=True).stdout.strip()
    except (OSError, subprocess.CalledProcessError):
        commit = 'unknown'

    print('upstream commit:', commit)
    print('rule files copied:', len(rule_files))
    print('rule files not loaded by Rubi.m (left out): %d' % len(stale))
    for f in stale:
        print('  ' + f)


if __name__ == '__main__':
    main()
