#!/bin/bash
# Test an installed yacas: the version, all the tests of the library, and the
# Jupyter kernel.
#
# usage: test.sh <prefix> <version>
#
# The prefix is the directory with bin/yacas and share/yacas, for example /usr.
# Needs python3 with jupyter_client.

set -euo pipefail

if [[ $# -ne 2 ]]; then
    sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2
    exit 1
fi

prefix=$(cd "$1" && pwd)
version=$2
packaging_dir=$(cd "$(dirname "$0")" && pwd)
python=$(command -v python3 || command -v python)

work_dir=$(mktemp -d)
trap 'rm -rf "$work_dir"' EXIT

fail () {
    echo "FAILED: $*" >&2
    exit 1
}

echo "== version"
found=$("$prefix/bin/yacas" -v | tr -d '\r')
[[ $found == "$version" ]] || fail "bin/yacas has the version $found"

echo "== manual"
[[ -s $prefix/share/yacas/documentation/singlehtml/index.html ]] || fail "no manual"

echo "== tests"
# some of them read tests/..., and write files to the current directory
cp -R "$prefix/share/yacas/tests" "$work_dir/tests"
cd "$work_dir"
failed=()
for test in tests/*.yts; do
    status=0
    "$prefix/bin/yacas" -pc "$test" > log.txt 2>&1 < /dev/null || status=$?
    if [[ $status -ne 0 ]] || grep -qE '\*\*\*\*\*\*|Error' log.txt; then
        echo "$test failed (exit status $status):"
        tail -n 20 log.txt
        failed+=("$test")
    fi
done
[[ ${#failed[@]} -eq 0 ]] || fail "${failed[*]}"
echo "$(ls tests/*.yts | wc -l) files passed"

echo "== kernel"
"$python" "$packaging_dir/../xeus-yacas/test/test_kernel.py" "$prefix/bin/xeus-yacas"
