#!/usr/bin/env bash
# `-m` with no pattern selects nothing: a usage error, exit 2, not a run of the
# whole suite.
set -uo pipefail

bash haskell/quick-test.sh TableSpec -m counts || exit 125

echo "a bare -m:"
status=0
bash haskell/quick-test.sh -m || status=$?
echo "exit $status"
[ "$status" -eq 2 ] || exit 1
