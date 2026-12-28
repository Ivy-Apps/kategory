#!/usr/bin/env bash
# A scratch directory that climbs out of the scratch copy must be refused: the
# copy into it overwrites a file of the repository. Needs python3, 3.12 or newer.
set -uo pipefail

copy=$(mktemp -d) || exit 125
cp -r . "$copy" || exit 125
cd "$copy" || exit 125

# The program without mutmut: read the table, then build the scratch copy.
build() {
  PYTHONPATH=programs/mutation python3 -B -c '
import mutation as program
targets = program.load_targets()
program.build_scratch(program.SCRATCH, targets.python_modules, targets.test_support)'
}

build || exit 125
[ -f .mutation/python/tests/bash_corpus.py ] || exit 125

mkdir notes || exit 125
echo "work not committed yet" >notes/bash_corpus.py || exit 125
sed -i 's|^tests = |"../../notes" = |' mutation-targets.toml || exit 125
grep -q '^"../../notes" = ' mutation-targets.toml || exit 125
build
after=$(head -n 1 notes/bash_corpus.py) || exit 125
echo "$after"

[ "$after" = "work not committed yet" ] || exit 1
