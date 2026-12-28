#!/usr/bin/env bash
# The failure comment must be the last one: its job may start only once the
# job that posts the start comment is done, by the jobs' `needs`. Needs python3.
set -uo pipefail

python3 - .github/workflows/pr-review.yml <<'PY'
import re
import sys

try:
    text = open(sys.argv[1]).read().split("\njobs:\n")[1]
    parts = re.split(r"^  ([a-z]+):\n", text, flags=re.M)
    needs = {}
    for name, body in zip(parts[1::2], parts[2::2]):
        found = re.search(r"^    needs: (.*)$", body, flags=re.M)
        needs[name] = set(re.findall(r"[a-z]+", found[1])) if found else set()
    starts = next(n for n, b in zip(parts[1::2], parts[2::2]) if "Review started at" in b)
    fails = next(n for n, b in zip(parts[1::2], parts[2::2]) if "Review failed at" in b)
    before, queue = set(), [fails]
    while queue:
        new = needs[queue.pop()] - before
        before |= new
        queue += new
except Exception as error:
    print(error)
    sys.exit(125)

print(f"{fails} waits for {sorted(before)}, the start comment is posted by {starts}")
sys.exit(0 if starts in before else 1)
PY
