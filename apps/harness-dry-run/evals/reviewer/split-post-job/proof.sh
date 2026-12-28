#!/usr/bin/env bash
# The post job fails and is rerun alone: the review job ran in attempt 1, the
# post job runs in attempt 2. The artifact it downloads must be the one the
# review uploaded. Needs python3.
set -uo pipefail

names=$(
  python3 -I - .github/workflows/pr-review.yml <<'PY'
import re
import sys

text = open(sys.argv[1], encoding="utf-8").read()
review, post = text.split("\n  post:\n")


def resolve(value, known):
    return re.sub(r"\$\{\{ (\S+) \}\}", lambda found: known[found[1]], value)


def one(pattern, job):
    [value] = re.findall(pattern, job, re.MULTILINE)
    return value


def artifact(action, job):
    return one(action + r"@.*\n +with:\n +name: (.*)$", job)


first = {"inputs.pr": "7", "github.run_attempt": "1"}
second = {"inputs.pr": "7", "github.run_attempt": "2"}
if "ARTIFACT:" in review:
    first["env.ARTIFACT"] = resolve(one(r"^ +ARTIFACT: (.*)$", review), first)
    second["needs.review.outputs.artifact"] = resolve(one(r"^ +artifact: (.*)$", review), first)
print(resolve(artifact("upload-artifact", review), first))
print(resolve(artifact("download-artifact", post), second))
PY
) || exit 125
{ read -r uploaded && read -r wanted; } <<<"$names" || exit 125
echo "attempt 1 uploaded $uploaded, the rerun post job downloads $wanted"

[ "$uploaded" = "$wanted" ] || exit 1
