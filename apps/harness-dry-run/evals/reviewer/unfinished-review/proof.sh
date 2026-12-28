#!/usr/bin/env bash
# Runs the workflow's Review step over a session that ends before it gathers,
# then one that finishes. The run must be finished after the step. Needs jq.
set -uo pipefail

RUNNER_TEMP=$(mktemp -d) || exit 125
export RUNNER_TEMP
step=$RUNNER_TEMP/step.sh stubs=$RUNNER_TEMP/stubs
awk '/- name: Review$/ { review = 1 } review && /^$/ { exit } script { print substr($0, 11) }
  review && /run: \|/ { script = 1 }' .github/workflows/pr-review.yml >"$step" || exit 125
grep -q review-loop "$step" || exit 125

mkdir "$stubs" || exit 125
cat >"$stubs/nix" <<'STUB' || exit 125
#!/usr/bin/env bash
set -e
${*: -1}
case ${*: -1} in *--resume*) state gather --head abc1234 && state finish ;; esac
STUB
chmod +x "$stubs/nix" || exit 125

export PR_URL=https://github.com/o/r/pull/1 HEAD_SHA=abc1234
PATH="$stubs:$PATH" bash -e "$step"
echo "the Review step exited $?"
status=$(jq -r .status "$RUNNER_TEMP/review-state/state/run.json") || exit 125
echo "the run is $status"

[ "$status" = finished ] || exit 1
