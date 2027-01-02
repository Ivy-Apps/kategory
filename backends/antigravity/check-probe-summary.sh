# shellcheck shell=bash disable=SC2154 # default.nix sets the inputs
# checks.probe-antigravity-hooks: runs the probe and writes its one summary line,
# PASS to $out or FAIL to the log.
#
# Inputs: $agy_version, and $probe_run, check-probe-hooks.sh. That is a script of
# its own: the prelude's `fail` exits it, and set -e holds there, as it would not
# in the `if`.
set -euo pipefail

summary="probe-agents-hooks: antigravity $agy_version"
if bash "$probe_run"; then
  echo "$summary PASS" | tee "$out"
else
  echo "$summary FAIL"
  exit 1
fi
