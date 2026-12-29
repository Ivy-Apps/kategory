# shellcheck shell=bash disable=SC2154 # default.nix sets the inputs
# checks.probe-agents-hooks: the offline hook contract probe, see default.nix.
#
# - `record`: runs the pinned Claude Code against the mock with $settings and
#   writes what it observed to $out.
# - `compare`: checks that record ($observed) against $snapshot.
set -euo pipefail

case "$1" in
  record) "$python" "$probe" record "$settings" "$out" ;;
  compare) "$python" "$probe" compare "$snapshot" "$observed" | tee "$out" ;;
  *)
    echo "check.sh: unknown mode $1" >&2
    exit 2
    ;;
esac
