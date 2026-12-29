# shellcheck shell=bash disable=SC2154,SC2312 # the suite sets eval_tools; a masked failure fails the test around it
# What the suites here share: the cli as default.nix assembles it, and the
# programs behind an eval turn's wall. Named probe-* so a change here never
# splits the probe's key, which leaves out probe* files and suites.

# Writes the fragments, then the cli, under writeShellApplication's options
# and, where the check or the suite names it, its bash,
# once per test in setup: a detached run starts it again by its path while
# later calls run.
assemble_cli() {
  {
    printf '#!%s\nset -euo pipefail\n' "${RUNTIME_SHELL:-$BASH}"
    cat "$BATS_TEST_DIRNAME/drive.sh" "$BATS_TEST_DIRNAME/wall.sh" "$BATS_TEST_DIRNAME/eval.sh" \
      "$BATS_TEST_DIRNAME/eval-suite.sh" "$BATS_TEST_DIRNAME/probe-store.sh" "$BATS_TEST_DIRNAME/probe.sh" "$BATS_TEST_DIRNAME/harness-dry-run.sh"
  } >"$BATS_TEST_TMPDIR/harness-dry-run"
  chmod +x "$BATS_TEST_TMPDIR/harness-dry-run"
}

harness_dry_run() { "$BATS_TEST_TMPDIR/harness-dry-run" "$@"; }

# Makes $eval_tools with the programs "$@" and bash, and prints the store paths
# they need, itself among them. All but bash are coreutils.
make_eval_tools() {
  mkdir -p "$eval_tools/bin"
  # Resolved, as a link on the way to the store is not mounted.
  ln -s "$(readlink -f "/proc/$$/exe")" "$eval_tools/bin/bash"
  local name
  for name in "$@"; do ln -s "$(readlink -f "$(type -P "$name")")" "$eval_tools/bin/$name"; done
  # With the libraries they load: cat's maps, then bash's.
  cat /proc/self/maps "/proc/$$/maps" | grep -o '/nix/store/[^/]*' | sort -u
  echo "$eval_tools"
}
