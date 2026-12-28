# shellcheck shell=bash
# What probe.bats and harness-dry-run.bats share: the cli as default.nix
# assembles it. Named probe-* so a change here never splits the probe's key,
# which leaves out probe* files and suites.

# Writes the fragments, then the cli, under writeShellApplication's options,
# once per test in setup: a detached run starts it again by its path while
# later calls run.
assemble_cli() {
  {
    printf '#!%s\nset -euo pipefail\n' "$BASH"
    cat "$BATS_TEST_DIRNAME/drive.sh" "$BATS_TEST_DIRNAME/wall.sh" \
      "$BATS_TEST_DIRNAME/probe-store.sh" "$BATS_TEST_DIRNAME/probe.sh" "$BATS_TEST_DIRNAME/harness-dry-run.sh"
  } >"$BATS_TEST_TMPDIR/harness-dry-run"
  chmod +x "$BATS_TEST_TMPDIR/harness-dry-run"
}

harness_dry_run() { "$BATS_TEST_TMPDIR/harness-dry-run" "$@"; }
