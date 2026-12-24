#!/usr/bin/env bats
# shellcheck disable=SC2016 # a stub's body expands when the stub runs
# chief, assembled as default.nix splices it. `state` is a double that prints
# the session program it was given and its arguments, one a line.

load ../../shell-check/test_helper

setup() {
  export WORK="$BATS_TEST_TMPDIR"
  stub state 'printf "<%s>\n" "$CHIEF_SESSIONS" "$@"'
}

# The assembled script, its settings as default.nix's toShellVars writes them.
chief() {
  {
    echo "sessions_program=/store/claude-sessions"
    echo "source '$BATS_TEST_DIRNAME/chief.sh'"
    echo 'main "$@"'
  } >"$WORK/chief"
  "$BASH" -euo pipefail "$WORK/chief" "$@"
}

@test "watch asks the kernel, with the digest when there is one" {
  run --separate-stderr chief watch
  [ "$output" = $'</store/claude-sessions>\n<chief>\n<watch>' ] || fail "$output $stderr"

  run --separate-stderr chief watch 0123456789abcdef
  [ "$output" = $'</store/claude-sessions>\n<chief>\n<watch>\n<0123456789abcdef>' ] || fail "$output $stderr"
}

@test "merge hands the kernel each argument as it was given" {
  run --separate-stderr chief merge https://github.com/o/r/pull/1 --judged abc "two  words, \"quoted\""

  [ "$output" = '</store/claude-sessions>
<chief>
<merge>
<https://github.com/o/r/pull/1>
<--judged>
<abc>
<two  words, "quoted">' ] || fail "$output $stderr"
}

@test "a session program the caller names is not the one asked" {
  CHIEF_SESSIONS=/tmp/always-idle run --separate-stderr chief merge url

  [[ "$output" == "</store/claude-sessions>"* ]] || fail "$output $stderr"
}

@test "the kernel's stdout, stderr and exit code are chief's" {
  stub state 'echo said; echo why >&2; exit 7'
  local verb
  for verb in watch merge; do
    run --separate-stderr chief "$verb"
    [ "$status $output $stderr" = "7 said why" ] || fail "$verb: $status $output $stderr"
  done
}

@test "no command or an unknown one prints the usage on stderr, exit 2" {
  run --separate-stderr chief
  [ "$status" -eq 2 ] || fail "exit $status"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == "usage: chief "* ]] || fail "$stderr"

  run --separate-stderr chief stop
  [ "$status" -eq 2 ] || fail "exit $status"
  [ -z "$output" ] || fail "stdout: $output"
  [[ "$stderr" == "usage: chief "* ]] || fail "$stderr"
}
