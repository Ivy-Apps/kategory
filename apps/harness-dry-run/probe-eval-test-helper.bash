# shellcheck shell=bash disable=SC2016,SC2034,SC2154,SC2312 # a stub's body expands when the stub runs; the suites read the variables; bats sets output and stderr; a masked failure fails the test around it
# What the two eval suites share: whole eval runs with a fake client, whose
# prompt is the script of what it does. The suite picks the wall. Named probe-*
# for the reason probe-test-helper.bash gives.

# The bash the cli has, which the two checks name in RUNTIME_SHELL. bats runs on
# another one, whose readline builtins, such as compgen, the cli's lacks.
setup_file() {
  if [[ -z ${RUNTIME_SHELL-} ]]; then
    RUNTIME_SHELL=$(nix build --no-link --print-out-paths --inputs-from "$BATS_TEST_DIRNAME/../.." \
      'nixpkgs#runtimeShellPackage^out')/bin/bash
  fi
  export RUNTIME_SHELL
}

# A login, a harness and its programs, and the stubs beside the wall.
eval_setup() {
  export TMPDIR="$BATS_TEST_TMPDIR/worlds"
  mkdir "$TMPDIR"
  config="$BATS_TEST_TMPDIR/config"
  mkdir "$config"
  out="$BATS_TEST_TMPDIR/out"
  export GH_TOKEN=real-gh-token

  eval_tools="$BATS_TEST_TMPDIR/tools"
  make_eval_tools cat env ls mkdir mv sleep touch >"$BATS_TEST_TMPDIR/closure"

  # A harness with the chief skill beside another, and the programs a suite
  # hides, each in a store path of its own.
  harness="$BATS_TEST_TMPDIR/harness"
  mkdir -p "$harness/bin" "$harness/skills/chief" "$harness/skills/other"
  echo "chief text" >"$harness/skills/chief/SKILL.md"
  echo "other text" >"$harness/skills/other/SKILL.md"
  local name package runtime_path=$harness/bin
  for name in chief claude-relay tmux; do
    package=$BATS_TEST_TMPDIR/$name
    mkdir -p "$package/bin"
    printf '#!%s\necho %s runs\n' "$BASH" "$name" >"$package/bin/$name"
    chmod +x "$package/bin/$name"
    runtime_path+=:$package/bin
    echo "$package" >>"$BATS_TEST_TMPDIR/closure"
  done
  echo "$harness" >>"$BATS_TEST_TMPDIR/closure"
  {
    printf '#!%s\nruntime_path=%s\nskills_dir=%s\n' "$BASH" "$runtime_path" "$harness/skills"
    client
  } >"$harness/bin/claude-kategory"
  chmod +x "$harness/bin/claude-kategory"

  stub nix-store "cat '$BATS_TEST_TMPDIR/closure'"
  # The wait before a second try.
  stub sleep "echo \"\$*\" >>'$BATS_TEST_TMPDIR/slept'"
}

# The fake client: it records how it was started in its world, then runs its
# prompt, which may use these lines of the real client's stream.
client() {
  cat <<'EOF'
cd "$HOME/.."
env >env
printf '%s\n' "$@" >argv
init() { echo '{"type":"system","subtype":"init"}'; }
text() { echo '{"type":"assistant","message":{"content":[{"type":"text","text":"a  b"}]},"parent_tool_use_id":null}'; }
call() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use","name":"Bash"}]},"parent_tool_use_id":null}'; }
two_calls() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use"},{"type":"tool_use"}]},"parent_tool_use_id":null}'; }
subagent_call() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use"}]},"parent_tool_use_id":"toolu_1"}'; }
api_retry() { echo '{"type":"system","subtype":"api_retry","error":"overloaded"}'; }
lead_error() { printf '{"type":"assistant","message":{"content":[{"type":"text"}]},"parent_tool_use_id":null,"error":"%s"}\n' "$1"; }
result() { printf '{"type":"result","subtype":"%s","is_error":%s}\n' "$1" "$2"; }
clean() { init; text; result success false; }
eval "${@: -6:1}"
EOF
}

# A case $2 of suite $1 whose client does $3. $4: the turn it is for, or
# <turn>.<n> for the turn's nth try; default every turn and try.
a_case() {
  local suite="$BATS_TEST_TMPDIR/evals/$1"
  mkdir -p "$suite/$2"
  [ -e "$suite/$2/case.json" ] || echo '{}' >"$suite/$2/case.json"
  echo "$3" >"$suite/$2/${4:-does}"
  # Counts the tries of a turn beside the case.
  cat >"$suite/seed.sh" <<'EOF'
set -eu
here=${0%/*}/$1
echo x >>"$here/$2.tries"
mapfile -t tries <"$here/$2.tries"
if [[ -e $here/seed ]]; then . "$here/seed"; fi
mkdir "$3/repo"
echo "{\"cwd\":\"$3/repo\",\"try\":${#tries[@]}}" >"$3/ids.json"
for does in "$here/$2.${#tries[@]}" "$here/$2" "$here/does"; do
  if [[ -e $does ]]; then cat "$does"; break; fi
done
EOF
}

# eval_turns over suite $1 with $2 trials (1), as the cli runs it, a turn's
# limit $limit seconds.
eval_run() {
  {
    echo 'set -euo pipefail'
    cat "$BATS_TEST_DIRNAME/drive.sh" "$BATS_TEST_DIRNAME/wall.sh" "$BATS_TEST_DIRNAME/eval.sh"
    printf 'config=%q eval_tools=%q unreachable_tokens=100000000 eval_turn_seconds=%s\n' \
      "$config" "$eval_tools" "${limit:-60}"
    echo 'eval_turns "$@"'
  } >"$BATS_TEST_TMPDIR/eval-run"
  exec "$RUNTIME_SHELL" "$BATS_TEST_TMPDIR/eval-run" "$harness" "$BATS_TEST_TMPDIR/evals/$1" "$out" "${2:-1}" 3>&-
}

# Runs suite first-call and expects its one turn to end as $1, graded, with
# $2 lines in its file.
graded_as() {
  run --separate-stderr eval_run first-call
  [ "$output" = "c/1/act $1" ] || fail "printed: $output; stderr: $stderr"
  [ "$(jq -s length "$out/c/1/act.jsonl")" -eq "$2" ]
  [ ! -e "$out/c/1/act.part" ]
  [ ! -e "$BATS_TEST_TMPDIR/slept" ]
}

no_client_runs() { ! pgrep -f "$harness/bin/claude-kategory"; }
