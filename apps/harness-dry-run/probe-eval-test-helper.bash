# shellcheck shell=bash disable=SC2016,SC2034,SC2154,SC2312 # a stub's body expands when the stub runs; the suites read the variables; bats sets output and stderr; a masked failure fails the test around it
# What the eval suites share: whole eval runs with a fake client, whose
# prompt is the script of what it does. The suite picks the wall. Named probe-*
# for the reason probe-test-helper.bash gives.

# The bash the cli has, which the two checks name in RUNTIME_SHELL. bats runs on
# another one, whose readline builtins, such as compgen, the cli's lacks.
setup_file() { find_runtime_shell; }
find_runtime_shell() {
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
  suite="$BATS_TEST_TMPDIR/suite"
  out="$BATS_TEST_TMPDIR/out"
  export GH_TOKEN=real-gh-token

  eval_tools="$BATS_TEST_TMPDIR/tools"
  make_eval_tools cat env ls mkdir mv sleep touch >"$BATS_TEST_TMPDIR/closure"

  # A harness, and the tmux a turn must not reach in a store path of its own.
  harness="$BATS_TEST_TMPDIR/harness"
  local tmux=$BATS_TEST_TMPDIR/tmux
  mkdir -p "$tmux/bin"
  printf '#!%s\necho tmux runs\n' "$BASH" >"$tmux/bin/tmux"
  chmod +x "$tmux/bin/tmux"
  make_harness "$harness" "$tmux"
  printf '%s\n' "$harness" "$tmux" >>"$BATS_TEST_TMPDIR/closure"

  stub nix-store "cat '$BATS_TEST_TMPDIR/closure'"
  # The wait before a second try.
  stub sleep "echo \"\$*\" >>'$BATS_TEST_TMPDIR/slept'"
}

# A harness at $1 with the fake client and the tmux of $2. $3: script that the
# client runs first, such as a function for its prompts.
make_harness() {
  mkdir -p "$1/bin"
  {
    printf '#!%s\nruntime_path=%s\n' "$BASH" "$1/bin:$2/bin"
    echo "${3-}"
    client
  } >"$1/bin/claude-kategory"
  chmod +x "$1/bin/claude-kategory"
}

# bwrap without its namespaces, which GitHub's runner refuses: the command runs
# in --chdir's folder and dies with its caller, and so does all it started.
# With $1 `hides`, a file named to the command is not there, as all files of
# the machine; with `leaks` it is. eval-wall.bats and wall.bats have the real one.
fake_wall() {
  cat >"$BATS_TEST_TMPDIR/fake-bwrap" <<'EOF'
wall=$1
shift
# The mount options, which bwrap reads to their end.
mapfile -d '' -t _ <&3
while [[ $1 != -- ]]; do
  if [[ $1 == --chdir ]]; then cd "$2"; fi
  shift
done
command=("$2")
for arg in "${@:3}"; do
  if [[ $wall == hides && -f $arg ]]; then arg=/hidden; fi
  command+=("$arg")
done
# A process group of its own, so that one signal stops all of it. None is left
# when the command ended with all it started.
set -m
trap 'kill -KILL -- "-$!" 2>/dev/null' EXIT
# TERM comes twice, from the runner and by setpriv: the second one must not cut
# the EXIT trap short.
trap 'trap "" TERM; exit 143' TERM
"${command[@]}" 3<&- 4<&- &
wait "$!"
EOF
  stub bwrap "exec '$(type -P setpriv)' --pdeathsig TERM '$BASH' '$BATS_TEST_TMPDIR/fake-bwrap' $1 \"\$@\""
}

# The fake client: it records how it was started in its world, then runs its
# prompt, which may use these lines of the real client's stream.
client() {
  cat <<'EOF'
cd "$HOME/.."
env >env
printf '%s\n' "$@" >argv
init() { echo '{"type":"system","subtype":"init","model":"claude-haiku-5-5","claude_code_version":"2.1.357"}'; }
text() { echo '{"type":"assistant","message":{"content":[{"type":"text","text":"a  b"}]},"parent_tool_use_id":null}'; }
call() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use","name":"Bash"}]},"parent_tool_use_id":null}'; }
runs() { printf '{"type":"assistant","message":{"id":"m1","usage":{"input_tokens":3,"cache_read_input_tokens":7,"cache_creation_input_tokens":2},"content":[{"type":"tool_use","name":"Bash","input":{"command":"%s"}}]},"parent_tool_use_id":null}\n' "$1"; }
two_calls() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use"},{"type":"tool_use"}]},"parent_tool_use_id":null}'; }
subagent_call() { echo '{"type":"assistant","message":{"content":[{"type":"tool_use"}]},"parent_tool_use_id":"toolu_1"}'; }
api_retry() { echo '{"type":"system","subtype":"api_retry","error":"overloaded"}'; }
lead_error() { printf '{"type":"assistant","message":{"content":[{"type":"text"}]},"parent_tool_use_id":null,"error":"%s"}\n' "$1"; }
result() { printf '{"type":"result","subtype":"%s","is_error":%s,"usage":{"output_tokens":5}}\n' "$1" "$2"; }
clean() { init; text; result success false; }
eval "${@: -6:1}"
EOF
}

# A case $1 whose client does $2. $3: act.<n> for the turn's nth try alone;
# default every try.
a_case() {
  mkdir -p "$suite/$1"
  echo '{}' >"$suite/$1/case.json"
  echo "$2" >"$suite/$1/${3:-does}"
  # Counts the tries of a turn beside the case.
  cat >"$suite/seed.sh" <<'EOF'
set -eu
here=${0%/*}/$1
echo x >>"$here/$2.tries"
mapfile -t tries <"$here/$2.tries"
if [[ -e $here/seed ]]; then . "$here/seed"; fi
mkdir "$3/repo"
echo "{\"cwd\":\"$3/repo\",\"try\":\"${#tries[@]}\"}" >"$3/ids.json"
for does in "$here/$2.${#tries[@]}" "$here/does"; do
  if [[ -e $does ]]; then cat "$does"; break; fi
done
EOF
}

# eval_turns over the suite with $1 trials (1), as the cli runs it, a turn's
# limit $limit seconds.
eval_run() {
  {
    echo 'set -euo pipefail'
    cat "$BATS_TEST_DIRNAME/drive.sh" "$BATS_TEST_DIRNAME/wall.sh" "$BATS_TEST_DIRNAME/eval.sh"
    printf 'config=%q eval_tools=%q unreachable_tokens=100000000 eval_turn_seconds=%s\n' \
      "$config" "$eval_tools" "${limit:-60}"
    echo 'eval_turns "$@"'
  } >"$BATS_TEST_TMPDIR/eval-run"
  exec "$RUNTIME_SHELL" "$BATS_TEST_TMPDIR/eval-run" "$harness" "$suite" "$out" "${1:-1}" 3>&-
}

# Runs the suite and expects its one turn, of case c, to end as $1, graded,
# with $2 lines in its file.
graded_as() {
  run --separate-stderr eval_run
  [ "$output" = "c/1/act $1" ] || fail "printed: $output; stderr: $stderr"
  [ "$(jq -s length "$out/c/1/act.jsonl")" -eq "$2" ]
  [ ! -e "$out/c/1/act.part" ]
  [ ! -e "$BATS_TEST_TMPDIR/slept" ]
}

no_client_runs() { ! pgrep -f "$harness/bin/claude-kategory"; }
