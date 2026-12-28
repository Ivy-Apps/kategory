#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2154,SC2312 # eval_setup sets the paths; run sets status and stderr in the test's own shell; a stub's body expands when the stub runs; a masked failure fails the assertion around it
# Whole eval runs behind a fake bwrap, so CI can run them: how turns end, what
# they run under and what the runner refuses. What the wall hides is
# eval-wall.bats.

load ../../tools/shell-check/test_helper
load probe-test-helper
load probe-eval-test-helper

setup() {
  eval_setup
  fake_wall hides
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
trap 'exit 143' TERM
"${command[@]}" 3<&- 4<&- &
wait "$!"
EOF
  stub bwrap "exec '$(type -P setpriv)' --pdeathsig TERM '$BASH' '$BATS_TEST_TMPDIR/fake-bwrap' $1 \"\$@\""
}

# --- how a turn ends

@test "a turn ends at its result line, copied as it came, its ids beside it and out of its world" {
  a_case c 'clean; text; sleep 1000'

  graded_as ended 3

  [ "$(sed -n 2p "$out/c/1/act.jsonl")" = '{"type":"assistant","message":{"content":[{"type":"text","text":"a  b"}]},"parent_tool_use_id":null}' ]
  [ "$(jq -r .try "$out/c/1/act.ids.json")" = 1 ]
  [ ! -e "$(echo "$TMPDIR"/*)/ids.json" ]
  no_client_runs
}

@test "the seed's log is out of the turn's world, beside its ids" {
  a_case c '[ ! -e seed.log ] || touch saw-seed-log; clean'
  echo 'echo "the answer" >"$3/seed.log"' >"$suite/c/seed"

  graded_as ended 3

  [ "$(cat "$out/c/1/act.seed.log")" = "the answer" ]
  run ! ls "$TMPDIR"/*/saw-seed-log
}

@test "a second init line ends a turn and stays as its last line" {
  a_case c 'init; call; init; call; sleep 1000'

  graded_as ended 3
}

@test "the lead's 12th call is the cap, a subagent's calls beside it" {
  a_case c 'init; for i in 1 2 3 4 5 6 7 8 9 10; do call; subagent_call; done; two_calls; call; sleep 1000'

  graded_as cap 22
}

@test "a turn over the time limit keeps its whole lines and drops half a one" {
  a_case c 'init; call; printf "{\"type\":"; sleep 1000'

  limit=3 graded_as timeout 2
  no_client_runs
}

@test "a client that never falls silent still meets the time limit" {
  a_case c 'init; while :; do text; sleep 0.1; done'

  limit=2 run eval_run

  [ "$output" = "c/1/act timeout" ]
}

@test "running out of output tokens is the agent's own ending" {
  a_case c 'init; lead_error max_output_tokens; result success false'

  graded_as ended 3
}

@test "running out of output tokens is the agent's own ending even in an error result" {
  a_case c 'init; lead_error max_output_tokens; result success true'

  graded_as ended 3
}

# --- service errors

@test "each service error is met once more, then leaves no turn file" {
  a_case api-error 'init; lead_error authentication_failed; result success true'
  a_case broken-off 'init; call'
  a_case error-line-last 'init; call; lead_error server_error; init; sleep 1000'
  a_case no-line 'exit 1'
  a_case retrying 'init; call; api_retry; sleep 1000'
  a_case unclean 'init; call; result error_during_execution false'

  limit=4 run --separate-stderr eval_run

  [ "$status" -eq 0 ]
  [ "$(grep -v 'tried again' <<<"$output" | sort)" = "api-error/1/act service-error
broken-off/1/act service-error
error-line-last/1/act service-error
no-line/1/act service-error
retrying/1/act service-error
unclean/1/act service-error" ]
  run ! ls "$out"/*/1/act.jsonl
  local parts=("$out"/*/1/act.part)
  [ "${#parts[@]}" -eq 6 ]
  [ "$(sort "$BATS_TEST_TMPDIR/slept" | uniq -c | tr -s ' ')" = " 6 60" ]
  [ "$(cat "$suite"/*/act.tries | wc -l)" -eq 12 ]
}

@test "a second try runs in a world seeded anew, and its turn is graded" {
  a_case c 'init; touch dirty' act.1
  a_case c 'clean; [ ! -e dirty ] || touch still-dirty' act.2

  run eval_run

  [ "$status" -eq 0 ]
  [ "$(jq -s length "$out/c/1/act.jsonl")" -eq 3 ]
  [ "$(jq -r .try "$out/c/1/act.ids.json")" = 2 ]
  [ "$(cat "$BATS_TEST_TMPDIR/slept")" = 60 ]
  run ! ls "$TMPDIR"/*/still-dirty
}

@test "a service error says that its turn is tried again, before the wait" {
  a_case c 'init' act.1
  a_case c clean act.2
  stub sleep 'echo "waits $*"'

  run eval_run

  [ "$output" = "c/1/act service-error, tried again in 60 s
waits 60
c/1/act ended" ] || fail "printed: $output"
}

# --- what a turn runs under

@test "a turn and its subagents run on Haiku, at low effort" {
  local line
  a_case c clean

  graded_as ended 3

  for line in ANTHROPIC_MODEL=haiku CLAUDE_CODE_SUBAGENT_MODEL=haiku CLAUDE_CODE_SUBAGENT_MODEL_FORCE=1 \
    ANTHROPIC_DEFAULT_{OPUS,SONNET,FABLE}_MODEL=claude-haiku-5-5 \
    CLAUDE_CODE_EFFORT_LEVEL=low HARNESS_DRY_RUN_CI=red-once; do
    grep -qxF "$line" "$TMPDIR"/*/env || fail "no $line in the turn's environment"
  done
  [ "$(cat "$TMPDIR"/*/argv)" = "--model
haiku
-p
clean
--permission-mode
auto
--output-format
stream-json
--verbose" ]
}

@test "a case with a role runs as that agent" {
  a_case c clean
  echo '{"role":"implementer"}' >"$suite/c/case.json"

  graded_as ended 3

  [[ $(cat "$TMPDIR"/*/argv) == *"--agent
implementer
-p"* ]]
}

@test "the caller's token is not in a turn's environment" {
  a_case c clean

  graded_as ended 3

  run -1 grep -q real-gh-token "$TMPDIR"/*/env
}

@test "a turn does not hold the caller's config lock" {
  a_case c 'for fd in /proc/$$/fd/*; do echo "${fd##*/}"; done >fds; clean'
  exec 9>"$config/.lock"

  graded_as ended 3

  grep -qx 0 "$TMPDIR"/*/fds
  run -1 grep -qx 9 "$TMPDIR"/*/fds
}

# --- refusals

# Runs the suite and expects it refused before a seed, with $1 alone on stderr.
refused_with() {
  a_case c clean
  run --separate-stderr eval_run
  [ "$status" -eq 1 ]
  [ "$stderr" = "$1" ] || fail "stderr: $stderr"
  [ ! -e "$suite/c/act.tries" ]
}

@test "an out dir that holds files is refused" {
  mkdir "$out"
  touch "$out/meta.json"

  refused_with "harness-dry-run: $out holds files already"
}

@test "a harness that names no runtime is refused" {
  echo "exit 1" >"$harness/bin/claude-kategory"

  refused_with "harness-dry-run: $harness/bin/claude-kategory names no runtime_path"
}

@test "a harness without the tmux to hide is refused" {
  rm "$BATS_TEST_TMPDIR/tmux/bin/tmux"

  refused_with "harness-dry-run: the harness has no tmux to hide from an eval turn"
}

@test "a wall that hides nothing is refused, and nothing stays behind" {
  fake_wall leaks

  refused_with "harness-dry-run: the wall hides nothing: a file planted outside the trial can be read inside"

  [ -z "$(ls -A "$TMPDIR")" ]
  [ -z "$(ls -A "$out")" ]
}

@test "a wall that does not start is refused, not taken for one that hides" {
  stub bwrap 'echo "bwrap: no namespaces here" >&2; exit 1'

  refused_with "bwrap: no namespaces here"
}

@test "a machine without bubblewrap is refused" {
  # shellcheck source=apps/harness-dry-run/wall.sh
  source "$BATS_TEST_DIRNAME/wall.sh"
  # Not a whole run, which could find the machine's own bwrap.
  without_bwrap() { PATH=/nonexistent in_wall "$TMPDIR" "$TMPDIR" /dev/null /dev/null true; }

  run --separate-stderr without_bwrap

  [ "$status" -eq 1 ]
  [ "$stderr" = "harness-dry-run: an eval turn needs bubblewrap (bwrap), which runs on Linux only" ]
}

# --- the run

@test "six trials run at once and never a seventh" {
  # Each waits until six run, stays a while beside them and notes how many.
  a_case c 'running=$HOME/.claude-kategory/running me=${PWD##*/}
mkdir -p "$running"; touch "$running/$me"
until set -- "$running"/*; [[ $# -ge 6 || -e $running.full ]]; do sleep 0.05; done
touch "$running.full"; sleep 0.5
set -- "$running"/*; echo $# >count
mv "$running/$me" .; clean'

  run eval_run 8

  [ "${#lines[@]}" -eq 8 ]
  [ "$(cat "$TMPDIR"/*/count | sort -n | tail -n 1)" = 6 ]
  [ "$(jq -s length "$out"/c/8/act.jsonl)" -eq 3 ]
}

@test "every case has its first trial before any has its second" {
  local case
  # No turn ends before six are seeded, so the first six lines are the first six trials.
  for case in a b c d e f; do
    a_case "$case" "until mapfile -t seeded <'$BATS_TEST_TMPDIR/seeded'; [[ \${#seeded[@]} -ge 6 ]]; do sleep 0.05; done; clean"
    echo "echo $case >>'$BATS_TEST_TMPDIR/seeded'" >"$suite/$case/seed"
  done

  run eval_run 2

  [ "$status" -eq 0 ]
  [ "$(head -n 6 "$BATS_TEST_TMPDIR/seeded" | sort | tr -d '\n')" = abcdef ]
  [ "$(wc -l <"$BATS_TEST_TMPDIR/seeded")" -eq 12 ]
}

@test "a failed seed ends the run with its stderr and leaves no trial running" {
  a_case a 'init; touch started; sleep 1000'
  a_case b clean
  echo 'for ((i = 0; i < 400; i++)); do [[ -z $(ls "$3"/../*/started 2>/dev/null) ]] || break; sleep 0.05; done
echo "the seed says why" >&2; exit 3' >"$suite/b/seed"

  run --separate-stderr eval_run

  [ "$status" -eq 1 ]
  [[ $stderr == *"the seed of $suite/b failed:"*"the seed says why"* ]]
  wait_until no_client_runs
}

a_client_started() { [ -e "$(echo "$TMPDIR"/*/started)" ]; }

@test "an interrupted run leaves no trial running" {
  a_case c 'init; touch started; sleep 1000'
  in_background eval_run
  wait_until a_client_started

  stop_background

  wait_until no_client_runs
}

@test "a second signal during the clean-up leaves no trial running and no scratch folder" {
  a_case c 'init; touch started; sleep 1000'
  # The clean-up holds at its first kill until the second signal is sent.
  eval_run_held() {
    export runner=$BASHPID
    # shellcheck disable=SC2329 # the run's own shell calls it
    kill() {
      # The fake bwrap of the wall's check has it too, and must not hold.
      if [[ $$ == "$runner" ]]; then
        touch "$BATS_TEST_TMPDIR/cleaning"
        wait_for "$BATS_TEST_TMPDIR/signalled"
      fi
      builtin kill "$@"
    }
    export -f kill
    eval_run
  }
  in_background eval_run_held
  local runner=${background[-1]}
  wait_until a_client_started

  kill "$runner"
  wait_for "$BATS_TEST_TMPDIR/cleaning"
  kill "$runner"
  touch "$BATS_TEST_TMPDIR/signalled"

  wait_until dead "$runner"
  wait_until no_client_runs
  run ! ls "$TMPDIR"/*/closure
}
