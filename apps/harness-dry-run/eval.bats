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
  a_case first-call c 'clean; text; sleep 1000'

  graded_as ended 3

  [ "$(sed -n 2p "$out/c/1/act.jsonl")" = '{"type":"assistant","message":{"content":[{"type":"text","text":"a  b"}]},"parent_tool_use_id":null}' ]
  [ "$(jq .try "$out/c/1/act.ids.json")" = 1 ]
  [ ! -e "$(echo "$TMPDIR"/*)/ids.json" ]
  no_client_runs
}

@test "the seed's log is out of the turn's world, beside its ids" {
  a_case first-call c '[ ! -e seed.log ] || touch saw-seed-log; clean'
  echo 'echo "the answer" >"$3/seed.log"' >"$BATS_TEST_TMPDIR/evals/first-call/c/seed"

  graded_as ended 3

  [ "$(cat "$out/c/1/act.seed.log")" = "the answer" ]
  run ! ls "$TMPDIR"/*/saw-seed-log
}

@test "a second init line ends a turn and stays as its last line" {
  a_case first-call c 'init; call; init; call; sleep 1000'

  graded_as ended 3
}

@test "the lead's 12th call is the cap, a subagent's calls beside it" {
  a_case first-call c 'init; for i in 1 2 3 4 5 6 7 8 9 10; do call; subagent_call; done; two_calls; call; sleep 1000'

  graded_as cap 22
}

@test "a turn over the time limit keeps its whole lines and drops half a one" {
  a_case first-call c 'init; call; printf "{\"type\":"; sleep 1000'

  limit=3 graded_as timeout 2
  no_client_runs
}

@test "a client that never falls silent still meets the time limit" {
  a_case first-call c 'init; while :; do text; sleep 0.1; done'

  limit=2 run eval_run first-call

  [ "$output" = "c/1/act timeout" ]
}

@test "running out of output tokens is the agent's own ending" {
  a_case first-call c 'init; lead_error max_output_tokens; result success false'

  graded_as ended 3
}

@test "running out of output tokens is the agent's own ending even in an error result" {
  a_case first-call c 'init; lead_error max_output_tokens; result success true'

  graded_as ended 3
}

# --- service errors

@test "each service error is met once more, then leaves no turn file" {
  a_case first-call api-error 'init; lead_error authentication_failed; result success true'
  a_case first-call broken-off 'init; call'
  a_case first-call error-line-last 'init; call; lead_error server_error; init; sleep 1000'
  a_case first-call no-line 'exit 1'
  a_case first-call retrying 'init; call; api_retry; sleep 1000'
  a_case first-call unclean 'init; call; result error_during_execution false'

  limit=4 run --separate-stderr eval_run first-call

  [ "$status" -eq 0 ]
  [ "$(sort <<<"$output")" = "api-error/1/act service-error
broken-off/1/act service-error
error-line-last/1/act service-error
no-line/1/act service-error
retrying/1/act service-error
unclean/1/act service-error" ]
  run ! ls "$out"/*/1/act.jsonl
  local parts=("$out"/*/1/act.part)
  [ "${#parts[@]}" -eq 6 ]
  [ "$(sort "$BATS_TEST_TMPDIR/slept" | uniq -c | tr -s ' ')" = " 6 60" ]
  [ "$(cat "$BATS_TEST_TMPDIR"/evals/first-call/*/act.tries | wc -l)" -eq 12 ]
}

@test "a second try runs in a world seeded anew, and its turn is graded" {
  a_case first-call c 'init; touch dirty' act.1
  a_case first-call c 'clean; [ ! -e dirty ] || touch still-dirty' act.2

  run eval_run first-call

  [ "$output" = "c/1/act ended" ]
  [ "$(jq -s length "$out/c/1/act.jsonl")" -eq 3 ]
  [ "$(jq .try "$out/c/1/act.ids.json")" = 2 ]
  [ "$(cat "$BATS_TEST_TMPDIR/slept")" = 60 ]
  run ! ls "$TMPDIR"/*/still-dirty
}

# --- what a turn runs under

# Passes when every world's file $1 has each of the lines "$@" after it.
every_world_has() {
  local file=$1 line recorded
  shift
  for recorded in "$TMPDIR"/*/"$file"; do
    for line; do grep -qxF -- "$line" "$recorded" || fail "no $line in $(cat "$recorded")"; done
  done
}

haiku=(ANTHROPIC_MODEL=haiku CLAUDE_CODE_SUBAGENT_MODEL=haiku CLAUDE_CODE_SUBAGENT_MODEL_FORCE=1
  ANTHROPIC_DEFAULT_{OPUS,SONNET,FABLE}_MODEL=claude-haiku-5-5)

@test "a first-call turn and its subagents run on Haiku, at low effort" {
  a_case first-call c clean

  run eval_run first-call

  [ "$output" = "c/1/act ended" ]
  every_world_has env "${haiku[@]}" CLAUDE_CODE_EFFORT_LEVEL=low HARNESS_DRY_RUN_CI=red-once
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

@test "a reviewer's turns and their subagents run on Haiku, at medium effort and as its role" {
  a_case reviewer c clean
  echo '{"role":"blockers-reviewer"}' >"$BATS_TEST_TMPDIR/evals/reviewer/c/case.json"

  run eval_run reviewer

  [ "$output" = "c/1/bug ended
c/1/twin ended" ]
  every_world_has env "${haiku[@]}" CLAUDE_CODE_EFFORT_LEVEL=medium CLAUDE_CODE_DISABLE_CLAUDE_MDS=1
  every_world_has argv haiku --agent blockers-reviewer
}

@test "the caller's token is not in a turn's environment" {
  a_case first-call c clean

  graded_as ended 3

  run -1 grep -q real-gh-token "$TMPDIR"/*/env
}

@test "a turn does not hold the caller's config lock" {
  a_case first-call c 'for fd in /proc/$$/fd/*; do echo "${fd##*/}"; done >fds; clean'
  exec 9>"$config/.lock"

  graded_as ended 3

  grep -qx 0 "$TMPDIR"/*/fds
  run -1 grep -qx 9 "$TMPDIR"/*/fds
}

# --- refusals

# Runs suite $1 and expects it refused before a seed, with $2 alone on stderr.
refused_with() {
  a_case "$1" c clean
  run --separate-stderr eval_run "$1"
  [ "$status" -eq 1 ]
  [ "$stderr" = "$2" ] || fail "stderr: $stderr"
  run ! ls "$BATS_TEST_TMPDIR/evals/$1/c"/*.tries
}

@test "an unknown suite is refused" {
  refused_with nope "harness-dry-run: no eval suite nope"
}

@test "an out dir that holds files is refused" {
  mkdir "$out"
  touch "$out/meta.json"

  refused_with first-call "harness-dry-run: $out holds files already"
}

@test "a harness that names no runtime is refused" {
  echo "exit 1" >"$harness/bin/claude-kategory"

  refused_with first-call "harness-dry-run: $harness/bin/claude-kategory names no runtime_path or no skills_dir"
}

@test "a harness without a skill the suite hides is refused" {
  mv "$harness/skills/chief" "$harness/skills/renamed"

  refused_with reviewer "harness-dry-run: no such directory to hide from an eval turn: $harness/skills/chief"
}

@test "a harness without a program the suite hides is refused" {
  rm "$BATS_TEST_TMPDIR/chief/bin/chief"

  refused_with reviewer "harness-dry-run: the harness has no chief to hide from an eval turn"
}

@test "a wall that hides nothing is refused, and nothing stays behind" {
  fake_wall leaks

  refused_with first-call "harness-dry-run: the wall hides nothing: a file planted outside the trial can be read inside"

  [ -z "$(ls -A "$TMPDIR")" ]
  [ -z "$(ls -A "$out")" ]
}

@test "a wall that does not start is refused, not taken for one that hides" {
  stub bwrap 'echo "bwrap: no namespaces here" >&2; exit 1'

  refused_with first-call "bwrap: no namespaces here"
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
  a_case first-call c 'running=$HOME/.claude-kategory/running me=${PWD##*/}
mkdir -p "$running"; touch "$running/$me"
until set -- "$running"/*; [[ $# -ge 6 || -e $running.full ]]; do sleep 0.05; done
touch "$running.full"; sleep 0.5
set -- "$running"/*; echo $# >count
mv "$running/$me" .; clean'

  run eval_run first-call 8

  [ "${#lines[@]}" -eq 8 ]
  [ "$(cat "$TMPDIR"/*/count | sort -n | tail -n 1)" = 6 ]
  [ "$(jq -s length "$out"/c/8/act.jsonl)" -eq 3 ]
}

@test "a failed seed ends the run with its stderr and leaves no trial running" {
  a_case first-call a 'init; touch started; sleep 1000'
  a_case first-call b clean
  echo 'for ((i = 0; i < 400; i++)); do [[ -z $(ls "$3"/../*/started 2>/dev/null) ]] || break; sleep 0.05; done
echo "the seed says why" >&2; exit 3' >"$BATS_TEST_TMPDIR/evals/first-call/b/seed"

  run --separate-stderr eval_run first-call

  [ "$status" -eq 1 ]
  [[ $stderr == *"the seed of $BATS_TEST_TMPDIR/evals/first-call/b act failed:"*"the seed says why"* ]]
  wait_until no_client_runs
}

@test "an interrupted run leaves no trial running" {
  a_case first-call c 'init; touch started; sleep 1000'
  in_background eval_run first-call
  a_client_started() { [ -e "$(echo "$TMPDIR"/*/started)" ]; }
  wait_until a_client_started

  stop_background

  wait_until no_client_runs
}
