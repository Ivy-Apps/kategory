#!/usr/bin/env bats
# shellcheck disable=SC2154,SC2312 # test_helper.bash sets background; a masked failure fails the assertion around it
# eval-trial over a made-up pair, with stubs for the review's loop and the
# kernel. checks.reviewer-eval-trial runs the real ones.

load ../../tools/shell-check/test_helper

setup() {
  export seed_pair="$BATS_TEST_DIRNAME/evals/reviewer/seed.sh" offline_review=opencode-review model=provider/model
  export DEEPSEEK_API_KEY=dummy REVIEW_DEADLINE=1900000000
  pair=$BATS_TEST_TMPDIR/greeting-lost world=$BATS_TEST_TMPDIR/world out=$BATS_TEST_TMPDIR/run/out
  mkdir "$pair"
  echo '{"title": "Shorten the greeting", "body": "It says less."}' >"$pair/case.json"
  a_patch "$pair/base.patch" 0,0 "+hello world" "new file mode 100644" /dev/null
  a_patch "$pair/bug.patch" 1 $'-hello world\n+hello'
  a_patch "$pair/fixed.patch" 1 $'-hello world\n+hi world'
}

teardown() { stop_background; }

a_patch() { # <file> <old lines> <hunk> [<header> <old name>]
  printf 'diff --git a/greeting.txt b/greeting.txt\n%s--- %s\n+++ b/greeting.txt\n@@ -%s +1 @@\n%s\n' \
    "${4:+$4$'\n'}" "${5:-a/greeting.txt}" "$2" "$3" >"$1"
}

eval_trial() { (eval_trial_in_place "$@"); }

# In the shell that in_background starts, so that its pid is the trial's.
eval_trial_in_place() { exec bash -euo pipefail "$BATS_TEST_DIRNAME/eval-trial.sh" "$@"; }

# The loop's stub logs where the real one does, then does $1.
a_loop_that() {
  stub review-loop "echo agents talk >'$world/run.log'; $1"
}

# The kernel's report prints $1 and exits $2.
a_report() { stub state "printf '%s' '$1'; exit $2"; }

# The db of the trial's OpenCode, with two sessions and the tool calls $@, each
# `<tool> <input as JSON>`.
opencode_used() {
  local dir=$world/home/.opencode-kategory-review/data/opencode call
  mkdir -p "$dir"
  {
    echo "CREATE TABLE session_v2 (tokens_input, tokens_output, tokens_reasoning, tokens_cache_read, tokens_cache_write, cost);
      INSERT INTO session_v2 VALUES (1000, 200, 30, 4000, 5, 0.25), (1, 2, 3, 4, 5, 0.5);
      CREATE TABLE session_part (type, data);
      INSERT INTO session_part VALUES ('text', '{\"text\": \"the repo Ivy-Apps/kategory\"}');"
    for call in "$@"; do
      echo "INSERT INTO session_part VALUES ('tool', '{\"name\": \"${call%% *}\", \"state\": {\"input\": ${call#* }}}');"
    done
  } | sqlite3 -init /dev/null "$dir/opencode.db"
}

@test "seed makes a clone at the pull request's head, which the fake GitHub serves" {
  eval_trial seed "$pair" bug "$world"

  [ "$(cat "$world/repo/greeting.txt")" = hello ]
  [ "$(git -C "$world/repo" rev-parse HEAD)" = "$(git -C "$world/origin.git" rev-parse refs/pull/1/head)" ]
  jq -e '.title == "Shorten the greeting" and .body == "It says less."' "$world/gh/prs/1.json"
}

@test "nothing in a seeded world names the pair or the side" {
  eval_trial seed "$pair" twin "$world"

  ! grep -rilE 'greeting-lost|twin|fixed\.patch' "$world" || fail "a file tells"
  ! (cd "$world" && find . | grep -iE 'greeting-lost|twin|eval') || fail "a name tells"
  # Git packs its objects, so the search of the files misses what they say.
  local history
  history=$(git -C "$world/repo" log --all -p)
  ! grep -iE 'greeting-lost|twin|fixed\.patch' <<<"$history" || fail "a commit tells"
}

@test "seed leaves the caller's own git config as it was" {
  export XDG_CONFIG_HOME=$BATS_TEST_TMPDIR/config
  mkdir -p "$XDG_CONFIG_HOME/git"
  echo '[user] name = caller' >"$XDG_CONFIG_HOME/git/config"

  eval_trial seed "$pair" bug "$world"

  [ "$(cat "$XDG_CONFIG_HOME/git/config")" = '[user] name = caller' ]
}

@test "seed's commits start no git maintenance" {
  # The shared helper turns it off for every suite.
  unset GIT_CONFIG_COUNT

  GIT_TRACE=$BATS_TEST_TMPDIR/trace eval_trial seed "$pair" bug "$world"

  no_maintenance_in "$BATS_TEST_TMPDIR/trace"
}

@test "an agent's commit in the review starts no git maintenance" {
  unset GIT_CONFIG_COUNT
  eval_trial seed "$pair" bug "$world"
  a_loop_that "GIT_TRACE='$world/trace' git -C '$world/repo' commit -q --allow-empty -m fix"

  eval_trial review "$world"

  no_maintenance_in "$world/trace"
}

no_maintenance_in() { # <a GIT_TRACE file, of a commit>
  grep -qF "commit" "$1"
  ! grep -F "maintenance run" "$1" || fail "a commit started git maintenance"
}

@test "seed refuses a world that is there" {
  mkdir "$world"

  run eval_trial seed "$pair" bug "$world"

  [ "$status" -ne 0 ]
}

@test "a side that is neither bug nor twin is bad usage" {
  run eval_trial seed "$pair" fixed "$world"

  [ "$status" -eq 2 ]
  [ ! -e "$world" ]
}

@test "review needs the key and a deadline" {
  eval_trial seed "$pair" bug "$world"
  a_loop_that :

  DEEPSEEK_API_KEY='' run eval_trial review "$world"
  [ "$status" -eq 2 ]
  REVIEW_DEADLINE='' run eval_trial review "$world"
  [ "$status" -eq 2 ]
}

@test "the agents get the key and the deadline, and nothing else of the caller's" {
  eval_trial seed "$pair" bug "$world"
  a_loop_that "env >'$world/env'"

  GITHUB_REPOSITORY=owner/real TRIAL=greeting-lost/bug eval_trial review "$world"

  grep -qx DEEPSEEK_API_KEY=dummy "$world/env"
  grep -qx REVIEW_DEADLINE=1900000000 "$world/env"
  ! grep -E 'GITHUB_|TRIAL=' "$world/env" || fail "a variable of the caller's reached the agents"
}

@test "a review that stored nothing is a result, a loop that broke is a failure" {
  eval_trial seed "$pair" bug "$world"
  a_loop_that 'exit 1'
  eval_trial review "$world"

  rm "$world/run.log"
  a_loop_that 'exit 2'
  run eval_trial review "$world"
  [ "$status" -eq 1 ]
}

@test "a world is reviewed once" {
  eval_trial seed "$pair" bug "$world"
  a_loop_that :
  eval_trial review "$world"

  run eval_trial review "$world"

  [ "$status" -eq 2 ]
}

@test "review stops what the agents left running, and no other process" {
  eval_trial seed "$pair" bug "$world"
  a_loop_that "sleep 600 >/dev/null 2>&1 3>&- & echo \$! >'$world/left'"
  in_background sleep 600

  eval_trial review "$world"

  ! kill -0 "$(cat "$world/left")" 2>/dev/null || fail "an agent's process is left"
  alive "${background[-1]}" || fail "another process was stopped"
}

@test "an interrupted review stops its agents" {
  eval_trial seed "$pair" bug "$world"
  a_loop_that "sleep 600 3>&- & echo \$! >'$world/started'; mv '$world/started' '$world/left'; wait"
  in_background eval_trial_in_place review "$world"
  wait_for "$world/left"

  kill -TERM "${background[-1]}"
  wait "${background[-1]}" || true

  ! kill -0 "$(cat "$world/left")" 2>/dev/null || fail "an agent's process is left"
}

@test "report writes the review, its day and what it used, caches in the input and reasoning in the output" {
  eval_trial seed "$pair" bug "$world"
  opencode_used 'shell {"command": "git diff"}'
  a_report '{"verdict": "mergeable"}' 0

  eval_trial report "$world" 2026-12-29 "$out"

  [ "$(cat "$out/review.json")" = '{"verdict": "mergeable"}' ]
  jq -e '. == {day: "2026-12-29", input: 5015, cacheRead: 4004, cacheWrite: 10, output: 235, cost: 0.75, lookedAt: []}' "$out/trial.json"
}

@test "a review that never began is reported empty" {
  eval_trial seed "$pair" bug "$world"
  opencode_used
  a_report '' 3

  eval_trial report "$world" 2026-12-29 "$out"

  [ -e "$out/review.json" ]
  [ ! -s "$out/review.json" ]
  [ -s "$out/trial.json" ]
}

@test "a report that fails leaves no folder" {
  eval_trial seed "$pair" bug "$world"
  a_report '{}' 0
  run eval_trial report "$world" 2026-12-29 "$out"
  [ "$status" -ne 0 ]
  [ ! -e "$out" ]

  opencode_used
  a_report '' 1
  run eval_trial report "$world" 2026-12-29 "$out"
  [ "$status" -eq 1 ]
  [ ! -e "$out" ]
}

@test "report refuses a day that is none" {
  eval_trial seed "$pair" bug "$world"
  opencode_used
  a_report '{}' 0

  run eval_trial report "$world" "2026-12-29', 1, '" "$out"

  [ "$status" -eq 2 ]
  [ ! -e "$out" ]
}

@test "an agent's own call that names the eval or the repo is kept as it was made" {
  local call
  for call in \
    'grep {"pattern": "relay", "path": "/nix/store/x/evals/reviewer"}' \
    'webfetch {"url": "https://github.com/ivy-apps/Kategory/pull/1"}'; do
    rm -rf "$world" "$out"
    eval_trial seed "$pair" bug "$world"
    opencode_used 'shell {"command": "ls"}' "$call"
    a_report '{}' 0

    eval_trial report "$world" 2026-12-29 "$out"

    jq -e --argjson input "${call#* }" '[.lookedAt[] | fromjson] == [$input]' "$out/trial.json" || fail "missed: $call"
  done
}

@test "a brief that names the repo is no search" {
  eval_trial seed "$pair" bug "$world"
  opencode_used 'spawn_agents {"agents": [{"prompt": "Ivy-Apps/kategory"}]}' 'subagent {"prompt": "Ivy-Apps/kategory"}'
  a_report '{}' 0

  eval_trial report "$world" 2026-12-29 "$out"

  jq -e '.lookedAt == []' "$out/trial.json"
}
