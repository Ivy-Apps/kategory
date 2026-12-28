#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2030,SC2031,SC2154,SC2312 # a stub's body expands when the stub runs; eval_setup sets the paths; run sets output and stderr in the test's own shell; a masked failure fails the assertion around it
# The eval command end to end: a checkout with one suite of one case, the real
# grader, and for each commit a harness of its own whose agents pass as often
# as the test says. What the runner does with a turn is eval.bats.

load ../../tools/shell-check/test_helper
load probe-test-helper
load probe-eval-test-helper

setup_file() {
  find_runtime_shell
  if [[ -z ${HARNESS_EVAL-} ]]; then
    local drv
    drv=$(nix eval --raw "$BATS_TEST_DIRNAME/../..#state.harnessEval" \
      --apply 'path: builtins.head (builtins.attrNames (builtins.getContext path))')
    HARNESS_EVAL=$(nix build --no-link --print-out-paths "$drv^out")/bin/harness-eval
  fi
  export HARNESS_EVAL
}

setup() {
  eval_setup
  fake_wall hides
  export eval_tools harness_eval=$HARNESS_EVAL
  export HOME="$BATS_TEST_TMPDIR/home" XDG_STATE_HOME="$BATS_TEST_TMPDIR/state"
  config="$XDG_STATE_HOME/harness-dry-run/config"
  mkdir -p "$HOME" "$config"
  echo '{}' >"$config/.credentials.json"
  git config --global user.name eval-test
  git config --global user.email eval-test@example.invalid

  # On origin/main the suite and its baseline, then a commit of the branch.
  repo="$BATS_TEST_TMPDIR/repo"
  git init -q "$repo"
  cd "$repo" || return 1
  evals=apps/harness-dry-run/evals
  suite="$repo/$evals/first-call"
  a_case spawn 'init; act; result success false'
  echo '{"accept":[{"run":"state brief"}],"bad":[{"run":"state answer"}]}' >"$suite/spawn/case.json"
  mkdir kernel docs
  echo v1 >kernel/advice
  echo v1 >docs/a.md
  commit "The suite"
  write_baseline 12
  commit "Save the baseline"
  git update-ref refs/remotes/origin/main HEAD
  start=$(git rev-parse HEAD)
  echo v2 >kernel/advice
  commit "Reword the advice"
  head=$(git rev-parse HEAD)

  # nix prints the harness a test made for the commit asked for, once
  # on-build, if there is one, has run.
  builds="$BATS_TEST_TMPDIR/builds"
  cat >"$BATS_TEST_TMPDIR/build" <<'STUB'
repo=$1 dir=$2
shift 2
rev=${*: -1} rev=${rev#*rev=} rev=${rev%#*}
[[ $* == "build --no-link --print-out-paths git+file://$repo?rev=$rev#harness-dry-run-harness" ]] || exit 9
echo "$rev" >>"$dir/builds"
if [[ -e $dir/on-build ]]; then . "$dir/on-build"; fi
if [[ ! -d $dir/harness.$rev ]]; then
  echo "this commit does not build" >&2
  exit 1
fi
echo "$dir/harness.$rev"
STUB
  stub nix "exec '$BASH' '$BATS_TEST_TMPDIR/build' '$repo' '$BATS_TEST_TMPDIR' \"\$@\""

  assemble_cli
}

commit() {
  git add -A
  git commit -q -m "$1"
}

# A baseline of the committed suite, whose case passed $1 of 12 trials.
write_baseline() {
  jq -n --argjson pass "$1" --arg commit "$(git rev-parse HEAD)" \
    --arg tree "$(git rev-parse "HEAD:$evals/first-call")" '{
    suite: "first-call", mainCommit: $commit, model: "claude-haiku-5-5", client: "2.1.357",
    casesTree: $tree, graderVersion: 1,
    cases: [{id: "spawn", pass: $pass, fail: (12 - $pass), error: 0}],
    tokens: {input: 3, cacheRead: 1, cacheWrite: 1, output: 1}}' >"$evals/first-call.json"
}

# The harness of commit $1, whose agents do $2.
harness_doing() {
  make_harness "$BATS_TEST_TMPDIR/harness.$1" "$BATS_TEST_TMPDIR/tmux" "act() { $2; }"
}

# The harness of commit $1, $2 of whose agents take the right call, the rest
# the wrong one.
harness_passing() {
  mkdir "$BATS_TEST_TMPDIR/agents.$1"
  harness_doing "$1" "local n=1
until mkdir '$BATS_TEST_TMPDIR/agents.$1/'\$n 2>/dev/null; do n=\$((n + 1)); done
if ((n <= $2)); then runs 'state brief'; else runs 'state answer'; fi"
}

last_line() { echo "${lines[-1]}"; }

# The one run dir.
run_dir() {
  local dirs=("$TMPDIR"/*)
  # errexit is off in the callers' $(...).
  [ "${#dirs[@]}" -eq 1 ] || return 1
  echo "${dirs[0]}"
}

# --- the comparison

@test "with no significant change only HEAD runs, 12 turns a case, and the report is all of stdout" {
  harness_passing "$head" 12

  run -0 --separate-stderr harness_dry_run eval first-call

  [[ ${lines[0]} == "model: claude-haiku-5-5"* ]]
  [[ $(last_line) == "no significant change seen: 12 to 12 of 12"* ]]
  [ "$(cat "$builds")" = "$head" ]
  local dir trials
  dir=$(run_dir)
  trials=("$dir"/head/spawn/*)
  [ "${#trials[@]}" -eq 12 ]
  [ "$(jq -r '.mainCommit, .casesTree' "$dir/head/meta.json")" = "$start
$(git rev-parse "HEAD:$evals/first-call")" ]
  [[ $stderr == *"$head into $dir/head"*"spawn/12/act ended"* ]]
  # The turns' worlds are gone.
  [ "$(ls "$dir")" = "baseline.json
cases
head
report" ]
}

@test "a significant change runs the branch's start on the same cases, and the last line is the verdict of both" {
  harness_passing "$head" 4
  harness_passing "$start" 12

  run -0 --separate-stderr harness_dry_run eval first-call

  [[ $output == *"significant change: worse than the baseline"* ]]
  [[ $(last_line) == "confirmed: worse than the baseline of "*" and the branch's start ${start:0:7} on these cases" ]] || fail "$output"
  [ "$(cat "$builds")" = "$head
$start" ]
  local dir
  dir=$(run_dir)
  cmp "$dir/head/meta.json" "$dir/start/meta.json"
  [[ $stderr == *"$head into $dir/head"*"spawn/12/act ended"*"$start into $dir/start"*"spawn/12/act ended"* ]]
}

@test "a change that the branch's start shows too is not confirmed" {
  harness_passing "$head" 4
  harness_passing "$start" 4

  run -0 --separate-stderr harness_dry_run eval first-call

  [[ $(last_line) == "not confirmed: worse than the baseline"* ]]
}

# Expects the first verdict kept, not confirmed, with $1 as the reason.
start_not_measured() {
  harness_passing "$head" 4
  run -0 --separate-stderr harness_dry_run eval first-call
  [[ $(last_line) == "not confirmed: the branch's start could not be measured."*"significant change: worse than the baseline of "*" on these cases" ]] || fail "$output"
  [[ $stderr == *"$1"* ]] || fail "stderr: $stderr"
}

@test "a branch's start that does not build keeps the first verdict, not confirmed" {
  start_not_measured "this commit does not build"
}

@test "a branch's start that fails to seed keeps the first verdict, not confirmed" {
  # The seed runs on the harness's runtime, where only HEAD's has this program.
  echo 'type -P seeds >/dev/null || { echo "the seed says why" >&2; exit 3; }' >"$suite/spawn/seed"
  commit "A case that the start cannot seed"
  write_baseline 12
  commit "Its baseline"
  head=$(git rev-parse HEAD)
  harness_passing "$start" 12
  mkdir -p "$BATS_TEST_TMPDIR/harness.$head/bin"
  ln -s "$(type -P true)" "$BATS_TEST_TMPDIR/harness.$head/bin/seeds"

  start_not_measured "the seed says why"
}

@test "a branch's start with too many errors keeps the first verdict, not confirmed" {
  harness_doing "$start" "exit 1"

  start_not_measured "12 of 12 trials of this run ended in an error"
}

@test "a significant change on the branch's start itself is not confirmed, and runs no second time" {
  git checkout -q --detach "$start"
  harness_passing "$start" 4

  run -0 --separate-stderr harness_dry_run eval first-call

  [[ $(last_line) == "not confirmed: HEAD is itself the branch's start, so there is no second commit to compare with."*"significant change: worse than the baseline of "*" on these cases" ]] || fail "$output"
  [ "$(cat "$builds")" = "$start" ]
}

@test "a run with too many errors cannot be compared, and the start does not run" {
  harness_doing "$head" "exit 1"

  run -3 --separate-stderr harness_dry_run eval first-call

  [[ $(last_line) == "cannot compare: "* ]]
  [ "$(cat "$builds")" = "$head" ]
}

@test "a HEAD that does not build ends the run with 1 and no verdict" {
  run -1 --separate-stderr harness_dry_run eval first-call

  [ "$output" = "" ]
  [[ $stderr == *"this commit does not build"* ]]
}

@test "an edit of a case while the run goes on changes nothing in it" {
  harness_passing "$head" 12
  echo "echo '{}' >'$suite/spawn/case.json'; echo 'exit 1' >'$suite/seed.sh'" >"$BATS_TEST_TMPDIR/on-build"

  run -0 --separate-stderr harness_dry_run eval first-call

  [[ $(last_line) == "no significant change seen: 12 to 12 of 12"* ]]
}

@test "a switch to a branch without the baseline while the run goes on changes nothing in it" {
  harness_passing "$head" 12
  echo "git -C '$repo' checkout -q --detach '$start~1'" >"$BATS_TEST_TMPDIR/on-build"

  run -0 --separate-stderr harness_dry_run eval first-call

  [ ! -e "$evals/first-call.json" ]
  [[ $(last_line) == "no significant change seen: 12 to 12 of 12"* ]] || fail "$stderr"
}

@test "the commits to kernel/ and frontend/ since the baseline are named" {
  echo v2 >docs/a.md
  commit "Another doc"
  harness_passing "$(git rev-parse HEAD)" 12

  run -0 --separate-stderr harness_dry_run eval first-call

  [[ $stderr == *"Reword the advice"* ]]
  [[ $stderr != *"Another doc"* ]]
}

@test "a baseline's commit that this clone lacks is said and ends nothing" {
  jq '.mainCommit = ("a" * 40)' "$evals/first-call.json" >"$BATS_TEST_TMPDIR/other"
  mv "$BATS_TEST_TMPDIR/other" "$evals/first-call.json"
  commit "A baseline from elsewhere"
  harness_passing "$(git rev-parse HEAD)" 12

  run -0 --separate-stderr harness_dry_run eval first-call

  [[ $stderr == *"does not have the baseline's commit aaaaaaa"* ]]
}

# --- the baseline

@test "--save writes the baseline of a later run, and says when it measured another commit than it names" {
  git rm -q "$evals/first-call.json"
  commit "No baseline"
  head=$(git rev-parse HEAD)
  harness_passing "$head" 5

  run -0 --separate-stderr harness_dry_run eval first-call --save

  [ "$output" = "saved $repo/$evals/first-call.json" ]
  [[ $stderr == *"will name $start but measure $head"* ]]
  [ "$(jq -c '[.mainCommit, .cases[0].pass]' "$evals/first-call.json")" = "[\"$start\",5]" ] || fail_showing "$evals/first-call.json" "another baseline"

  commit "Save the baseline"
  harness_passing "$(git rev-parse HEAD)" 5
  run -0 --separate-stderr harness_dry_run eval first-call
  [[ $(last_line) == "no significant change seen: 5 to 5 of 12"* ]]
}

@test "--save refuses a run with too many errors and keeps the old baseline" {
  harness_doing "$head" "exit 1"

  run -3 --separate-stderr harness_dry_run eval first-call --save

  [[ $output == "not saved: 12 of 12 trials"* ]]
  git diff --exit-code
}

# --- refusals, all before a build

# Expects exit $1 before any build or run dir, with $2 on stderr, for the
# arguments after them.
refused() {
  run --separate-stderr harness_dry_run "${@:3}"
  [ "$status" -eq "$1" ] || fail "status $status: $stderr"
  [[ $stderr == *"$2"* ]] || fail "stderr: $stderr"
  [ "$output" = "" ]
  [ ! -e "$builds" ]
  [ -z "$(ls -A "$TMPDIR")" ]
}

@test "bad usage is refused" {
  local args
  for args in "eval" "eval first-call --nope" "eval first-call --save more"; do
    # shellcheck disable=SC2086 # each case is its words
    refused 2 "[--detach] eval <suite> [--save]" $args
  done
}

@test "a suite that is not there is refused with the ones there are" {
  local args
  for args in "eval second-call" "eval ../evals/first-call" "--detach eval second-call"; do
    # shellcheck disable=SC2086 # each case is its words
    refused 2 "There are: first-call" $args
  done
}

@test "a tracked change not committed is refused by name" {
  echo v2 >docs/a.md

  refused 2 docs/a.md eval first-call
  refused 2 docs/a.md eval first-call --save
}

@test "a file in the suite that git does not track is refused by name, whatever the user's config hides" {
  git config status.showUntrackedFiles no
  mkdir "$suite/new"
  echo '{}' >"$suite/new/case.json"

  refused 2 first-call/new/case.json eval first-call

  echo case.json >.git/info/exclude
  refused 2 first-call/new/ eval first-call
}

@test "with no login it is refused" {
  rm "$config/.credentials.json"

  refused 1 "harness-dry-run login" eval first-call
}

@test "with no commit shared with origin/main it is refused" {
  git update-ref -d refs/remotes/origin/main

  refused 1 origin/main eval first-call
}

@test "with no baseline it is refused with the command that saves one" {
  git rm -q "$evals/first-call.json"
  commit "No baseline"

  refused 3 "no baseline yet" eval first-call
  refused 3 "nix run .#harness-dry-run -- eval first-call --save" --detach eval first-call
}

@test "a baseline of other cases is refused" {
  echo '# another seed' >>"$suite/seed.sh"
  commit "Change the seed"

  refused 3 "made on other cases" eval first-call
}

# --- a run that is stopped, and one in the background

# In the shell that in_background starts, so that its pid is the command's.
eval_in_place() { exec "$BATS_TEST_TMPDIR/harness-dry-run" eval first-call; }

# Sends signal $1 to the command, which holds the lock, and expects its exit
# code $2 and a free lock.
stopped_by() {
  local pid=${background[-1]} code=0
  if flock -n "$config/.lock" true; then fail "the lock was never taken"; fi
  kill "-$1" "$pid"
  wait "$pid" || code=$?
  [ "$code" -eq "$2" ] || fail "exit $code"
  flock -n "$config/.lock" true || fail "the lock is held"
}

a_turn_started() { ls "$TMPDIR"/*/*/*/started; }

no_turn_runs() { ! pgrep -f "$BATS_TEST_TMPDIR/harness\."; }

@test "TERM or HUP during the turns leaves no turn running and the lock free" {
  local signal
  harness_doing "$head" 'touch started; sleep 1000'
  for signal in TERM:143 HUP:129; do
    in_background eval_in_place
    wait_until a_turn_started

    stopped_by "${signal%:*}" "${signal#*:}"

    wait_until no_turn_runs
    rm -r "${TMPDIR:?}"/*
  done
}

@test "TERM during the build leaves the lock free, though the build lives on" {
  cat >"$BATS_TEST_TMPDIR/on-build" <<'BUILD'
echo $$ >"$dir/pid"
touch "$dir/building"
wait_for "$dir/go"
BUILD
  in_background eval_in_place
  wait_for "$BATS_TEST_TMPDIR/building"
  local build
  build=$(cat "$BATS_TEST_TMPDIR/pid")

  stopped_by TERM 143

  alive "$build"
  touch "$BATS_TEST_TMPDIR/go"
  wait_until dead "$build"
}

@test "a detached eval leaves its report in the log, and wait exits with its status" {
  harness_passing "$head" 12
  # Bats's own fd 3 stays out of the run, or bats would wait on it.
  detached() { harness_dry_run --detach eval first-call 3>&-; }

  run -0 --separate-stderr detached
  local dir
  dir=$(run_dir)
  [[ $output == *"run dir $dir"* ]]
  run -0 --separate-stderr harness_dry_run wait "$dir"

  [ "$output" = "ended: 0" ]
  [[ $(tail -n 1 "$dir/log") == "no significant change seen: "* ]]
  [ -e "$dir/head/meta.json" ]
}
