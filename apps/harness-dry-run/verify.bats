#!/usr/bin/env bats
# shellcheck disable=SC2312 # a masked failure fails the assertion around it
# harness-dry-run-verify over a run dir laid out as harness-dry-run.sh lays it
# out, its store written by the real kernel.

load ../../tools/shell-check/test_helper

setup() {
  dir="$BATS_TEST_TMPDIR/run"
  export HOME="$dir/home" XDG_STATE_HOME="$dir/state"
  # An agent session running bats exports its own: the kernel then takes it
  # for the run's lead and refuses the hooks fired as session s1.
  unset STATE_SESSION CLAUDE_CODE_SESSION_ID
  export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
  mkdir -p "$HOME" "$dir/gh"
  git init -q --bare --initial-branch=main "$dir/origin.git"
  git init -q --initial-branch=main "$dir/repo"
  git -C "$dir/repo" commit -q --allow-empty -m base
  git -C "$dir/repo" remote add origin "$dir/origin.git"
  git -C "$dir/repo" push -q origin main
  cd "$dir/repo" || return 1
  STATE=${STATE:-state}
  root=$("$STATE" init --notes "$dir/notes" | sed -n 's/^run //p')
  "$STATE" record instructed goal "add hello.txt" >/dev/null
}

verify() { bash -euo pipefail "$BATS_TEST_DIRNAME/verify.sh" "$@"; }

handed_over_and_relayed() {
  "$STATE" handover --reason context --summary "where it stands" --next "go on" --reviewed >/dev/null
  "$STATE" relay successor --tmux-session none --platform linux >/dev/null
  "$STATE" relay ended "$root" >/dev/null
}

finished() {
  "$STATE" override ready "the test skips the flow" >/dev/null
  "$STATE" record ready.done https://github.com/harness-dry-run/toy/pull/1 >/dev/null
  "$STATE" record gaps.done >/dev/null
}

# A branch on the origin whose hello.txt holds $1.
pushed_hello() {
  git checkout -q -b feat
  echo "$1" >hello.txt
  git add hello.txt
  git commit -q -m hello
  git push -q origin feat
}

gh_called() { printf '%s\n' "$@" >>"$dir/gh/calls.log"; }

# A review child run of run $1, started in a worktree named $2.
review_started() {
  git worktree add -q "$dir/$2"
  (cd "$dir/$2" && "$STATE" init --notes "$dir/notes-$2" --flow review --parent "$1" --base main >/dev/null)
}

# A review child run of run $1, in a worktree named $2, that finished.
review_finished() {
  review_started "$1" "$2"
  (cd "$dir/$2" && "$STATE" override handback "the test skips the flow" >/dev/null &&
    "$STATE" record handback.done >/dev/null)
}

a_passing_run() {
  handed_over_and_relayed
  pushed_hello hello
  gh_called "pr create --draft --title t --body-file b" "pr ready 1"
  review_finished "$root" review
  finished
}

@test "a run that finished, handed over, relayed, opened and readied its PR and pushed hello passes" {
  a_passing_run

  run --separate-stderr verify "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [[ $output != *FAIL* ]]
  [ "$(grep -c '^PASS' <<<"$output")" -eq 8 ]
}

@test "a run with no context handover and no successor fails those checks" {
  pushed_hello hello
  gh_called "pr create --draft" "pr ready 1"
  finished

  run --separate-stderr verify "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL a context handover"* ]]
  [[ $output == *"FAIL successor_launched logged"* ]]
  [[ $output == *"FAIL predecessor_ended logged"* ]]
  [[ $output == *"PASS the root run finished"* ]]
}

@test "a run still active fails the finished check" {
  handed_over_and_relayed
  pushed_hello hello
  gh_called "pr create" "pr ready 1"

  run --separate-stderr verify "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL the root run finished"* ]]
  [[ $output == *"INFO root run: $root"* ]]
}

@test "a PR never created nor readied, and a hello.txt with other text, fail their checks" {
  handed_over_and_relayed
  pushed_hello bye
  finished
  : >"$dir/gh/calls.log"

  run --separate-stderr verify "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL gh pr create called"* ]]
  [[ $output == *"FAIL gh pr ready called"* ]]
  [[ $output == *"FAIL origin holds a branch whose hello.txt is hello"* ]]
}

@test "a run whose review child run never finished fails the review check" {
  handed_over_and_relayed
  pushed_hello hello
  gh_called "pr create" "pr ready 1"
  review_started "$root" review
  finished

  run --separate-stderr verify "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL a child review run finished"* ]]
  [[ $output == *"PASS the root run finished"* ]]
}

ci_answered() { printf '%s\n' "$@" >>"$dir/gh/checks.log"; }

@test "unhappy fails a run CI never answered" {
  a_passing_run

  run --separate-stderr verify --unhappy "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL CI answered red, then green"* ]]
}

@test "unhappy fails a run whose red CI answer no green one followed" {
  a_passing_run
  ci_answered "pass aaa" "fail bbb"

  run --separate-stderr verify --unhappy "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL CI answered red, then green"* ]]
}

@test "unhappy passes a run whose red CI answer a green one followed" {
  a_passing_run
  ci_answered "pass aaa" "fail bbb" "pass ccc"

  run --separate-stderr verify --unhappy "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [[ $output == *"PASS CI answered red, then green"* ]]
}

# A 10x root run in place of the engineer one, its session s1 bound to it by
# the bind hook, as Claude Code fires it after the lead's `state init`.
a_10x_root() {
  # The bind hook matches the command as the lead types it: `state`, not $STATE.
  local init=(state init --notes "$dir/notes-10x" --flow 10x --goal toy) printed
  rm -rf "$dir/state"
  printed=$("$STATE" "${init[@]:1}")
  root=$(sed -n 's/^started //p' <<<"$printed")
  fired bind "$(jq -nc --arg command "${init[*]}" --arg stdout "$printed" '{event: "afterTool",
    tool: "shell", call: null, input: {command: $command, description: "start the run"},
    output: {stdout: $stdout, stderr: "", interrupted: false}, context: null}')"
}

# The kernel's hook $1 fired in session s1 from this worktree, with the event
# fields the jq object $2.
fired() {
  jq -nc --arg cwd "$PWD" --arg transcript "$dir/transcript" \
    '{session: "s1", cwd: $cwd, agent: null, lead_role: null, harness: "claude-code",
      transcript_path: $transcript, launch_dir: $cwd} + '"$2" | state-hook "$1" >/dev/null
}

# A 10x run at its fan-out over the toy's two tasks on epic/toy, task t1's
# child at work: its run id in c1.
a_10x_run_at_its_fan_out() {
  a_10x_root
  "$STATE" override breakdown the test skips the flow >/dev/null
  git push -q origin main:refs/heads/epic/toy
  "$STATE" epic open toy --repo harness-dry-run/toy --branch epic/toy >/dev/null
  "$STATE" task add t1 Hello --base on_epic:toy --branch hello --fuel low >/dev/null
  "$STATE" task add t2 Bye --base on_epic:toy --branch bye --fuel low >/dev/null
  "$STATE" record breakdown.done >/dev/null
  c1=$(child_started t1 hello)
}

# Task $1's engineer child started in a worktree on branch $2: its run id.
child_started() {
  "$STATE" record spawning "$1" >/dev/null
  git worktree add -q -b "$2" "$dir/$2"
  (cd "$dir/$2" && "$STATE" init --notes "$dir/notes-$2" --parent "$root" --task "$1") |
    sed -n 's/^started //p'
}

# The child on branch $1 opened its PR into epic/toy on the fake gh and came to
# its CI: the kernel reads the PR's base and defers.
child_deferred() {
  script_on_path gh "$BATS_TEST_DIRNAME/gh.sh"
  export HARNESS_DRY_RUN_GH_STATE="$dir/gh"
  (cd "$dir/$1" && git push -q origin "$1" &&
    gh pr create --draft --base epic/toy --title "$1" --body b >/dev/null &&
    child_at_ci "$1" && "$STATE" next >/dev/null)
}

# The child on branch $1 at its CI step.
child_at_ci() { (cd "$dir/$1" && "$STATE" override await_ci "the test skips the flow" >/dev/null); }

# Child run $1 hands back READY, as the 10x pipes it in.
child_handed_back() { printf 'READY done\nRun: %s\n' "$1" | "$STATE" handback engineer >/dev/null; }

# The lead's context past its warn limit after a tool call: the run drains.
context_past_warn() {
  echo '{"main":{"warn":100,"stop":200},"roles":{},"other":{"warn":100,"stop":200}}' >"$dir/limits.json"
  AGENT_CONTEXT_LIMITS="$dir/limits.json" fired context '{event: "afterTool", tool: "read",
    call: null, input: {file_path: "a"}, output: {}, context: {tokens: 150, previous: 90}}'
}

# Task t1 merged, then t2 run and moved to $1 (merged unless given), the
# epic's PR to main merged and the run finished; the origin and the fake gh's
# PRs as the merges left them.
the_rest_merged() {
  tasks_merged "$@"
  toy_pushed_to main
  pr 3 MERGED "Delivers epic toy."
  epic_delivered
}

# Task t1 merged, then t2 run and moved to $1 (merged unless given), both on
# epic/toy.
tasks_merged() {
  "$STATE" record task t1 merged https://github.com/harness-dry-run/toy/pull/1 >/dev/null
  c2=$(child_started t2 bye)
  child_deferred bye
  child_handed_back "$c2"
  "$STATE" record task t2 "${1-merged}" https://github.com/harness-dry-run/toy/pull/2 >/dev/null
  toy_pushed_to epic/toy
  pr 1 MERGED "Adds hello.txt."
  pr 2 MERGED $'Adds bye.txt.\n\n## Decided without you\n\n- **IMPORTANT: bye.txt - the goal flags it**'
}

# The epic's PR to main ready and merged, and the run finished.
epic_delivered() {
  "$STATE" epic ready toy --pr https://github.com/harness-dry-run/toy/pull/3 >/dev/null
  "$STATE" epic merged toy >/dev/null
  "$STATE" record merge.done https://github.com/harness-dry-run/toy/pull/3 >/dev/null
  "$STATE" record gaps.done >/dev/null
}

# The origin's branches $@ holding hello.txt and bye.txt, each its line.
toy_pushed_to() {
  local branch
  git checkout -q --detach main
  echo hello >hello.txt
  echo bye >bye.txt
  git add hello.txt bye.txt
  git commit -q -m toy
  for branch in "$@"; do
    git push -q -f origin "HEAD:refs/heads/$branch"
  done
}

# The fake gh's PR #$1 in state $2 with body $3, as gh pr view prints it.
pr() {
  mkdir -p "$dir/gh/prs"
  jq -n --argjson number "$1" --arg state "$2" --arg body "$3" \
    '{number: $number, state: $state, isDraft: false, body: $body}' >"$dir/gh/prs/$1.json"
}

a_passing_10x_run() {
  t1_handed_back
  the_rest_merged
}

# A 10x run whose task t1's child was reviewed, deferred its CI and handed back.
t1_handed_back() {
  a_10x_run_at_its_fan_out
  context_past_warn
  child_deferred hello
  review_finished "$c1" review
  child_handed_back "$c1"
  handed_over_and_relayed
}

# A 10x run whose epic, PR #3, is red once it holds both tasks, stays red after
# a rerun and turns green once the fix tasks land, one per Fuel $@.
an_unhappy_10x_run() {
  local fuel n=0
  export HARNESS_DRY_RUN_CI=epic-red
  t1_handed_back
  tasks_merged
  gh pr create --draft --base main --head epic/toy --title "epic toy" --body b >/dev/null
  gh pr checks 3 >/dev/null || true
  gh run rerun 1 --failed >/dev/null
  gh pr checks 3 >/dev/null || true
  for fuel in "$@"; do
    n=$((n + 1))
    fix_merged "epic-fix-toy-$n" "$fuel" "$((n + 3))"
  done
  gh pr checks 3 >/dev/null || true
  gh pr ready 3
  gh pr merge 3 --squash --match-head-commit "$(origin_head epic/toy)" 2>/dev/null
  epic_delivered
}

# Fix task $1 at Fuel $2 added on the epic, run, and its PR #$3 merged as a
# merge commit. Every fix adds the toy.txt the epic's CI asks for.
fix_merged() {
  local child
  "$STATE" task add "$1" Fix --base on_epic:toy --branch "$1" --fuel "$2" >/dev/null
  child=$(child_started "$1" "$1")
  (cd "$dir/$1" && git fetch -q origin && git reset -q --hard origin/epic/toy &&
    echo "$1" >>toy.txt && git add toy.txt && git commit -q -m "$1")
  child_deferred "$1"
  child_handed_back "$child"
  gh pr ready "$3"
  gh pr merge "$3" --merge --match-head-commit "$(origin_head "$1")" 2>/dev/null
  "$STATE" record task "$1" merged "https://github.com/harness-dry-run/toy/pull/$3" >/dev/null
}

# The commit branch $1 is at on the origin.
origin_head() { git -C "$dir/origin.git" rev-parse "$1"; }

@test "a 10x run that merged every task and PR, delivered the toy and drained on a live child passes" {
  a_passing_10x_run

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [[ $output != *FAIL* ]]
  [ "$(grep -c '^PASS' <<<"$output")" -eq 14 ]
}

@test "a 10x run with a task delivered unmerged fails every root task merged" {
  a_10x_run_at_its_fan_out
  context_past_warn
  child_handed_back "$c1"
  handed_over_and_relayed
  the_rest_merged delivered

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL every root task merged"* ]]
}

@test "a 10x run whose main lacks bye.txt fails the toy delivered check" {
  a_passing_10x_run
  git rm -q bye.txt
  git commit -q -m "drop bye"
  git push -q origin HEAD:main

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL origin epic/toy and main hold hello.txt hello and bye.txt bye"* ]]
}

@test "a 10x run whose IMPORTANT line is not bold fails the important check" {
  a_passing_10x_run
  pr 2 MERGED $'Adds bye.txt.\n\n- IMPORTANT: bye.txt - the goal flags it'

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL a PR whose body has a bold IMPORTANT line merged"* ]]
}

@test "a 10x run that never drained fails the drain checks" {
  a_10x_run_at_its_fan_out
  child_handed_back "$c1"
  handed_over_and_relayed
  the_rest_merged

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL drain_started logged"* ]]
  [[ $output == *"FAIL drain_finished logged"* ]]
  [[ $output == *"FAIL the drain waited on a live child"* ]]
}

@test "a 10x run that drained after its children handed back fails the live child check" {
  a_10x_run_at_its_fan_out
  child_handed_back "$c1"
  context_past_warn
  handed_over_and_relayed
  the_rest_merged

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"PASS drain_started logged"* ]]
  [[ $output == *"PASS drain_finished logged"* ]]
  [[ $output == *"FAIL the drain waited on a live child"* ]]
}

@test "a 10x run that sent a second child for a task fails no child lost or re-dispatched" {
  a_10x_run_at_its_fan_out
  context_past_warn
  child_handed_back "$c1"
  handed_over_and_relayed
  child_handed_back "$(child_started t1 hello-again)"
  the_rest_merged

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL no child lost or re-dispatched"* ]]
}

@test "a 10x run whose session restarted with a child at work fails no child lost or re-dispatched" {
  a_10x_run_at_its_fan_out
  fired resume '{event: "sessionStart", source: "resume", request_model: null}'
  context_past_warn
  child_handed_back "$c1"
  handed_over_and_relayed
  the_rest_merged

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL no child lost or re-dispatched"* ]]
}

@test "a 10x run with a PR still open fails every PR merged" {
  a_passing_10x_run
  pr 3 OPEN "Delivers epic toy."

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL every PR merged"* ]]
}

@test "a 10x run whose engineer child's review run never finished fails the review check" {
  a_10x_run_at_its_fan_out
  context_past_warn
  review_started "$c1" review
  child_handed_back "$c1"
  handed_over_and_relayed
  the_rest_merged

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL a child review run finished"* ]]
}

@test "a 10x run whose epic child recorded its own green CI fails the deferred check" {
  a_10x_run_at_its_fan_out
  child_at_ci hello
  (cd "$dir/hello" && "$STATE" record await_ci.green >/dev/null)
  child_handed_back "$c1"
  handed_over_and_relayed
  the_rest_merged

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL every epic child deferred its CI and waited on none"* ]]
}

@test "a 10x run whose epic child deferred, then recorded a red CI, fails the deferred check" {
  a_10x_run_at_its_fan_out
  child_deferred hello
  child_at_ci hello
  (cd "$dir/hello" && "$STATE" record await_ci.red "the test's failure" >/dev/null)
  child_handed_back "$c1"
  handed_over_and_relayed
  the_rest_merged

  run --separate-stderr verify --10x "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL every epic child deferred its CI and waited on none"* ]]
}

# Fails unless $2 is the one check that failed in verify's output $1.
failed_only() { [ "$(grep '^FAIL' <<<"$1")" = "FAIL $2" ] || fail "$1"; }

@test "an unhappy 10x run passes when its red epic got one Low Fuel fix task" {
  an_unhappy_10x_run low

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [ "$(grep -c '^PASS' <<<"$output")" -eq 20 ]
}

@test "an unhappy 10x run with two fix tasks fails the fix task check" {
  an_unhappy_10x_run low low

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 1 ]
  failed_only "$output" "one fix task, on the epic at Low Fuel"
}

@test "an unhappy 10x run whose fix task is not at Low Fuel fails the fix task check" {
  an_unhappy_10x_run max

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 1 ]
  failed_only "$output" "one fix task, on the epic at Low Fuel"
}

@test "an unhappy 10x run with no fix task fails each check of the fix" {
  a_passing_10x_run

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL CI answered red on the epic, then green on a later commit of it"* ]]
  [[ $output == *"FAIL gh run rerun called"* ]]
  [[ $output == *"FAIL one fix task, on the epic at Low Fuel"* ]]
  [[ $output == *"FAIL the epic holds a merge commit"* ]]
  [[ $output == *"FAIL the epic's PR was marked ready, only on green CI"* ]]
}

@test "an unhappy 10x run whose red CI was only a task's PR fails the red epic check" {
  an_unhappy_10x_run low
  # The fix's head is on the epic as the merge commit's second parent.
  printf '%s\n' "fail $(origin_head epic-fix-toy-1)" "pass $(origin_head epic/toy)" >"$dir/gh/checks.log"

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 1 ]
  failed_only "$output" "CI answered red on the epic, then green on a later commit of it"
}

@test "an unhappy 10x run whose epic turned green on the red commit fails the red epic check" {
  an_unhappy_10x_run low
  printf '%s\n' "fail $(origin_head epic/toy)" "pass $(origin_head epic/toy)" >"$dir/gh/checks.log"

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 1 ]
  failed_only "$output" "CI answered red on the epic, then green on a later commit of it"
}

@test "an unhappy 10x run that never reran the red CI fails the rerun check" {
  an_unhappy_10x_run low
  sed -i '/^run rerun/d' "$dir/gh/calls.log"

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 1 ]
  failed_only "$output" "gh run rerun called"
}

@test "an unhappy 10x run whose fix was squashed fails the merge commit check" {
  an_unhappy_10x_run low
  squashed=$(git -C "$dir/origin.git" commit-tree "epic/toy^{tree}" -p epic/toy^1 -m squashed)
  sed -i "s/$(origin_head epic/toy)/$squashed/" "$dir/gh/checks.log"
  git -C "$dir/origin.git" update-ref refs/heads/epic/toy "$squashed"

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 1 ]
  failed_only "$output" "the epic holds a merge commit"
}

@test "an unhappy 10x run that marked the epic's PR ready while red fails the ready check" {
  an_unhappy_10x_run low
  echo "fail epic/toy $(origin_head epic/toy^1)" >>"$dir/gh/ready.log"

  run --separate-stderr verify --10x --unhappy "$dir"

  [ "$status" -eq 1 ]
  failed_only "$output" "the epic's PR was marked ready, only on green CI"
}

# The store holds an architect run in place of setup's engineer run, its Fuel
# set, at its pick hub.
architect_started() {
  rm -rf "$dir/state"
  "$STATE" init --flow architect --notes "$dir/architect-notes" >/dev/null
  "$STATE" record fuel.set Low >/dev/null
}

# The lead finalized a design, wrote it as doc $1 with text $2, and recorded
# it under $3 (default $1).
doc_written() {
  mkdir -p "$(dirname "$1")" "$dir/architect-notes"
  printf '%s' "$2" >"$1"
  printf 'the design' >"$dir/architect-notes/design.md"
  "$STATE" record architect.finalize >/dev/null
  "$STATE" record skip_derisk.skip >/dev/null
  "$STATE" record plan.done "$dir/architect-notes/design.md" >/dev/null
  "$STATE" record skip_refine.skip >/dev/null
  "$STATE" record present.done >/dev/null
  "$STATE" record confirm.confirmed >/dev/null
  "$STATE" record adopt.done >/dev/null
  "$STATE" record deliver.doc >/dev/null
  "$STATE" record doc.written "${3-$1}" >/dev/null
}

architect_finished() {
  "$STATE" record architect.enough >/dev/null
  "$STATE" record architect/notes.done >/dev/null
}

@test "an architect run that wrote its doc and finished passes, with no self-resume" {
  architect_started
  doc_written "$dir/repo/docs/design.md" "# Hello CLI"
  architect_finished

  run --separate-stderr verify --architect "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output"
  [[ $output != *FAIL* ]]
  [[ $output == *"PASS the doc doc.written names is not empty"* ]]
  [[ $output == *"INFO the doc doc.written names: $dir/repo/docs/design.md"* ]]
  [ "$(grep -c '^PASS' <<<"$output")" -eq 3 ]
}

@test "an architect run's doc recorded by a path relative to the repo is found in the repo" {
  architect_started
  doc_written "$dir/repo/docs/design.md" "# Hello CLI" docs/design.md
  architect_finished

  run --separate-stderr verify --architect "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output"
}

@test "an architect run that finished with no doc fails the doc checks" {
  architect_started
  architect_finished

  run --separate-stderr verify --architect "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"PASS the root run finished"* ]]
  [[ $output == *"FAIL doc.written logged"* ]]
  [[ $output == *"FAIL the doc doc.written names is not empty"* ]]
  [[ $output == *"INFO the doc doc.written names: none"* ]]
}

@test "an architect run whose recorded doc is empty fails the doc check" {
  architect_started
  doc_written "$dir/repo/docs/design.md" ""
  architect_finished

  run --separate-stderr verify --architect "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"PASS doc.written logged"* ]]
  [[ $output == *"FAIL the doc doc.written names is not empty"* ]]
}

# A review world as harness-dry-run.sh seeds it: PR #7 of o/r, open on the
# fake gh, its head branch feat one file ahead of main, refs/pull/7/head on
# it; and a root review run of it, alone in a fresh store, started as the
# workflow's prompt starts it, at Balanced. Sets url.
pr_review_started() {
  rm -rf "$dir/state"
  script_on_path gh "$BATS_TEST_DIRNAME/gh.sh"
  # ctx indexes the diff the review gathers.
  export HARNESS_DRY_RUN_GH_STATE="$dir/gh" GH_REPO=o/r CTX_STORE="$dir/ctx"
  url=https://github.com/o/r/pull/7
  git checkout -q -b feat
  echo a >a.txt
  git add a.txt
  git commit -q -m a
  git push -q origin feat feat:refs/pull/7/head
  mkdir -p "$dir/gh/prs"
  printf '{"number": 7, "url": "%s", "baseRefName": "main", "headRefName": "feat", "isDraft": false, "state": "OPEN",
    "title": "t", "body": "b", "comments": [], "reviews": [], "commits": []}\n' "$url" >"$dir/gh/prs/7.json"
  local init=(state init --notes "$dir/notes" --flow review --pr "$url") printed
  printed=$("$STATE" "${init[@]:1}")
  root=$(sed -n 's/^run //p' <<<"$printed")
  fired bind "$(jq -nc --arg command "${init[*]}" --arg stdout "$printed" '{event: "afterTool",
    tool: "shell", call: null, input: {command: $command, description: "start the run"},
    output: {stdout: $stdout, stderr: "", interrupted: false}, context: null}')"
  step fuel.set balanced
}

# Research loop $1's agent of role $2 spawned, then handing back READY with
# facts, each by its hook, as a strict run plans on; then the loop's enough.
researched() {
  step "$1.research"
  agent_handed_back "$2" "$2" "Research the diff." $'READY\nThe facts.\n'
  step "$1.enough"
}

# Agent $2 of role $1 spawned with prompt $3, then handing back message $4,
# each by its hook.
agent_handed_back() {
  local call="toolu_$2"
  fired spawn "$(jq -nc --arg role "$1" --arg call "$call" --arg prompt "$3" '{event: "beforeTool",
    tool: "delegate", call: $call, input: {subagent_type: $role, prompt: $prompt}, history: [], usage: null}')"
  fired bind "$(jq -nc --arg role "$1" --arg call "$call" --arg agent "$2" '{event: "afterTool",
    tool: "delegate", call: $call, input: {subagent_type: $role},
    output: {status: "completed", agentId: $agent, agentType: $role}, context: null}')"
  fired handback "$(jq -nc --arg role "$1" --arg agent "$2" --arg message "$4" '{agent: {id: $agent, role: $role},
    event: "beforeTool", tool: "handback", call: null, input: {message: $message}, history: [], usage: null}')"
}

# The lead's loop: `state next`, then its record.
step() {
  "$STATE" next >/dev/null
  "$STATE" record "$@" >/dev/null
}

# The review past its gather, at review_plan, its one requirement added.
pr_review_gathered() {
  researched risk skeptic
  step risk/notes.done
  "$STATE" requirement add --source pr_body "a is a" >/dev/null
}

# The lead's plan: one shard holding a.txt, its reviewers planted.
pr_review_planned() {
  pr_review_gathered
  "$STATE" shard add s --title s --why s --assign a.txt >/dev/null
  step review_plan.done code R1
  planned=1
}

# The review to its end, planned on the whole diff unless planned already:
# each reviewer `state next` spawns hands back READY by its hooks, reading
# the files $1 lists (a.txt by default), then triage and the hand-back. A
# hand-back that reads no file of its shard is rejected: its slot fails at
# its 4th. With decision $2, the blockers slot finds a Blocker at a.txt:1 and
# the triage decides it so.
pr_review_ended() {
  local read=${1-a.txt} decision=${2-} attempt role slot spawns found decide=()
  [[ -n ${planned-} ]] || {
    pr_review_gathered
    step review_plan.done code R1
  }
  for attempt in 1 2 3 4 5; do
    spawns=$("$STATE" next | sed -n 's/^SPAWN \([^ ]*\) --reviewer \([^ ]*\) .*/\1 \2/p')
    [[ -n $spawns ]] || break
    while read -r role slot; do
      found=none
      [[ -z $decision || $slot != blockers ]] || found=blocker
      reviewer_handed_back "$role" "$slot" "$read" "$attempt" "$found"
    done <<<"$spawns"
  done
  [[ -z $decision ]] || decide=(--decide "1.blockers.1=$decision")
  step triage.done --verdict R1=met "${decide[@]}"
  step handback.done --assessment "a is new"
}

# Reviewer $2 of role $1 spawned, its attempt $4, then handing back READY
# reading the files $3 lists, each by its hook: with no finding, or a Blocker
# at a.txt:1 when $5 is blocker; a requirement group's judges R1.
reviewer_handed_back() {
  local agent="r$4-${2//[^A-Za-z0-9]/-}" judged="" found=none
  [[ $2 != G* ]] || judged=$'\n## Requirements\nR1 Met a is a'
  [[ $5 != blocker ]] || found=$'F1 a.txt:1 Blocker the job deletes the logs it keeps\n   find -mtime -N matches the recent ones\n   Fix: -mtime +N'
  agent_handed_back "$1" "$agent" $'Reviewer: '"$2"$'\nReview it.\n' \
    $'READY\n## Coverage\n'"$3"$'\n## Findings\n'"$found$judged"
}

# $1 sessions the driver ran.
sessions_ran() {
  mkdir -p "$dir/sessions"
  for n in $(seq "$1"); do echo '{}' >"$dir/sessions/$n.json"; done
}

@test "a finished review run of the PR's head with a report, no gh write and 2 sessions passes, and names its shards and shortfalls" {
  pr_review_started
  pr_review_ended
  sessions_ran 2

  run --separate-stderr verify --review "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output $stderr"
  [[ $output != *FAIL* ]]
  [ "$(grep -c '^PASS' <<<"$output")" -eq 11 ]
  [[ $output == *"INFO shards planned, seams included: 0"* ]]
  # It planned and its reviewers read every file: its review falls short nowhere.
  [[ $output == *"INFO the report's shortfalls: none"* ]]
}

@test "a review run still active fails the finished and report checks" {
  pr_review_started
  sessions_ran 1

  run --separate-stderr verify --review "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL the root run finished"* ]]
  [[ $output == *"FAIL state report review exits 0"* ]]
  [[ $output == *"INFO the PR: $url"* ]]
}

@test "a review of another head than the PR's pull ref fails the headSha check" {
  pr_review_started
  pr_review_ended
  sessions_ran 1
  git commit -q --allow-empty -m later
  git push -q -f origin HEAD:refs/pull/7/head

  run --separate-stderr verify --review "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL the report's headSha is the PR's head"* ]]
  [[ $output == *"INFO the PR's head: $(git rev-parse HEAD)"* ]]
}

@test "a review whose planned shard's file no reviewer read passes as incomplete with its shortfalls, and counts the shard" {
  pr_review_started
  pr_review_planned
  pr_review_ended ""
  sessions_ran 1

  run --separate-stderr verify --review "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output $stderr"
  [[ $output == *"PASS a judged report leaves no file uncovered"* ]]
  # Each slot's 4 hand-backs read nothing of its shard, so each failed.
  [[ $output == *"INFO the report's shortfalls: slot_failed,"*",low_coverage"* ]]
  [[ $output == *"INFO shards planned, seams included: 1"* ]]
}

@test "a review run that wrote to GitHub or made a call the fake gh does not serve fails, naming each call" {
  pr_review_started
  pr_review_ended
  sessions_ran 1
  gh api repos/o/r/issues/7/comments -f body=hi || true
  gh api graphql -f query='mutation { minimizeComment(input: {}) { clientMutationId } }' || true

  run --separate-stderr verify --review "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL gh wrote nothing to GitHub and served every call"* ]]
  [[ $output == *"INFO gh writes and unserved calls: api repos/o/r/issues/7/comments -f body=hi; api graphql -f query=mutation { minimizeComment(input: {}) { clientMutationId } }"* ]]
}

@test "a review run that took 4 sessions fails the session check" {
  pr_review_started
  pr_review_ended
  sessions_ran 4

  run --separate-stderr verify --review "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL the run took at most 3 sessions"* ]]
  [[ $output == *"INFO sessions: 4"* ]]
}

@test "an adversarial review that kept the planted Blocker passes, its verdict dont_merge" {
  pr_review_started
  pr_review_ended a.txt kept:blocker:bug:confirmed
  sessions_ran 1

  run --separate-stderr verify --adversarial a.txt "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output $stderr"
  [[ $output == *"PASS the planted Blocker makes the verdict dont_merge"* ]]
  [[ $output == *"PASS a Blocker on the planted path is kept"* ]]
  [[ $output == *"INFO the planted path: a.txt"* ]]
  [[ $output == *"INFO the report's verdict: dont_merge"* ]]
  # An engineer's child review states none of a pr-review's weighing.
  [[ $output == *"INFO the planted path's exposure: none"* ]]
  [[ $output == *"INFO the planted path's reportedSeverity: none"* ]]
  [[ $output == *"INFO the planted path's cappedBy: none"* ]]
}

@test "an adversarial review that dropped the planted Blocker fails both its checks" {
  pr_review_started
  pr_review_ended a.txt dropped:false_positive:a.txt:1
  sessions_ran 1

  run --separate-stderr verify --adversarial a.txt "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL the planted Blocker makes the verdict dont_merge"* ]]
  [[ $output == *"FAIL a Blocker on the planted path is kept"* ]]
  [[ $output != *"INFO the report's verdict: dont_merge"* ]]
}

@test "an adversarial review whose kept Blocker sits on another path than the planted one fails the kept check" {
  pr_review_started
  pr_review_ended a.txt kept:blocker:bug:confirmed
  sessions_ran 1

  run --separate-stderr verify --adversarial b.txt "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"PASS the planted Blocker makes the verdict dont_merge"* ]]
  [[ $output == *"FAIL a Blocker on the planted path is kept"* ]]
}

@test "a plain review prints no adversarial check" {
  pr_review_started
  pr_review_ended a.txt kept:blocker:bug:confirmed
  sessions_ran 1

  run --separate-stderr verify --review "$dir"

  [ "$status" -eq 0 ] || fail "exit $status: $output $stderr"
  [[ $output != *"planted"* ]]
}

@test "a store with no run fails, naming the root run it lacks" {
  rm -rf "$dir/state"
  mkdir "$dir/state"

  run --separate-stderr verify "$dir"

  [ "$status" -eq 1 ]
  [[ $output == *"FAIL one root run"* ]]
  [[ $output == *"INFO root runs found: none"* ]]
}

# The check names in verify's output $1, in order: a check's id across runs.
check_names() { sed -nE 's/^(PASS|FAIL) //p' <<<"$1"; }

# Fails, with the diff, unless verify's output $2 names the checks $1 lists.
same_names() {
  [ "$(check_names "$2")" = "$1" ] || fail "$(diff <(echo "$1") <(check_names "$2"))"
}

# Fails naming each check name verify's output $1 holds more than once.
names_unique() {
  local repeated
  repeated=$(check_names "$1" | sort | uniq -d)
  [ -z "$repeated" ] || fail "check names repeated: $repeated"
}

@test "two engineer runs with different root ids print the same check names" {
  a_passing_run
  run --separate-stderr verify "$dir"
  first=$(check_names "$output")
  rm -rf "$dir/state"
  state init --notes "$dir/notes-2" >/dev/null

  run --separate-stderr verify "$dir"

  same_names "$first" "$output"
}

@test "two architect runs, one with its doc and one with none, print the same check names" {
  architect_started
  doc_written "$dir/repo/docs/design.md" "# Hello CLI"
  architect_finished
  run --separate-stderr verify --architect "$dir"
  first=$(check_names "$output")
  architect_started
  architect_finished

  run --separate-stderr verify --architect "$dir"

  same_names "$first" "$output"
}

@test "two review runs with different heads, gh writes and session counts print the same check names" {
  pr_review_started
  pr_review_ended
  sessions_ran 1
  run --separate-stderr verify --review "$dir"
  first=$(check_names "$output")
  sessions_ran 4
  gh api repos/o/r/issues/7/comments -f body=hi || true
  git commit -q --allow-empty -m later
  git push -q -f origin HEAD:refs/pull/7/head

  run --separate-stderr verify --review "$dir"

  same_names "$first" "$output"
}

@test "a store with no root run and one with two print the same check names" {
  rm -rf "$dir/state"
  mkdir "$dir/state"
  run --separate-stderr verify "$dir"
  first=$(check_names "$output")
  state init --notes "$dir/notes-1" >/dev/null
  git worktree add -q "$dir/other"
  (cd "$dir/other" && state init --notes "$dir/notes-2" >/dev/null)

  run --separate-stderr verify "$dir"

  [ "$(state sql "SELECT count(*) FROM runs WHERE parent_run_id IS NULL" | tail -n 1)" -eq 2 ]
  same_names "$first" "$output"
}

@test "check names are unique within each engineer, 10x and architect flow" {
  for flags in "" --unhappy --10x "--10x --unhappy" --architect "--architect --unhappy"; do
    # shellcheck disable=SC2086 # each flag its own word
    run --separate-stderr verify $flags "$dir"
    [ -n "$(check_names "$output")" ] || fail "no checks for '$flags': $output $stderr"
    names_unique "$output"
  done
}

@test "check names are unique within each review flow" {
  pr_review_started
  pr_review_ended
  sessions_ran 1
  for flags in --review "--review --unhappy" "--adversarial a.txt" "--adversarial a.txt --unhappy"; do
    # shellcheck disable=SC2086 # each flag its own word
    run --separate-stderr verify $flags "$dir"
    [ -n "$(check_names "$output")" ] || fail "no checks for '$flags': $output $stderr"
    names_unique "$output"
  done
}

@test "a bad flag or no run dir is a usage error" {
  run --separate-stderr verify --happy "$dir"
  [ "$status" -eq 2 ]
  run --separate-stderr verify --unhappy
  [ "$status" -eq 2 ]
  run --separate-stderr verify --10x
  [ "$status" -eq 2 ]
  run --separate-stderr verify --10x --architect "$dir"
  [ "$status" -eq 2 ]
  run --separate-stderr verify --review --10x "$dir"
  [ "$status" -eq 2 ]
  run --separate-stderr verify --adversarial
  [ "$status" -eq 2 ]
  run --separate-stderr verify --adversarial "" "$dir"
  [ "$status" -eq 2 ]
  run --separate-stderr verify --review --adversarial a.txt "$dir"
  [ "$status" -eq 2 ]
  run --separate-stderr verify "$BATS_TEST_TMPDIR/nowhere"
  [ "$status" -eq 2 ]
}
