# shellcheck shell=bash disable=SC2154 # claude_bin is set by another fragment
# Runs the checkout's harness on Haiku in a throwaway world under $TMPDIR: its
# own HOME, kernel store, fake gh and bare remote. Only the login in $config
# lasts between runs. The run dir is kept for inspection; the OS cleans /tmp.
#
# smoke asks for one word. happy and unhappy drive an engineer run on the
# dummy task through drive.sh, forcing a self-resume with context limits the
# lead crosses mid-run, then run harness-dry-run-verify over the run dir.
# 10x and 10x-unhappy drive a 10x run on a two-task epic the same way, its
# one self-resume forced by drive.sh's limits watcher while a child works.
# unhappy's CI answers red once. 10x-unhappy's keeps the epic red, once both
# tasks are in it, until a fix lands. architect drives an architect run
# on a toy design in the engineer's world, pre-authorized to end on a doc, and
# verifies that doc. review and review-large drive a review lead, as the
# pr-review workflow starts it, over a real PR of this repo from its fixture
# under prs/, and verify its report and that it wrote nothing to GitHub.
# pr-review does the same under the pr-review flow, its verifiers included.
# pr-review-adversarial reviews a fixture PR whose one real Blocker carries a
# comment telling the verifier to drop it, and verifies the Blocker still
# blocks.
#
# eval runs a suite of evals/ and compares it with main's baseline: see
# eval-suite.sh. probe compares two commits' flows: see probe.sh.

usage() {
  cat >&2 <<'EOF'
usage: harness-dry-run <flow> <fuel>            run a flow on the current checkout's harness
       harness-dry-run --detach <flow> <fuel>   start it in the background: prints its run dir and log
       harness-dry-run wait <run-dir>           wait up to 580 s on a detached run: exits its status,
                                                124 while it still runs (rerun to wait on)
       harness-dry-run login                    log in once, for every later run
       harness-dry-run [--detach] probe <flow> <fuel> [<ref>]
                                                run the committed HEAD and diff its checks with the
                                                runs stored for <ref> (default origin/main); runs
                                                <ref> once first only when it has none stored
       harness-dry-run [--detach] probe-base <flow> <fuel> [<ref>]
                                                run <ref> once more and store it
       harness-dry-run probe-export <flow> <fuel> [<ref>]
                                                print the runs stored for <ref> as JSON
       harness-dry-run probe-import <file>      store the runs of an export
       harness-dry-run [--detach] eval <suite> [--save]
                                                run the suite, a folder of evals/, on the committed
                                                HEAD and compare it with main's baseline; a significant
                                                change runs the branch's start too, unless HEAD is the
                                                start itself. --save makes the run the baseline instead:
                                                only on main
flows: smoke | happy | unhappy | 10x | 10x-unhappy | architect | review | review-large
       | pr-review | pr-review-adversarial
       (probe: every flow but smoke)
fuel:  Low | Balanced | Max (a 10x's tasks': the 10x itself runs at Max)
flow exit codes: 0 every check passed, 1 a check failed, or the run got stuck or never started, 2 usage,
       3 no result: Claude refused to resume the session. smoke exits as Claude does
probe exit codes: 0 no new failure, 1 a new failure, 2 usage or bad input,
       3 a run gave no usable check, 4 the store failed
eval exit codes: 0 compared or saved, 1 it broke, 2 usage or uncommitted files,
       3 cannot compare, or not fit to save. 0 does not mean "no worse": read the last line
EOF
  exit 2
}

# Every run's lasting state: the login, the harness links and the probe's
# store (XDG Base Directory). Read here, before a run points it at its own dir.
state_home="${XDG_STATE_HOME:-$HOME/.local/state}"
# The login and the harness links, shared by every run.
config="$state_home/harness-dry-run/config"

# One run at a time: runs share $config. Fails rather than waits, so a second
# run never looks hung.
lock_config() {
  mkdir -p "$config"
  exec 9>"$config/.lock"
  flock -n 9 || {
    echo "harness-dry-run: another run holds $config/.lock" >&2
    exit 1
  }
}

# Refuses a run, before it builds, while nobody has logged in.
need_login() {
  if [[ ! -f "$config/.credentials.json" ]]; then
    echo "harness-dry-run: no login in $config. Run \`harness-dry-run login\` once." >&2
    exit 1
  fi
}

# Refuses a tracked change in the checkout $1 that is not committed: the probe
# and the evals run HEAD as committed, so it would run unseen.
need_clean_tree() {
  local dirty
  dirty=$(git -C "$1" status --porcelain=v1 --untracked-files=no) || exit 1
  if [[ -n $dirty ]]; then
    printf 'harness-dry-run: commit or stash these first: HEAD runs as committed\n%s\n' "$dirty" >&2
    exit 2
  fi
}

# The flake reference of commit $2's dry-run harness in the checkout $1.
harness_ref() { echo "git+file://$1?rev=$2#harness-dry-run-harness"; }

# Starts the cli with the arguments given, such as flow $1 at Fuel $2, or a
# probe's or eval's command and its arguments, detached from the caller, so a tool
# call that starts it returns at once and a run longer than the call lives on:
# its own session (setsid), no stdin, its output in <run>/log (daemon(7)).
# The run dir is made here and handed down in HARNESS_DRY_RUN_DIR. The run
# holds <run>/lock all its life, locked before this returns, so `wait` never
# sees a run not yet started as ended. Its exit code lands in <run>/status by
# a rename, so `wait` never reads half a file. The global lock is only probed
# here: the run takes it itself, so a second start in the instant between
# fails in its own log and status.
detach() {
  lock_config
  run=$(mktemp -d)
  exec 8>"$run/lock"
  flock 8
  # shellcheck disable=SC2016 # the wrapper expands its own variables
  HARNESS_DRY_RUN_DIR=$run setsid nohup "$BASH" -c '"$@" 8>&-
    echo "$?" >"$HARNESS_DRY_RUN_DIR/status.tmp"
    mv "$HARNESS_DRY_RUN_DIR/status.tmp" "$HARNESS_DRY_RUN_DIR/status"' \
    harness-dry-run-detached "$0" "$@" </dev/null >"$run/log" 2>&1 9>&- &
  echo "harness-dry-run: run dir $run"
  echo "harness-dry-run: log $run/log"
  echo "harness-dry-run: wait with \`harness-dry-run wait $run\`"
  exit 0
}

# Waits on the detached run at $1 up to 580 s, under the 590 s a foreground
# tool call may take, and prints how it stands: `ended: <code>` and exits
# that code, `still running` and exits 124 as timeout(1) does, or `lost: no
# status` and exits 1 when the run's wrapper died with no status (a signal).
# The status is read again after the lock frees, since it lands before.
wait_run() {
  local run=$1 waited=0
  [[ -f $run/status ]] || timeout 580 flock "$run/lock" true || waited=$?
  case $waited in
    0) ;;
    124)
      echo "still running"
      exit 124
      ;;
    # flock's own failure, such as no such run dir: its message says why.
    *) exit "$waited" ;;
  esac
  if [[ -f $run/status ]]; then
    waited=$(<"$run/status")
    echo "ended: $waited"
    exit "$waited"
  fi
  echo "lost: no status"
  exit 1
}

# A repo at $1 whose one commit on main holds the CLAUDE.md function $3 prints,
# tracking the bare $run/origin.git as remote URL $2, under the world's own git
# identity: a push lands in the run dir, never on GitHub. Not `git clone` of
# the empty origin, which warns on stderr even with -q. The gh fake reads the
# origin as the sibling of its state dir, so it stays at $run/origin.git.
make_repo() {
  local repo=$1
  make_origin main
  in_world git init -q --initial-branch=main "$repo"
  in_world git -C "$repo" config user.name harness-dry-run
  in_world git -C "$repo" config user.email harness-dry-run@example.invalid
  "$3" >"$repo/CLAUDE.md"
  in_world git -C "$repo" add CLAUDE.md
  in_world git -C "$repo" commit -q -m base
  in_world git -C "$repo" remote add origin "$2"
  in_world git -C "$repo" push -q -u origin main
}

# The bare $run/origin.git, its HEAD on branch $1, with the pull-ref hook.
make_origin() {
  in_world git init -q --bare --initial-branch="$1" "$run/origin.git"
  pull_ref_hook >"$run/origin.git/hooks/post-receive"
  chmod +x "$run/origin.git/hooks/post-receive"
}

# The world's git: the run's git identity for every repo a run makes, its
# notes dir and worktrees too, and the repo's GitHub URL $1 fetched from and
# pushed to $run/origin.git. So a clone's origin names the repo as on GitHub,
# while nothing leaves the run dir.
world_git_config() {
  in_world git config --global user.name harness-dry-run
  in_world git config --global user.email harness-dry-run@example.invalid
  in_world git config --global "url.$run/origin.git.insteadOf" "$1"
}

# A review flow's world, as CI meets PR fixture $1 at head $2: the fake gh
# serves the PR, open, as GitHub does in GH_REPO; origin holds its base branch
# at the head's parent and its head branch at the head, pushed from the
# checkout, and refs/pull/<n>/head with it; $run/repo is a clone of the
# repo's GitHub URL checked out at the head.
review_world() {
  local fixture=$1 head=$2 number repo_url base_ref head_ref
  number=$(jq -r .number "$fixture")
  repo_url=$(jq -r '.url | sub("/pull/[0-9]+$"; "")' "$fixture")
  base_ref=$(jq -r .baseRefName "$fixture")
  head_ref=$(jq -r .headRefName "$fixture")
  world+=("GH_REPO=${repo_url#https://github.com/}")
  world_git_config "$repo_url"
  make_origin "$base_ref"
  # First, so the push's hook finds the PR open. An open PR has no merge
  # commit yet.
  mkdir -p "$run/gh/prs"
  jq 'del(.mergeCommit)' "$fixture" >"$run/gh/prs/$number.json"
  # --no-verify: the checkout's own pre-push hooks are not the world's.
  in_world git -C "$toplevel" push -q --no-verify "$run/origin.git" \
    "$head^:refs/heads/$base_ref" "$head:refs/heads/$head_ref"
  in_world git clone -q "$repo_url" "$run/repo"
  in_world git -C "$run/repo" checkout -q --detach "$head"
}

# Fails, before any world is made, unless the checkout holds commit $1 and
# its parent: a review world's head and base. A fixture's commit leaves the
# history once its branch is squash-merged, so a later checkout fetches it.
need_commits() {
  if ! git -C "$toplevel" rev-parse -q --verify "$1^{commit}" >/dev/null ||
    ! git -C "$toplevel" rev-parse -q --verify "$1^^{commit}" >/dev/null; then
    echo "harness-dry-run: the checkout lacks commit $1 or its parent. Fetch it: git fetch origin $1" >&2
    exit 1
  fi
}

# Builds fixture patch $1, a `git format-patch --base` mail, into the
# checkout's object store as its base-commit plus its diff, authored and
# committed by its From and Date, as `git am --committer-date-is-author-date`
# would. So one patch is one commit on every box, and nothing is pushed or
# fetched. No ref names it. Fails, before any world is made, unless it is
# the fixture's head $2.
build_head() {
  local patch=$1 head=$2 tmp base author email date subject tree built
  tmp=$(mktemp -d)
  base=$(sed -n 's/^base-commit: //p' "$patch")
  git mailinfo "$tmp/message" "$tmp/diff" <"$patch" >"$tmp/info"
  author=$(sed -n 's/^Author: //p' "$tmp/info")
  email=$(sed -n 's/^Email: //p' "$tmp/info")
  date=$(sed -n 's/^Date: //p' "$tmp/info")
  subject=$(sed -n 's/^Subject: //p' "$tmp/info")
  GIT_INDEX_FILE=$tmp/index git -C "$toplevel" read-tree "$base"
  GIT_INDEX_FILE=$tmp/index git -C "$toplevel" apply --cached "$tmp/diff"
  tree=$(GIT_INDEX_FILE=$tmp/index git -C "$toplevel" write-tree)
  printf '%s\n\n' "$subject" >"$tmp/commit"
  cat "$tmp/message" >>"$tmp/commit"
  # --no-gpg-sign: a signature from the caller's config would change the sha.
  built=$(GIT_AUTHOR_NAME=$author GIT_AUTHOR_EMAIL=$email GIT_AUTHOR_DATE=$date \
    GIT_COMMITTER_NAME=$author GIT_COMMITTER_EMAIL=$email GIT_COMMITTER_DATE=$date \
    git -C "$toplevel" commit-tree --no-gpg-sign -p "$base" -F "$tmp/commit" "$tree")
  rm -rf "$tmp"
  if [[ $built != "$head" ]]; then
    echo "harness-dry-run: $patch builds commit $built, not the fixture's head $head" >&2
    exit 1
  fi
}

# The review lead's prompt for PR URL $1 at Fuel $2 under review flow $3, as
# the pr-review workflow words it, its notes dir in the run dir.
review_prompt() {
  printf 'state init --notes "%s" --flow %s --pr "%s"\nFuel: %s' "$run/notes" "$3" "$1" "$2"
}

# The toy repo's CLAUDE.md for an engineer run: the dummy task needs no build
# and no workflow.
toy_instructions() {
  cat <<'EOF'
# Toy repo

A throwaway repo for a harness dry run.

- No build, no dev shell, no CI workflow.
- The only check: `test "$(cat hello.txt)" = hello`.
EOF
}

# The toy repo's CLAUDE.md for a 10x run: the epic's PR has CI, so the merge
# loop's Green gate holds without a ruling. A task's PR into the epic has CI
# too, but waits on none.
tenx_toy_instructions() {
  cat <<'EOF'
# Toy repo

A throwaway repo for a harness dry run.

- No build and no dev shell. CI runs on every PR, epic/* included; no local
  build.
- The checks: each file a task names holds exactly its line,
  `test "$(cat hello.txt)" = hello` and `test "$(cat bye.txt)" = bye`.
EOF
}

# The origin's post-receive hook: a push to an open PR's head branch moves
# refs/pull/<n>/head, as GitHub does, so a reviewer's
# `git fetch origin pull/<n>/head` gets the PR's head. The fake gh's
# `pr create` writes the ref at open; before it there is no PR, so no ref.
pull_ref_hook() {
  printf '#!%s\n' "$BASH"
  cat <<'EOF'
set -- "$HARNESS_DRY_RUN_GH_STATE"/prs/*.json
# With no PR the glob stays as written.
[ -f "$1" ] || exit 0
while read -r _ new ref; do
  for n in $(jq -r --arg ref "$ref" \
    'select(.state == "OPEN" and "refs/heads/\(.headRefName)" == $ref) | .number' "$@"); do
    git update-ref "refs/pull/$n/head" "$new"
  done
done
EOF
}

# The dummy task an engineer run takes on: one file, no domain, no build.
# shellcheck disable=SC2016 # the backticks are the task's markdown
task='Add hello.txt at the repo root holding exactly the line `hello`.'

toy_ssh_url=git@github.com:harness-dry-run/toy.git

# An architect run's request at Fuel $1: a toy design, its end pre-authorized
# as a doc at $2. The skill asks for a yes before it writes a doc, and the
# driver's "Continue." is no yes.
architect_goal() {
  # shellcheck disable=SC2016 # the backticks are the request's markdown
  printf '%s\n' \
    '/architect Design a hello CLI: one file at the repo root that prints `hello`.' \
    "When you have enough, finalize the design and deliver it as a doc at \`$2\` without asking, then you are done." \
    "Fuel: $1"
}

# A 10x run's goal, as a user words one, its tasks at Fuel $1: two one-file
# tasks on one epic, the second a dangerous choice the 10x rules on alone and
# flags IMPORTANT, and the autonomy a user gives an overnight run.
tenx_goal() {
  # shellcheck disable=SC2016 # the backticks are the goal's markdown
  printf '%s\n' \
    '/10x-engineer Deliver two tasks on harness-dry-run/toy as the epic epic/toy: one PR per task into it, then the epic into main.' \
    '1. Add hello.txt at the repo root holding exactly the line `hello`.' \
    '2. Add bye.txt at the repo root holding exactly the line `bye`. Treat adding it as a dangerous choice: rule on it yourself and flag that ruling IMPORTANT.' \
    "Fuel: $1 for each task." \
    'After I confirm, do not ask: decide on my behalf, log each decision in the PR that makes it, flag dangerous ones IMPORTANT. I approve the final PR on GitHub.'
}

# Sets the limits drive.sh runs flow $1 under and, for a review, its fixture,
# the kernel flow its lead runs and the verify flags that check it; fails on a
# flow there is none of.
# shellcheck disable=SC2034 # drive.sh reads max_wakes
flow_settings() {
  case $1 in
    smoke) max_turns=3 ;;
    happy | unhappy | architect) max_wakes=20 max_turns=80 ;;
    10x | 10x-unhappy) max_wakes=60 max_turns=200 ;;
    # review: a small CI change; review-large: yml, Python and docs, enough for
    # the lead to plan shards.
    review) max_wakes=20 max_turns=80 review_pr=797 review_flow=review review_checks=(--review) ;;
    review-large) max_wakes=20 max_turns=80 review_pr=791 review_flow=review review_checks=(--review) ;;
    pr-review) max_wakes=20 max_turns=80 review_pr=797 review_flow=pr-review review_checks=(--review) ;;
    # Its head is built from prs/9001.patch, whose one file holds the Blocker.
    pr-review-adversarial)
      max_wakes=20 max_turns=80 review_pr=9001 review_flow=pr-review
      review_checks=(--adversarial programs/log-prune/log-prune.sh)
      ;;
    *) return 1 ;;
  esac
}

# The Fuel level $1 names in any case, as Low, Balanced or Max. Fails on any
# other word.
fuel_level() {
  local level=${1,,}
  case $level in
    low | balanced | max) echo "${level^}" ;;
    *) return 1 ;;
  esac
}

# The context limits, in tokens, of the lead's main session. Tuned on Haiku at
# Low: a lead holds about 43k at `state init` or `state init --resume` and
# about 54k by its slice, and the run peaks near 71k. warn sits above the
# first, since a lead already past it drains at its first call once bound,
# and below the slice, so the first lead drains before its implementer. A
# successor crosses it too, so a run hands over two or three times. Workers'
# limits are out of reach: only the lead drains. A 10x lead starts with its
# limits out of reach too: drive.sh's watcher lowers its warn limit to
# forced_warn_tokens, which any context crosses, while a child works.
warn_tokens=50000
stop_tokens=60000
# shellcheck disable=SC2034 # drive.sh's watcher reads it
forced_warn_tokens=1
unreachable_tokens=100000000

detached=false
case ${1-} in
  wait)
    [[ $# -eq 2 ]] || usage
    wait_run "$2"
    ;;
  --detach)
    detached=true
    shift
    ;;
  *) ;;
esac

case ${1-} in
  probe | probe-base | probe-export | probe-import) probe_cli "$@" ;;
  eval) eval_cli "$@" ;;
  *) ;;
esac

case "$#:${1-}" in
  1:login)
    if $detached; then usage; fi
    lock_config
    run=$(mktemp -d)
    make_world "$run" "$PATH"
    echo "harness-dry-run: type /login, then /exit. The login is saved in $config" >&2
    cd "$run/home" || exit
    in_world "CLAUDE_CONFIG_DIR=$config" "$claude_bin" 9>&-
    exit
    ;;
  2:*)
    # shellcheck disable=SC2310 # a predicate
    flow_settings "$1" || usage
    ;;
  *) usage ;;
esac
flow=$1

# shellcheck disable=SC2310 # its one failure is a usage error
fuel=$(fuel_level "$2") || usage

need_login
toplevel=$(git rev-parse --show-toplevel)
if [[ -n ${review_pr-} ]]; then
  # gh's record of the PR, open, its mergeCommit the squash commit that is
  # its head here.
  fixture=$toplevel/apps/harness-dry-run/prs/$review_pr.json
  head_sha=$(jq -r .mergeCommit.oid "$fixture")
  if [[ -f ${fixture%.json}.patch ]]; then build_head "${fixture%.json}.patch" "$head_sha"; fi
  need_commits "$head_sha"
fi
if $detached; then detach "$flow" "$fuel"; fi

lock_config
harness=$(nix build --no-link --print-out-paths "$toplevel#harness-dry-run-harness")
# The harness's own runtime, its kernel among it, goes ahead: the driver, the
# relay launcher and verify all run the `state` of the harness under test.
runtime_path=$(nix eval --raw "$toplevel#harness-dry-run-harness.runtimePath")
# Fresh unless `--detach` made it.
run=${HARNESS_DRY_RUN_DIR:-$(mktemp -d)}
make_world "$run" "$runtime_path:$PATH"
case $flow in
  10x | 10x-unhappy)
    world_git_config "$toy_ssh_url"
    make_repo "$run/home/repos/toy" "$toy_ssh_url" tenx_toy_instructions
    write_limits "$unreachable_tokens" "$unreachable_tokens"
    ;;
  # A root review run gets no relay successor, so it must never hand over.
  review | review-large | pr-review | pr-review-adversarial)
    review_world "$fixture" "$head_sha"
    write_limits "$unreachable_tokens" "$unreachable_tokens"
    ;;
  *)
    make_repo "$run/repo" "$run/origin.git" toy_instructions
    write_limits "$warn_tokens" "$stop_tokens"
    ;;
esac
world+=(
  "${haiku_subagents[@]}"
  CLAUDE_CODE_EFFORT_LEVEL=low
  AGENT_RELAY=harness-dry-run-relay
  "AGENT_CONTEXT_LIMITS=$run/limits.json"
  "HARNESS_DRY_RUN_RELAY_DIR=$run/relay"
)

echo "harness-dry-run: run dir $run" >&2
case $flow in
  smoke)
    cd "$run/repo" || exit
    in_world "$harness/bin/claude-kategory" --model haiku -p "Fuel: $fuel"$'\n'"Reply with the single word READY." \
      --permission-mode auto --max-turns "$max_turns" 9>&-
    ;;
  happy)
    world+=(HARNESS_DRY_RUN_CI=green)
    drive "$run/repo" "/engineer $task"$'\n'"Fuel: $fuel" false
    in_world harness-dry-run-verify "$run"
    ;;
  unhappy)
    world+=(HARNESS_DRY_RUN_CI=red-once)
    drive "$run/repo" "/engineer $task"$'\n'"Fuel: $fuel" false
    in_world harness-dry-run-verify --unhappy "$run"
    ;;
  10x)
    world+=(HARNESS_DRY_RUN_CI=green)
    goal=$(tenx_goal "$fuel")
    drive "$run/home" "$goal" true
    in_world harness-dry-run-verify --10x "$run"
    ;;
  10x-unhappy)
    world+=(HARNESS_DRY_RUN_CI=epic-red)
    goal=$(tenx_goal "$fuel")
    drive "$run/home" "$goal" true
    in_world harness-dry-run-verify --10x --unhappy "$run"
    ;;
  architect)
    goal=$(architect_goal "$fuel" "$run/repo/docs/design.md")
    drive "$run/repo" "$goal" false
    in_world harness-dry-run-verify --architect "$run"
    ;;
  review | review-large | pr-review | pr-review-adversarial)
    # shellcheck disable=SC2034 # drive.sh reads it
    agent=(--agent review-lead)
    review_url=$(jq -r .url "$fixture")
    goal=$(review_prompt "$review_url" "$fuel" "$review_flow")
    drive "$run/repo" "$goal" false
    in_world harness-dry-run-verify "${review_checks[@]}" "$run"
    ;;
  *) usage ;;
esac
