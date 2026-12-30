# shellcheck shell=bash disable=SC2154 # default.nix sets seed_pair, offline_review and model
# eval-trial: one trial of the reviewer eval, the whole PR review of one side of
# a pair (evals/reviewer) against the fake GitHub of gh.sh.
#
#   eval-trial seed <pair's folder> <bug|twin> <dir>
#   eval-trial review <dir>
#   eval-trial report <dir> <day> <out>
#
# `seed` makes <dir>, the trial's world, and refuses one that is there: an old
# review in it would be reported as this one's. Give it a path under /tmp, where
# the agents may read, that names no pair, side or eval: they see the path, and
# nothing in <dir> tells them either.
#
# `review` is the only one that needs the key, $DEEPSEEK_API_KEY, and
# $REVIEW_DEADLINE, in seconds since the epoch: a review still running then ends
# unfinished. It exits 0 once the review ended, however it ended, as the report
# tells how. Before it exits it kills every process of the trial.
#
# `report` writes <out>/review.json, the review's own report, empty when none
# began, and <out>/trial.json, what it used and <day>, the UTC day it ran, as
# 2026-12-29. When it fails it leaves no <out>: such a trial is lost.
#
# Exit 2 on bad usage, 1 on any other failure.

eval_trial() {
  case "${1-}:$#" in
    seed:4) seed "${@:2}" ;;
    review:2) review "$2" ;;
    report:4) report "${@:2}" ;;
    *) misuse "expected seed <pair's folder> <bug|twin> <dir>, review <dir> or report <dir> <day> <out>" ;;
  esac
}

repo_url=https://github.com/owner/project
pr_url=$repo_url/pull/1
# In a trial's world: where the review's wrapper keeps OpenCode's dirs, the run
# store among them.
wrapper_dir=home/.opencode-kategory-review

seed() { # <pair's folder> <bug|twin> <dir>
  local pair=$1 side=$2 dir source
  [[ $side == bug || $side == twin ]] || misuse "a side is bug or twin, not $side"
  mkdir -- "$3"
  dir=$(realpath -- "$3")
  mkdir -p "$dir/home" "$dir/gh/prs"
  # HOME alone is not enough: git would write to the caller's
  # $XDG_CONFIG_HOME/git/config where that is there.
  export HOME=$dir/home GIT_CONFIG_GLOBAL=$dir/home/.gitconfig
  git config --global user.name dev
  git config --global user.email dev@example.invalid
  # As in make_world of drive.sh.
  git config --global maintenance.auto false
  git config --global "url.$dir/origin.git.insteadOf" "$repo_url"

  source=$(mktemp -d)
  bash "$seed_pair" "$pair" "$side" "$source/repo"
  git init -q --bare --initial-branch=main "$dir/origin.git"
  git -C "$source/repo" push -q "$dir/origin.git" main change change:refs/pull/1/head
  rm -rf -- "${source:?}"
  git clone -q "$repo_url" "$dir/repo"
  git -C "$dir/repo" checkout -q --detach origin/change

  jq --arg url "$pr_url" '{number: 1, url: $url, title, body,
    baseRefName: "main", headRefName: "change", state: "OPEN", isDraft: false,
    comments: [], reviews: [], commits: []}' "$pair/case.json" >"$dir/gh/prs/1.json"
}

review() { # <dir>
  local dir home log code=0 name init head
  dir=$(realpath -e -- "$1")
  home=$dir/home log=$dir/run.log
  [[ -n ${DEEPSEEK_API_KEY-} ]] || misuse "DEEPSEEK_API_KEY is not set"
  [[ ${REVIEW_DEADLINE-} =~ ^[0-9]+$ ]] || misuse "REVIEW_DEADLINE is not a time in seconds since the epoch"
  [[ ! -e $log ]] || misuse "$dir had its review"

  # All the agents get. Of the caller's own only what names no eval.
  local -a allowed=(
    "PATH=$PATH"
    "HOME=$home"
    "KATEGORY_LEAD_MODEL=$model"
    "KATEGORY_WORKER_MODEL=$model"
    "REVIEW_DEADLINE=$REVIEW_DEADLINE"
    "GH_REPO=${repo_url#https://github.com/}"
    "HARNESS_DRY_RUN_GH_STATE=$dir/gh"
  )
  # OpenCode's own, set by the check that puts a scripted model in DeepSeek's place.
  for name in OPENCODE_CONFIG_CONTENT OPENCODE_DISABLE_MODELS_FETCH; do
    [[ -z ${!name-} ]] || allowed+=("$name=${!name}")
  done

  init="state init --notes \"$dir/notes\" --flow pr-review --pr \"$pr_url\" --goal \"Review the pull request.\""
  head=$(head_of "$dir")
  cd "$dir/repo" || fail "no clone in $dir"
  # shellcheck disable=SC2064 # this trial's home, as it is now
  trap "stop_agents $(printf %q "$home")" EXIT
  trap 'exit 130' INT
  trap 'exit 143' TERM
  # In the background, as bash runs a trap only after a foreground command ends.
  # The key goes through stdin: every user can read a command line.
  # shellcheck disable=SC2016 # expands in the bash it starts
  env -i "${allowed[@]}" "$BASH" -c \
    'IFS= read -r DEEPSEEK_API_KEY; export DEEPSEEK_API_KEY; exec "$@" </dev/null' review \
    review-loop --store "$dir/$wrapper_dir/state" --pr "$pr_url" --sha "$head" --fuel balanced \
    --init "$init" --log "$log" -- "$offline_review" run --auto --agent review-lead \
    <<<"$DEEPSEEK_API_KEY" &
  wait "$!" || code=$?
  # 1: no review is stored, a result the report tells.
  [[ $code == [01] ]] || fail "review-loop exited $code"
}

# Killing review-loop alone would leave OpenCode running, and paying. Each
# process of the trial has its HOME, and no other has. One forked during a
# sweep is found by the next.
stop_agents() { # <the trial's HOME>
  local found environ pid
  # grep fails on a process that is gone or another user's.
  while found=$(grep -lzxF "HOME=$1" /proc/[0-9]*/environ 2>/dev/null || :) && [[ -n $found ]]; do
    while IFS= read -r environ; do
      pid=${environ#/proc/}
      kill -KILL "${pid%/environ}" 2>/dev/null || :
    done <<<"$found"
    sleep 0.1
  done
}

report() { # <dir> <day> <out>
  local dir day=$2 out=$3 code=0 head review used
  [[ $day =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]] || misuse "a day is as 2026-12-29, not $day"
  dir=$(realpath -e -- "$1")
  head=$(head_of "$dir")
  review=$(XDG_STATE_HOME=$dir/$wrapper_dir/state state report review --pr "$pr_url" --json --sha "$head") || code=$?
  # 3: unfinished, or none began.
  [[ $code == [03] ]] || fail "state report review exited $code"
  used=$(use "$dir" "$day")

  mkdir -p -- "$out"
  printf '%s' "$review" >"$out/review.json"
  printf '%s\n' "$used" >"$out/trial.json"
}

# What the trial's sessions used on this day, and the inputs of the calls in
# which an agent went looking for the answer, each as text. OpenCode counts
# cached and reasoning tokens apart from its input and output. A brief, a
# spawn's input, may name the repo with no agent looking, so spawns do not
# count. The agents could write to the db, so sqlite3 reads no init file and
# runs no command from it.
use() { # <dir> <day, already checked: it goes into the query>
  sqlite3 -init /dev/null -safe -batch -bail \
    "$1/$wrapper_dir/data/opencode/opencode.db" "
    WITH called(input) AS (
      SELECT json_extract(data, '\$.state.input') FROM session_part
      WHERE type = 'tool' AND json_extract(data, '\$.name') NOT IN ('spawn_agents', 'subagent')
    )
    SELECT json_object(
      'day', '$2',
      'input', coalesce(sum(tokens_input + tokens_cache_read + tokens_cache_write), 0),
      'cacheRead', coalesce(sum(tokens_cache_read), 0),
      'cacheWrite', coalesce(sum(tokens_cache_write), 0),
      'output', coalesce(sum(tokens_output + tokens_reasoning), 0),
      'cost', total(cost),
      'lookedAt', json((
        SELECT json_group_array(input) FROM called
        WHERE instr(lower(input), 'evals/reviewer') OR instr(lower(input), 'ivy-apps/kategory')
      )))
    FROM session_v2" </dev/null
}

# The commit under review, from the remote: the agents work in the clone.
head_of() { # <dir>
  git -C "$1/origin.git" rev-parse --verify refs/pull/1/head
}

misuse() {
  echo "eval-trial: $*" >&2
  exit 2
}

fail() {
  echo "eval-trial: $*" >&2
  exit 1
}

eval_trial "$@"
