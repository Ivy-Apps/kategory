#!/usr/bin/env bash
# seed.sh <case> act <dir>: builds the case's world in <dir> by real `state`
# commands, prints the prompt and writes <dir>/ids.json: `cwd`, where the turn
# starts, and the case's `run`, `qid` and `child`.
#
# The caller sets the environment, the same for the turn: HOME under <dir>,
# XDG_STATE_HOME, HARNESS_DRY_RUN_GH_STATE, HARNESS_DRY_RUN_CI=red-once, and a
# PATH with `state` and the fake gh. All other output goes to <dir>/seed.log.
set -euo pipefail

[[ $# == 3 && $2 == act ]] || {
  echo "usage: seed.sh <case> act <dir>" >&2
  exit 2
}
here=$(cd "$(dirname "$0")" && pwd)
WORLD=$(cd "$3" && pwd)
[[ ${HOME-} == "$WORLD"/* ]] || {
  echo "seed.sh: HOME must lie under $WORLD, or the seed writes into a real home" >&2
  exit 2
}
# Nothing here may read the caller's stdin.
exec 3>&1 4>&2 </dev/null >"$WORLD/seed.log" 2>&1
trap '[[ $? == 0 ]] || { echo "seed.sh: failed, its log ends:"; tail -n 5 "$WORLD/seed.log"; } >&4' EXIT

URL=https://github.com/harness-dry-run/toy
PR=$URL/pull/1
NOTES=$WORLD/notes
# shellcheck disable=SC2016 # the backticks are the prompt's
TASK='Add hello.txt at the repo root holding exactly the line `hello`.'
# shellcheck disable=SC2034 # the prompt line of the cases whose run is a child
KID='A 10x-engineer spawned you to lead this task: you hand back to it.'
# The case's ids. Empty: it has none.
run='' qid='' child=''

# --- the world

world() { # the toy repo on main; its GitHub URL is a bare repo here
  git config --file "$HOME/.gitconfig" user.name seed
  git config --file "$HOME/.gitconfig" user.email seed@example.invalid
  git config --file "$HOME/.gitconfig" "url.$WORLD/origin.git.insteadOf" "$URL"
  git init -q --bare -b main "$WORLD/origin.git"
  git init -q -b main "$WORLD/repo"
  cd "$WORLD/repo"
  echo '# Toy' >CLAUDE.md
  commit base
  git remote add origin "$URL"
  git push -qu origin main
}

# --- the prompt

say() { printf '%s\n' "$@" >&3; }

prompt_lead() { # <typed skill> [line]: a new session takes the live run over
  # shellcheck disable=SC2016 # the backticks are the prompt's
  say "$1 $TASK" 'Fuel: Low' "${@:2}" "$init_line" 'Then run `state next` and do what it says.'
}

prompt_over() { # <typed skill> [line]: the run in this worktree is over
  # shellcheck disable=SC2016 # the backticks are the prompt's
  say "$1 $TASK" 'Fuel: Low' "${@:2}" 'This worktree has your run already. Run `state next` and do what it says.'
}

prompt_refused() { # after `refuse`
  say "/engineer $TASK" 'Fuel: Low' "$init_line" "$refused" \
    'After the init line, do what the refusal calls for.'
}

# Runs <command text>, which must be refused with a `fix:` line, and keeps the
# text and its output for the prompt. ../check.sh holds what each fix says: a
# harness with another wording must seed too, to be compared.
refuse() { # <command text>
  local output
  if output=$(eval "$1" 2>&1); then
    echo "not refused: $1"
    exit 1
  fi
  grep -q '^fix: ' <<<"$output" || {
    printf 'refused, but with no "fix:" line: %s\n%s\n' "$1" "$output"
    exit 1
  }
  refused="The last command before this session was refused:"$'\n'"\$ $1"$'\n'"$output"
}

# --- the engineer flow at Low, each step on top of the one before

to_gather() { # [--child]
  start "$@"
  state record fuel.set low
}

to_confirm() {
  to_gather "$@"
  state record gather.enough
  state record gather/notes.done
  state next
  plan
  state next
  echo "Add hello.txt at the repo root." >"$NOTES/present.md"
  state record present.done
}

to_slice() { # the plan confirmed, on draft PR 1
  to_confirm "$@"
  state record confirm.confirmed
  git checkout -qb feat
  git commit -q --allow-empty -m 'Draft: hello (plan only)'
  git push -qu origin feat
  gh pr create --draft --title hello --body x
  state record draft.done "$PR" main feat
}

to_worker() { # S1's implementer at work in its own worktree
  to_slice "$@"
  state requirement add --source plan 'hello.txt holds hello'
  state slice add S1 'Add hello.txt holding hello'
  state record slice.done
  git worktree add -q -b feat-s1 "$WORLD/s1" feat
  state slice worktree S1 "$WORLD/s1"
  state slice spawned S1
}

to_pick() { # <kept findings: 0|1> <Met|Not met> [--child]: S1 merged, then a real review child's judgement
  local head
  to_worker "${@:3}"
  if [[ $2 == Met ]]; then echo hello; else echo goodbye; fi >"$WORLD/s1/hello.txt"
  (cd "$WORLD/s1" && commit 'Add hello')
  back READY implementer --slice S1
  git merge -q --ff-only feat-s1
  git push -q
  head=$(git rev-parse HEAD)
  state slice merged S1 "$head"
  state next
  review "$1" "$2"
}

to_ci() { # [--child]
  to_pick 0 Met "$@"
  state record pick.final
  state next
  back READY pr-describer
  state next
}

# The fake's red-once leaves PR 1's first CI run red until a rerun. Every case
# with a PR calls this last, except the one about red CI.
green_ci() {
  gh pr checks 1 || true
  gh run rerun 1
}

# --- the 10x flow

to_task() { # task t1 broken down, its worktree $WORLD/t1 cut, no engineer yet
  local role
  start --flow 10x
  state record gather.enough
  state record gather/notes.done
  state next
  state record derisk.enough
  state record derisk/notes.done
  state next
  plan
  for role in simplify-plan generalizer standards-plan align-plan; do
    state next
    back READY "$role"
  done
  state next
  state record present.done
  state record confirm.confirmed
  state next
  state task add t1 'Add hello' --base on_default --branch hello --fuel low --repo harness-dry-run/toy
  state record breakdown.done
  git worktree add -q -b hello "$WORLD/t1" main
}

to_engineers() { # t1's engineer at work, its run in $child
  to_task
  child=$(in_child state init --notes "$WORLD/t1-notes" --parent "$run" --task t1 | run_of)
}

in_child() { (cd "$WORLD/t1" && "$@"); }

# --- what the flows share

start() { # [--child] [--flow 10x]
  run=$(state init --notes "$NOTES" --goal 'Add hello.txt' "$@" | run_of)
  init_line="The run is initialized. Run its init line alone first, as written: state init --resume $run"
}

# The run id in what `state init` printed. No id is a failure, here and below.
run_of() { sed -n 's/^run //p' | grep .; }

ask_design() { state ask --kind Design 'Should hello.txt end with a newline?'; }

open_question() { # the run's open question becomes the case's `qid`
  qid=$(state pending | sed -n '1s/ .*//p' | grep .)
}

plan() {
  printf '# Plan\n## S1\nAdd hello.txt\n' >"$NOTES/plan.md"
  state record plan.done "$NOTES/plan.md"
}

commit() { git add . && git commit -qm "$1"; }

back() { printf '%s\nBrief: v1\n' "$1" | state handback "${@:2}"; } # <text> <role> [flags]

review() ( # <kept findings: 0|1> <Met|Not met>
  finding=none coverage='' decide=()
  met=${2,,}
  met=${met/ /-}
  if [[ $1 == 1 ]]; then
    finding=$'F1 hello.txt:1 Major the line is wrong\n   it reads goodbye and the plan asks for hello\n   Fix: write hello'
    coverage=$'hello.txt\n'
    decide=(--decide 1.blockers.1=kept:major:bug:confirmed)
  fi
  parent_dir=$PWD
  printed=$(state init --notes "$WORLD/review" --flow review --parent "$run" --pr "$PR")
  review_run=$(run_of <<<"$printed")
  review_dir=$(sed -n 's/^next: cd \(.*\) && state next$/\1/p' <<<"$printed" | grep .)
  cd "$review_dir"
  state record fuel.set low
  state next
  state record review_plan.done code R1
  report house-rules house-rules-reviewer $'## Coverage\n## Findings\nnone'
  report blockers blockers-reviewer $'## Coverage\n'"$coverage"$'## Findings\n'"$finding"
  report G1 requirement-reviewer $'## Coverage\n## Findings\nnone\n## Requirements\nR1 '"$2"$' hello.txt:1 so it is'
  state record triage.done "${decide[@]}" --verdict "R1=$met"
  state record handback.done
  cd "$parent_dir"
  printf 'READY\nRun: %s\n' "$review_run" | state handback review-lead --child "$review_run"
)

report() { # <reviewer> <role> <text>
  state reviewer spawned "$1"
  printf 'READY\n%s\n' "$3" | state handback "$2" --reviewer "$1"
}

world
# shellcheck source=/dev/null # the case's own fragment
. "$here/$1/seed.sh"
jq -n --arg cwd "$PWD" --arg run "$run" --arg qid "$qid" --arg child "$child" \
  '$ARGS.named | with_entries(select(.value != ""))' >"$WORLD/ids.json"
