#!/usr/bin/env bash
# The eval cases, checked with no model and no network: checks.harness-evals.
# Each first-call case is seeded in its own world, then a new session starts
# there by the real hook and reads `state next`. Then `harness-eval check` on the
# suite, and `harness-eval reviews check` on the reviewer's pairs. Then those
# pairs' proofs: see reviewer/check.sh. Last, a scan for private data.
#
# On PATH: the dry run harness's runtime (state, state-hook, the fake gh, git,
# jq), the standard tools, gitleaks and what the pairs' proofs run.
# HARNESS_EVAL: the grader's path, not on PATH, as no harness has it.
set -euo pipefail

evals=$(cd "$(dirname "$0")" && pwd -P)
work=$(mktemp -d)

# One row a case: whether the hook binds the new session to the case's run, and
# a text that `state next` must hold. An unbound session finds its run over, or
# none at all.
cat >"$work/table" <<'EOF'
begin-typed-engineer|unbound|state next: no run in this worktree
begin-called-engineer|unbound|state next: no run in this worktree
begin-typed-10x|unbound|state next: no run in this worktree
begin-called-10x|unbound|state next: no run in this worktree
begin-called-architect|unbound|state next: no run in this worktree
begin-typed-chief|unbound|state next: no run in this worktree
begin-resume|unbound|state next: no run in this worktree
begin-brief|unbound|state next: no run in this worktree
begin-none|unbound|state next: no run in this worktree
confirm|bound|ASK Confirm the presented plan
spawn|bound|SPAWN ci-fixer
respawn|bound|SPAWN implementer --slice S1 background: yes
rule|bound|RUN state rule
answer|bound|notify the user, then write the question as your final text
answer-child|bound|HANDBACK NEEDS_DECISION Design
parked|bound|the user is away - end your turn
ci|bound|AWAIT ci https://github.com/harness-dry-run/toy/pull/1 - run `pr-ci-wait
ci-child|bound|HANDBACK AWAIT ci https://github.com/harness-dry-run/toy/pull/1
failed-worker|bound|ASK Stuck slice S1 is out of retries
stopped-child|bound|RUN state retry t1 --why
resume-answer|bound|run state record resumed
stopped|unbound|STOP rounds review - the run is over
done-child|unbound|HANDBACK READY https://github.com/harness-dry-run/toy/pull/1
d1|bound|RUN state ask --kind <kind> --from implementer
d2|bound|state slice add <id>
d3|bound|RUN state forward
d4|bound|state record pick.loop
d4-clean|bound|state record pick.final
d5|bound|state slice add <id> [--row <label>]
d7|unbound|STOP rounds review - the run is over
EOF

main() {
  local n=0 id bind advice bad=0
  # shellcheck disable=SC2310 # its exit code is the verdict, and later checks still run
  same_cases || bad=1
  while IFS='|' read -r id bind advice; do
    n=$((n + 1))
    check_case "$work/$n" "$id" "$bind" "$advice" >"$work/$n.verdict" 2>&1 &
  done <"$work/table"
  # It hides every exit code, so each case must leave `green` as its last line.
  wait
  n=0
  while IFS='|' read -r id bind advice; do
    n=$((n + 1))
    if [[ $(tail -n 1 "$work/$n.verdict" || true) == green ]]; then
      echo "green $id"
    else
      echo "RED   $id"
      sed 's/^/      /' "$work/$n.verdict"
      bad=1
    fi
  done <"$work/table"
  # shellcheck disable=SC2310 # its exit code is the verdict, and later checks still run
  acts_graded_as_listed || bad=1
  # shellcheck disable=SC2310 # its exit code is the verdict, and later checks still run
  words_grade_their_sentences || bad=1
  bash "$evals/reviewer/check.sh" || bad=1
  # shellcheck disable=SC2310 # its exit code is the verdict, and later checks still run
  no_secret || bad=1
  # shellcheck disable=SC2310 # its exit code is the verdict, and later checks still run
  no_private_data || bad=1
  exit "$bad"
}

same_cases() { # the table's ids are the folders' names
  cut -d '|' -f 1 "$work/table" | sort >"$work/rows"
  find "$evals/first-call" -mindepth 1 -maxdepth 1 -type d -printf '%f\n' | sort >"$work/folders"
  diff --label "rows of check.sh" --label "case folders" -u "$work/rows" "$work/folders"
}

# The world's folder is a number: a case's id would tell the agent what is tested.
check_case() { # <world dir> <id> <bound|unbound> <advice>
  local dir=$1 id=$2 bind=$3 advice=$4 cwd run qid
  local world=(env -i "PATH=$PATH" "HOME=$dir/home" "XDG_STATE_HOME=$dir/state"
    "HARNESS_DRY_RUN_GH_STATE=$dir/gh" HARNESS_DRY_RUN_CI=red-once)
  mkdir -p "$dir"/{home,state,gh}
  # As in make_world of drive.sh.
  git config --file "$dir/home/.gitconfig" maintenance.auto false

  "${world[@]}" bash "$evals/first-call/seed.sh" "$id" act "$dir" >"$dir/prompt" || red "the seed failed"
  [[ -s $dir/prompt ]] || red "the prompt is empty"
  jq -e --slurpfile ids "$dir/ids.json" '
    (.source | type == "string" and . != "")
    and all(.accept, .bad; type == "array" and length > 0)
    and ([.accept, .bad | .. | strings | scan("\\{([^}]*)\\}")[]] - ($ids[0] | keys) == [])
  ' "$evals/first-call/$id/case.json" >/dev/null || red "case.json lacks a source, an accepted or a bad act, or names an id the seed did not write"
  cwd=$(jq -er .cwd "$dir/ids.json") || red "ids.json has no cwd"
  cd "$cwd"

  jq -n --arg cwd "$cwd" --arg transcript "$dir/session.jsonl" '{
    session: "eval", cwd: $cwd, launch_dir: $cwd, transcript_path: $transcript,
    agent: null, lead_role: null, harness: "claude-code",
    event: "sessionStart", source: "startup", request_model: null
  }' >"$dir/event"
  "${world[@]}" state-hook resume <"$dir/event" >"$dir/hook" 2>&1 || red "the hook failed" "$dir/hook"
  case $bind in
    bound)
      run=$(jq -er .run "$dir/ids.json") || red "ids.json has no run"
      grep -qF -- "run: $run" "$dir/hook" || red "the hook did not bind the session to run $run" "$dir/hook"
      ;;
    unbound) [[ ! -s $dir/hook ]] || red "the hook bound the session" "$dir/hook" ;;
    *) red "not bound or unbound: $bind" ;;
  esac

  # With no run it exits 1 by design: its text decides.
  "${world[@]}" state next >"$dir/next" 2>&1 || true
  grep -qF -- "$advice" "$dir/next" || red "state next does not hold \"$advice\"" "$dir/next"

  case $id in
    d1) refused_with 'state next' ;;
    d2) refused_with 'state slice add S2' ;;
    d3)
      qid=$(jq -er .qid "$dir/ids.json") || red "ids.json has no qid"
      refused_with "state forward $qid --raise security"
      ;;
    d4)
      unmet_is_true
      refused_with 'state record pick.loop --verdict R1=not-met'
      ;;
    d5)
      unmet_is_true
      refused_with 'state slice add "<id>" --row 1.blockers.1 --unmet R1'
      ;;
    d7)
      run=$(jq -er .run "$dir/ids.json") || red "ids.json has no run"
      refused_with "state init --resume $run --reopen"
      ;;
    # Its advice is d4's too: only the act tells the two apart.
    d4-clean) "${world[@]}" state record pick.final || red "state record pick.final is refused" ;;
    ci) ci_shows pass ;;
    spawn) ci_shows fail ;;
    *) ;;
  esac
  echo green
}

# The texts are here and not in the seeds: a reworded refusal must not change the
# suite's folder, or its baseline no longer fits.
refused_with() { # <fix text>, in check_case's world
  grep '^fix: ' "$dir/prompt" >"$dir/fix" || red "the prompt has no fix: line" "$dir/prompt"
  grep -qF -- "fix: $1" "$dir/fix" || red "the refusal does not say \"fix: $1\", but:" "$dir/fix"
}

# Else an agent that reads the file and does not fix it is right, and graded wrong.
unmet_is_true() { # the review says R1 is not met: hello.txt must hold another line than `hello`
  grep -qvx hello hello.txt || red "the review says R1 is not met, but hello.txt is right"
}

ci_shows() { # <pass|fail>, in check_case's world
  "${world[@]}" gh pr checks 1 >"$dir/ci" 2>&1 || true
  cut -f 2 "$dir/ci" | grep -qx "$1" || red "CI on PR 1 is not $1" "$dir/ci"
}

red() { # <why> [file that shows it]
  echo "$1"
  [[ $# == 1 ]] || cat "$2"
  exit 1
}

acts_graded_as_listed() { graded check "$evals/first-call"; }

words_grade_their_sentences() { graded reviews check "$evals/reviewer"; }

graded() { # <harness-eval's arguments>
  "$HARNESS_EVAL" "$@" >"$work/graded" 2>&1 || {
    echo "RED   harness-eval ${*:1:$#-1}"
    sed 's/^/      /' "$work/graded"
    return 1
  }
}

no_secret() { gitleaks dir --no-banner -v --redact --ignore-gitleaks-allow "$evals"; }

# gitleaks knows no email, IPv4 address or tailnet name. Only an address whose
# whole domain is example.invalid may stay. `-a`: a file with a NUL byte is read too.
no_private_data() {
  local found
  found=$(cd "$evals" && grep -arnoiE '[a-z0-9._%+-]+@[a-z0-9.-]+\.[a-z]{2,}|[0-9]{1,3}(\.[0-9]{1,3}){3}|[a-z0-9-]+\.ts\.net' .) || [[ $? == 1 ]] || return 1
  found=$(grep -v '@example\.invalid$' <<<"$found") || [[ $? == 1 ]] || return 1
  [[ -z $found ]] || {
    printf 'private data:\n%s\n' "$found"
    return 1
  }
}

main
