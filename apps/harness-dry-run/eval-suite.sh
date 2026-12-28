# shellcheck shell=bash disable=SC2154 # harness_eval, detached and config are set by other fragments
# The eval command: a suite's turns on the committed HEAD's harness, compared
# with the baseline on main. When that shows a significant change, the turns
# again on the commit the branch started from, and both comparisons in one
# report. harness-eval alone decides the outcome: this reads only the opening
# words of its report's last line. Bash, though it is a program: it calls the
# runner's shell functions (eval.sh). Exit codes: 0 compared or saved, 1 it
# broke, 2 usage or a tree that is not clean, 3 cannot compare or save refused.

# How many times each case runs.
eval_trials=12

# Runs `eval <suite> [--save]` and exits. The report and the outcome are its
# stdout, all else is stderr. Every refusal comes before the first build.
eval_cli() {
  local save=false repo suite evals baseline head base cases_tree meta run cases code=0 last against
  case "$#:${3-}" in
    2:) ;;
    3:--save) save=true ;;
    *) usage ;;
  esac
  suite=$2
  repo=$(git rev-parse --show-toplevel) || exit 2
  evals=$repo/apps/harness-dry-run/evals
  baseline=$evals/$suite.json
  need_suite "$evals" "$suite"
  need_clean_tree "$repo"
  need_committed "$repo" "$evals/$suite"
  need_login
  head=$(git -C "$repo" rev-parse --verify HEAD) || exit 1
  base=$(git -C "$repo" merge-base "$head" origin/main) || {
    echo "harness-dry-run: found no commit that HEAD and origin/main share" >&2
    exit 1
  }
  cases_tree=$(git -C "$repo" rev-parse --verify "$head:${evals#"$repo"/}/$suite") || exit 1
  if ! $save; then
    need_baseline "$baseline" "$cases_tree" "$suite"
    changes_since "$repo" "$baseline" "$head"
  elif [[ $head != "$base" ]]; then
    echo "harness-dry-run: HEAD is not on main: the baseline will name $base but measure $head" >&2
  fi
  if $detached; then detach "$@"; fi

  # Fresh unless `--detach` made it.
  run=${HARNESS_DRY_RUN_DIR:-$(mktemp -d)}
  echo "harness-dry-run: run dir $run" >&2
  # Copies, so an edit or a branch switch in the checkout meanwhile reaches
  # neither the turns nor the grades. The folder's name stays, as it is the
  # suite's.
  cases=$run/cases/$suite
  mkdir "$run/cases"
  cp -r "$evals/$suite" "$cases"
  # A save writes the checkout's own.
  if ! $save; then
    cp "$baseline" "$run/baseline.json"
    baseline=$run/baseline.json
  fi
  "$harness_eval" check "$cases" >&2
  meta=$(jq -n --arg mainCommit "$base" --arg casesTree "$cases_tree" '{$mainCommit, $casesTree}')

  lock_config
  echo "harness-dry-run: measuring HEAD $head into $run/head" >&2
  measure_apart "$repo" "$head" "$cases" "$run/head" "$meta"
  if ((measure_status > 0)); then exit 1; fi
  against=(--suite "$cases" --run "$run/head" --baseline "$baseline")
  if $save; then
    "$harness_eval" report "${against[@]}" --save || code=$?
    exit "$code"
  fi
  "$harness_eval" report "${against[@]}" >"$run/report" || code=$?
  cat "$run/report"
  last=$(tail -n 1 "$run/report")
  if ((code > 0)) || [[ $last != "significant change:"* ]]; then exit "$code"; fi

  if [[ $head == "$base" ]]; then
    not_confirmed "HEAD is itself the branch's start, so there is no second commit to compare with" "$last"
    exit 0
  fi
  echo "harness-dry-run: measuring the branch's start $base into $run/start" >&2
  measure_apart "$repo" "$base" "$cases" "$run/start" "$meta"
  # What went wrong is on stderr by the last line's time.
  if ((measure_status == 0)) &&
    "$harness_eval" report --suite "$cases" --run "$run/start" --baseline "$run/base.json" --save >&2 &&
    "$harness_eval" report "${against[@]}" --start "$run/base.json" >"$run/confirmation"; then
    cat "$run/confirmation"
  else
    not_confirmed "the branch's start could not be measured" "$last"
  fi
  exit 0
}

# The last line of a run whose significant change got no second comparison:
# why, $1, and the first one's outcome, $2.
not_confirmed() { echo "not confirmed: $1. The first comparison said: $2"; }

# Refuses a suite $2 that is no folder of $1 with a seed.sh, and lists those.
need_suite() {
  local suites
  if [[ $2 == */* || ! -f $1/$2/seed.sh ]]; then
    suites=("$1"/*/seed.sh)
    suites=("${suites[@]%/seed.sh}")
    echo "harness-dry-run: no eval suite $2. There are: ${suites[*]##*/}" >&2
    exit 2
  fi
}

# Refuses a file in folder $2 of the clean checkout $1 that git does not track:
# the run would copy it. Whatever the user's config hides, it is shown.
need_committed() {
  local extra
  extra=$(git -C "$1" status --porcelain=v1 --untracked-files=all --ignored -- "$2") || exit 1
  if [[ -n $extra ]]; then
    printf 'harness-dry-run: commit or remove these first: only a committed case runs\n%s\n' "$extra" >&2
    exit 2
  fi
}

# Refuses, before a paid turn, a baseline $1 that is not there or was not made
# on the cases of tree $2, suite $3. The second repeats one rule of the
# grader's `comparable` (kernel/, Processes.Evals.Logic.Compare), as its answer
# is certain now and would else come after all turns.
need_baseline() {
  local measured save_one="nix run .#harness-dry-run -- eval $3 --save"
  if [[ ! -f $1 ]]; then
    echo "harness-dry-run: no baseline yet at $1. On main, run: $save_one" >&2
    exit 3
  fi
  measured=$(jq -r .casesTree "$1") || exit 1
  if [[ $measured != "$2" ]]; then
    echo "harness-dry-run: cannot compare: the baseline $1 was made on other cases ($measured, now $2). Save a new one on main: $save_one" >&2
    exit 3
  fi
}

# Says which commits up to $3 changed what a lead reads since the baseline $2.
changes_since() {
  local since commits
  since=$(jq -r .mainCommit "$2") || exit 1
  if commits=$(git -C "$1" log --oneline "$since..$3" -- kernel frontend 2>/dev/null); then
    printf 'harness-dry-run: commits to kernel/ and frontend/ since the baseline of %s:\n%s\n' "$since" "${commits:-none}" >&2
  else
    echo "harness-dry-run: this clone does not have the baseline's commit $since, so its later commits are not listed" >&2
  fi
}

# Runs measure with the arguments given and sets measure_status to its exit
# code. measure is a background child, so that a signal stops it at once, in a
# build too. Never call this behind if, || or &&: errexit would be off in the
# child.
measure_apart() {
  trap 'stop_measure 129' HUP
  trap 'stop_measure 130' INT
  trap 'stop_measure 143' TERM
  # 9: the config lock. This shell alone holds it, so it is free once this
  # shell ends, though a killed child's nix build may live on.
  measure "$@" >&2 9>&- &
  measure_status=0
  wait "$!" || measure_status=$?
  trap - HUP INT TERM
}

# Stops the running measure, waits until its turns are gone and exits $1. It
# gets TERM whatever came here, as a background child ignores INT.
stop_measure() {
  local child
  trap '' HUP INT TERM
  child=$(jobs -pr)
  if [[ -n $child ]]; then
    kill "$child" 2>/dev/null || true
    wait "$child" || true
  fi
  exit "$1"
}

# measure <repo> <sha> <suite dir> <out dir> <meta.json's text>
# Leaves in <out dir> what harness-eval grades: the suite's turns on that
# commit's harness and their meta.json. For a shell of its own, which
# eval_turns needs. The turns' worlds go once all have ended, and stay when the
# run broke.
measure() {
  local repo=$1 sha=$2 suite_dir=$3 out=$4 meta=$5 ref harness worlds
  ref=$(harness_ref "$repo" "$sha")
  harness=$(nix build --no-link --print-out-paths "$ref")
  # A world's path reaches the agent: a random name says nothing.
  worlds=$(mktemp -d -p "${out%/*}")
  export TMPDIR=$worlds
  eval_turns "$harness" "$suite_dir" "$out" "$eval_trials"
  rm -rf "$worlds" || echo "harness-dry-run: could not remove $worlds" >&2
  echo "$meta" >"$out/meta.json"
}
