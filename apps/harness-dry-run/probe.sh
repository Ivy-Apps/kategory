# shellcheck shell=bash disable=SC2154 # state_home and detached are set by harness-dry-run.sh
# The probe: a harness change's dry run on the committed HEAD, diffed check by
# check with the runs stored for a base ref. The base runs only when its key
# has no run stored, so nobody reruns main by hand. A key is (flow, fuel,
# harness outPath, tree hash); each side runs its own commit's cli in a
# throwaway worktree and stores its checks through probe_import. Exit codes:
# 0 no new failure, 1 a new failure, 2 usage or bad input, 3 a run gave no
# usable check, 4 the store failed.

# Runs the probe command $1 with its arguments, and exits.
probe_cli() {
  case $1 in
    probe-import)
      if $detached || [[ $# -ne 2 ]]; then usage; fi
      probe_db=$(probe_store)
      probe_import "$probe_db" "$2"
      ;;
    probe-export)
      if $detached; then usage; fi
      probe_sides "$@"
      ;;
    probe | probe-base) probe_sides "$@" ;;
    *) usage ;;
  esac
  exit
}

# `probe`, `probe-base` or `probe-export` $1 of flow $2 at Fuel $3 against the
# ref $4, origin/main by default. Every input is checked before the first
# prune, store, worktree or nix call. The probe holds no box lock: each side's
# run takes it.
probe_sides() {
  [[ $# -eq 3 || $# -eq 4 ]] || usage
  local command=$1 flow=$2 fuel=$3 ref=${4:-origin/main} base head id runs key
  case $flow in
    smoke)
      echo "probe: smoke prints no check to compare" >&2
      exit 2
      ;;
    *)
      # shellcheck disable=SC2310 # a predicate
      flow_settings "$flow" || usage
      ;;
  esac
  # shellcheck disable=SC2310 # a predicate
  known_fuel "$fuel" || usage
  probe_repo=$(git rev-parse --show-toplevel) || exit 2
  base=$(git -C "$probe_repo" rev-parse --verify --quiet --end-of-options "$ref^{commit}") || {
    echo "probe: $ref names no commit" >&2
    exit 2
  }
  case $command in
    probe) probe_clean_tree ;;
    probe-base | probe-export) ;;
    *) usage ;;
  esac
  if $detached; then detach "$@"; fi

  probe_db=$(probe_store)
  # Here, not only in the store calls below: errexit is off inside the command
  # substitution probe_count_runs runs in, so its own open would not stop a
  # store this probe cannot read before the sides run.
  probe_db_open "$probe_db"
  git -C "$probe_repo" worktree prune
  probe_tmp=$(mktemp -d)
  # bash runs it on a fatal TERM, HUP or INT too.
  trap probe_cleanup EXIT
  probe_key "$base" "$flow" "$fuel" >"$probe_tmp/base.json"
  case $command in
    probe-export) probe_export "$probe_db" "$probe_tmp/base.json" ;;
    probe-base) probe_side "$base" "$probe_tmp/base.json" "$(</proc/sys/kernel/random/uuid)" ;;
    probe)
      runs=$(probe_count_runs "$probe_db" "$probe_tmp/base.json")
      case $runs in
        0)
          key=$(jq -c . "$probe_tmp/base.json")
          echo "probe: no baseline for $ref $key: running it once" >&2
          probe_side "$base" "$probe_tmp/base.json" "$(</proc/sys/kernel/random/uuid)"
          ;;
        *) echo "probe: $runs stored runs for $ref" >&2 ;;
      esac
      head=$(git -C "$probe_repo" rev-parse --verify HEAD)
      probe_key "$head" "$flow" "$fuel" >"$probe_tmp/head.json"
      id=$(</proc/sys/kernel/random/uuid)
      probe_side "$head" "$probe_tmp/head.json" "$id"
      probe_diff "$probe_db" "$probe_tmp/base.json" "$id"
      ;;
    *) usage ;;
  esac
}

# The branch side runs HEAD as committed, so a tracked change not committed
# would run unseen by its key: refused.
probe_clean_tree() {
  local dirty
  dirty=$(git -C "$probe_repo" status --porcelain=v1 --untracked-files=no)
  [[ -z $dirty ]] || {
    printf 'probe: commit or stash these first: the probe runs HEAD as committed\n%s\n' "$dirty" >&2
    exit 2
  }
}

# The store's path, its dir private to the user. Made before any run, which
# points XDG_STATE_HOME at its own dir.
probe_store() {
  local dir=$state_home/agents/probe
  (umask 077 && mkdir -p "$dir") || exit 4
  echo "$dir/probe.db"
}

# The key of flow $2 at Fuel $3 on commit $1 as JSON: the outPath of that
# commit's harness and the hash of its harness-dry-run files. The files no
# whole flow runs are left out, so a change to them never splits a key: the
# probe's own, the evals and their runner, and the bats suites.
probe_key() {
  local harness listing kept tree
  harness=$(nix eval --raw "git+file://$probe_repo?rev=$1#harness-dry-run-harness.outPath") || {
    echo "probe: no harness-dry-run-harness at $1" >&2
    exit 2
  }
  [[ $harness =~ ^/nix/store/[0-9a-z]{32}-[^/]+$ ]] || {
    echo "probe: the harness at $1 is not a store path: $harness" >&2
    exit 2
  }
  # A commit from before the move to apps/ has its files under programs/. Drop
  # programs/ here once no probed commit predates the move.
  listing=$(git -C "$probe_repo" ls-tree -r --full-name "$1" -- apps/harness-dry-run programs/harness-dry-run)
  kept=$(jq -R -r 'select(test("\t(apps|programs)/harness-dry-run/(probe[^/]*|evals/.*|eval\\.sh|wall\\.sh|.*\\.bats)$") | not)' <<<"$listing")
  # ls-tree exits 0 on a path the commit lacks: every such commit would share
  # one key.
  [[ -n $kept ]] || {
    echo "probe: no harness-dry-run file at $1" >&2
    exit 2
  }
  tree=$(sha256sum <<<"$kept")
  jq -n --arg flow "$2" --arg fuel "$3" --arg harness "$harness" --arg tree "${tree%% *}" \
    '{flow: $flow, fuel: $fuel, harness: $harness, tree: $tree}'
}

# Runs the key file $2's flow and Fuel with the cli of commit $1, in a fresh
# worktree, and stores its checks as run $3. All its output goes to stderr,
# its stdout once it ends. A run with no usable check stores nothing and exits
# 3, whatever its own status.
probe_side() {
  local wt=$probe_tmp/$3 flow fuel status=0 checks
  flow=$(jq -r .flow "$2")
  fuel=$(jq -r .fuel "$2")
  git -C "$probe_repo" worktree add -q --detach "$wt" "$1" >&2
  echo "probe: running $flow $fuel at $1" >&2
  # A detached probe's HARNESS_DRY_RUN_DIR is its own run dir, not the side's.
  env -C "$wt" -u HARNESS_DRY_RUN_DIR nix run "$wt#harness-dry-run" -- "$flow" "$fuel" >"$wt.log" || status=$?
  cat "$wt.log" >&2
  case $status in
    0) ;;
    *) echo "probe: the run at $1 exited $status" >&2 ;;
  esac
  # set -e exits with probe_parse's 3.
  checks=$(probe_parse <"$wt.log")
  jq -n --slurpfile key "$2" --arg id "$3" --arg rev "$1" --argjson results "$checks" \
    '$key[0] + {version: 1, runs: [{runId: $id, rev: $rev, results: $results}]}' >"$wt.json"
  probe_import "$probe_db" "$wt.json"
}

# Removes the sides' worktrees and the probe's temp dir. A failure is said,
# never the exit code: the verdict stands.
probe_cleanup() {
  local wt
  for wt in "$probe_tmp"/*; do
    [[ ! -d $wt ]] || git -C "$probe_repo" worktree remove --force "$wt" ||
      echo "probe: could not remove the worktree $wt" >&2
  done
  rm -rf "$probe_tmp" || echo "probe: could not remove $probe_tmp" >&2
}
