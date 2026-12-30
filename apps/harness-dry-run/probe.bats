#!/usr/bin/env bats
# shellcheck disable=SC2016,SC2312 # a stub's body expands when the stub runs; a masked failure fails the assertion around it

load ../../tools/shell-check/test_helper
load probe-test-helper

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export XDG_STATE_HOME="$BATS_TEST_TMPDIR/state"
  export TMPDIR="$BATS_TEST_TMPDIR/tmp"
  mkdir -p "$HOME" "$TMPDIR"
  git config --global user.name probe-test
  git config --global user.email probe-test@example.invalid
  store_dir="$XDG_STATE_HOME/agents/probe"

  # A repo whose origin/main is its first commit, holding a dry-run file, a
  # probe file, a suite and a doc.
  repo="$BATS_TEST_TMPDIR/repo"
  git init -q "$repo"
  cd "$repo" || return 1
  mkdir -p apps/harness-dry-run docs
  echo v1 >apps/harness-dry-run/verify.sh
  echo p1 >apps/harness-dry-run/probe.sh
  echo t1 >apps/harness-dry-run/verify.bats
  echo d1 >docs/a.md
  git add -A
  git commit -q -m base
  git update-ref refs/remotes/origin/main HEAD
  base=$(git rev-parse HEAD)

  # nix: eval answers one harness outPath at every rev; run is a side's cli,
  # logging its rev, cwd, HARNESS_DRY_RUN_DIR and flake, then printing
  # out.<rev> if there is one, else out.
  stub nix "echo \"\$*\" >>'$BATS_TEST_TMPDIR/nix.log'
case \$1 in
  eval) printf %s /nix/store/0123456789abcdfghijklmnpqrsvwxyz-claude-kategory ;;
  run)
    rev=\$(git rev-parse HEAD)
    echo \"\$rev \$PWD \${HARNESS_DRY_RUN_DIR-unset} \$2\" >>'$BATS_TEST_TMPDIR/runs.log'
    out='$BATS_TEST_TMPDIR/out.'\$rev
    [ -e \"\$out\" ] || out='$BATS_TEST_TMPDIR/out'
    cat \"\$out\"
    ;;
esac"
  printf 'side says hi\nPASS a\nPASS b\n' >"$BATS_TEST_TMPDIR/out"

  assemble_cli
}

# Commits $2 as the content of the file $1, and prints the new HEAD.
commit_change() {
  echo "$2" >"$repo/$1"
  git -C "$repo" commit -q -am "change $1"
  git -C "$repo" rev-parse HEAD
}

# The revs the sides ran at, one per line, in order.
side_revs() { [ ! -e "$BATS_TEST_TMPDIR/runs.log" ] || cut -d ' ' -f 1 "$BATS_TEST_TMPDIR/runs.log"; }

side_runs() { side_revs | wc -l; }

# The sides' worktrees and temp files are gone: only the repo's own worktree
# is left and TMPDIR is empty.
cleaned_up() {
  [ "$(git -C "$repo" worktree list | wc -l)" -eq 1 ] || fail "worktrees left: $(git -C "$repo" worktree list)"
  [ -z "$(ls -A "$TMPDIR")" ] || fail "left in TMPDIR: $(ls -A "$TMPDIR")"
}

@test "B1: the key is the same for the same inputs, from a subdirectory too; a dry-run file splits it, a probe file, an eval file or a suite does not" {
  harness_dry_run probe-base happy Max "$base"
  run -0 --separate-stderr harness_dry_run probe-export happy Max "$base"
  local stored=$output
  [ "$(jq '.runs | length' <<<"$stored")" -eq 1 ]

  cd "$repo/apps"
  run -0 --separate-stderr harness_dry_run probe-export happy Max "$base"
  [ "$output" = "$stored" ]

  commit_change apps/harness-dry-run/probe.sh p2
  commit_change apps/harness-dry-run/verify.bats t2
  run -0 --separate-stderr harness_dry_run probe-export happy Max HEAD
  [ "$output" = "$stored" ]

  local file
  for file in evals/first-call/case.json eval.sh eval-suite.sh wall.sh; do
    mkdir -p "$(dirname "$repo/apps/harness-dry-run/$file")"
    echo e1 >"$repo/apps/harness-dry-run/$file"
    git -C "$repo" add -A
    git -C "$repo" commit -q -m "add $file"
    run --separate-stderr harness_dry_run probe-export happy Max HEAD
    [ "$output" = "$stored" ] || fail "$file splits the key: $stderr"
  done

  commit_change apps/harness-dry-run/verify.sh v2
  run -2 --separate-stderr harness_dry_run probe-export happy Max HEAD
  [ "$output" = "" ]
  run -2 --separate-stderr harness_dry_run probe-export happy Low "$base"
}

@test "a commit from before the move to apps/ is keyed by its programs/ files, the probe's own left out" {
  mkdir programs
  git mv apps/harness-dry-run programs/harness-dry-run
  git commit -q -m "before the move"
  harness_dry_run probe-base happy Max HEAD

  commit_change programs/harness-dry-run/probe.sh p2
  run -0 --separate-stderr harness_dry_run probe-export happy Max HEAD

  commit_change programs/harness-dry-run/verify.sh v2
  run -2 --separate-stderr harness_dry_run probe-export happy Max HEAD
}

@test "a commit with no dry-run file is refused with 2 before any side runs" {
  git rm -q -r apps/harness-dry-run
  git commit -q -m "no dry run"

  run -2 --separate-stderr harness_dry_run probe-base happy Max HEAD

  [[ $stderr == *"no harness-dry-run file at $(git rev-parse HEAD)"* ]]
  [ "$(side_runs)" -eq 0 ]
  cleaned_up
}

@test "B2: with a run stored for the base key, a probe runs only the branch" {
  local head
  head=$(commit_change apps/harness-dry-run/verify.sh v2)
  harness_dry_run probe-base happy Max
  rm "$BATS_TEST_TMPDIR/runs.log"

  run -0 --separate-stderr harness_dry_run probe happy Max

  [ "$(side_revs)" = "$head" ]
  [[ $stderr != *"no baseline"* ]]
  [ "$output" = $'pass\ta\tbase 1/1\npass\tb\tbase 1/1\nprobe: 0 new failures' ]
}

@test "B3: with nothing stored a probe says so and runs the base once, and the next probe runs only the branch" {
  local head
  head=$(commit_change apps/harness-dry-run/verify.sh v2)

  run -0 --separate-stderr harness_dry_run probe happy Max
  [ "$(side_revs)" = "$base"$'\n'"$head" ]
  [[ $stderr == *"no baseline for origin/main"* ]]

  rm "$BATS_TEST_TMPDIR/runs.log"
  run -0 --separate-stderr harness_dry_run probe happy Max
  [ "$(side_revs)" = "$head" ]
  [[ $stderr != *"no baseline"* ]]
}

@test "with equal keys and an empty store a probe runs twice, and its run counts for the base after" {
  commit_change docs/a.md d2

  run -0 --separate-stderr harness_dry_run probe happy Max
  [ "$(side_runs)" -eq 2 ]
  [ "$output" = $'pass\ta\tbase 1/1\npass\tb\tbase 1/1\nprobe: 0 new failures' ]

  run -0 --separate-stderr harness_dry_run probe happy Max
  [ "$(side_runs)" -eq 3 ]
  [ "$output" = $'pass\ta\tbase 2/2\npass\tb\tbase 2/2\nprobe: 0 new failures' ]
}

@test "a new failure exits 1 with only the diff on stdout and the sides' output on stderr" {
  local head
  head=$(commit_change apps/harness-dry-run/verify.sh v2)
  printf 'side says hi\nPASS a\nFAIL b\n' >"$BATS_TEST_TMPDIR/out.$head"

  run -1 --separate-stderr harness_dry_run probe happy Max

  [ "$output" = $'pass\ta\tbase 1/1\nnew failure\tb\tbase 1/1\nprobe: 1 new failures' ]
  [[ $stderr == *"side says hi"* ]]
  cleaned_up
}

@test "a base run with no check exits 3 and stores nothing" {
  commit_change apps/harness-dry-run/verify.sh v2
  printf 'side says hi\nERROR case 1\n' >"$BATS_TEST_TMPDIR/out"

  run -3 --separate-stderr harness_dry_run probe happy Max

  [ "$(side_runs)" -eq 1 ]
  [ "$output" = "" ]
  run -2 --separate-stderr harness_dry_run probe-export happy Max
  cleaned_up
}

@test "a branch run with no check exits 3 and keeps the base it stored" {
  local head
  head=$(commit_change apps/harness-dry-run/verify.sh v2)
  : >"$BATS_TEST_TMPDIR/out.$head"

  run -3 --separate-stderr harness_dry_run probe happy Max

  [ "$(side_runs)" -eq 2 ]
  run -0 --separate-stderr harness_dry_run probe-export happy Max
  [ "$(jq '.runs | length' <<<"$output")" -eq 1 ]
  run -2 --separate-stderr harness_dry_run probe-export happy Max HEAD
}

@test "a tracked change not committed is refused before anything runs; probe-base still runs" {
  echo d2 >docs/a.md
  touch untracked

  run -2 --separate-stderr harness_dry_run probe happy Max

  [[ $stderr == *"docs/a.md"* ]]
  [[ $stderr != *"untracked"* ]]
  [ ! -e "$BATS_TEST_TMPDIR/nix.log" ]
  run -0 --separate-stderr harness_dry_run probe-base happy Max
}

@test "a bad flow, fuel, ref or argument count is refused with 2 before any store or nix call" {
  local args
  for args in "probe smoke Max" "probe-base smoke Max" "probe nope Max" "probe happy High" \
    "probe happy Max nosuchref" "probe happy" "probe happy Max origin/main extra" \
    "probe-import" "--detach probe-export happy Max" "--detach probe-import x.json"; do
    # shellcheck disable=SC2086 # each case is its words
    run --separate-stderr harness_dry_run $args

    [ "$status" -eq 2 ] || fail "$args: status $status"
    [ ! -e "$BATS_TEST_TMPDIR/nix.log" ] || fail "$args: called nix"
    [ ! -e "$store_dir" ] || fail "$args: made the store"
  done
  run -2 --separate-stderr harness_dry_run probe smoke Max
  [[ $stderr == *"smoke prints no check"* ]]
  run -2 --separate-stderr harness_dry_run probe happy Max nosuchref
  [[ $stderr == *"nosuchref names no commit"* ]]
}

@test "a side runs its own commit's cli in a worktree there, without the caller's run dir, and leaves nothing behind" {
  export HARNESS_DRY_RUN_DIR="$BATS_TEST_TMPDIR/detached-run"
  commit_change docs/a.md d2

  run -0 --separate-stderr harness_dry_run probe-base happy Max

  local rev cwd dir flake
  read -r rev cwd dir flake <"$BATS_TEST_TMPDIR/runs.log"
  [ "$rev" = "$base" ]
  [ "$cwd" != "$repo" ]
  [ "$flake" = "$cwd#harness-dry-run" ]
  [ "$dir" = unset ]
  grep -qx "eval --raw git+file://$repo?rev=$base#harness-dry-run-harness.outPath" "$BATS_TEST_TMPDIR/nix.log"
  grep -qx "run $cwd#harness-dry-run -- happy Max" "$BATS_TEST_TMPDIR/nix.log"
  cleaned_up
}

@test "a lower-case fuel finds the runs stored at its level" {
  harness_dry_run probe-base happy Low

  run -0 --separate-stderr harness_dry_run probe-export happy low

  [ "$(jq -r .fuel <<<"$output")" = Low ]
  [ "$(jq '.runs | length' <<<"$output")" -eq 1 ]
}

@test "the store lives under the state home in a dir only the user reads" {
  harness_dry_run probe-base happy Max

  [ -f "$store_dir/probe.db" ]
  [ "$(stat -c %a "$store_dir")" = 700 ]
}

@test "a store that fails exits 4, never the 1 of a new failure" {
  # A dir where the store file goes: sqlite3 cannot open it.
  mkdir -p "$store_dir/probe.db"
  commit_change apps/harness-dry-run/verify.sh v2

  run -4 --separate-stderr harness_dry_run probe happy Max

  [ "$(side_runs)" -eq 0 ]
  cleaned_up
}

@test "a newer store or another program's SQLite file is refused with 2 before any side runs" {
  # A store holding a base run, as a newer probe would leave it.
  harness_dry_run probe-base happy Max
  sqlite3 "$store_dir/probe.db" "PRAGMA user_version = 2;"
  cp "$store_dir/probe.db" "$BATS_TEST_TMPDIR/newer.db"
  sqlite3 "$BATS_TEST_TMPDIR/foreign.db" "PRAGMA application_id = 42; CREATE TABLE t (x);"
  rm "$BATS_TEST_TMPDIR/nix.log" "$BATS_TEST_TMPDIR/runs.log"
  commit_change apps/harness-dry-run/verify.sh v2

  local db command
  for db in newer foreign; do
    cp "$BATS_TEST_TMPDIR/$db.db" "$store_dir/probe.db"
    for command in probe probe-base probe-export; do
      run --separate-stderr harness_dry_run "$command" happy Max

      [ "$status" -eq 2 ] || fail "$db, $command: status $status"
      [[ $stderr == *"is not a version 1 probe store"* ]] || fail "$db, $command: $stderr"
      [ ! -e "$BATS_TEST_TMPDIR/nix.log" ] || fail "$db, $command: called nix"
    done
  done
  cleaned_up
}

@test "an export imported into an empty store exports the same, and a bad document is refused with 2" {
  harness_dry_run probe-base happy Max
  harness_dry_run probe-base happy Max
  harness_dry_run probe-export happy Max >"$BATS_TEST_TMPDIR/export.json"
  export XDG_STATE_HOME="$BATS_TEST_TMPDIR/other-state"

  run -0 --separate-stderr harness_dry_run probe-import "$BATS_TEST_TMPDIR/export.json"
  run -0 --separate-stderr harness_dry_run probe-export happy Max
  [ "$output" = "$(cat "$BATS_TEST_TMPDIR/export.json")" ]
  [ "$(jq '.runs | length' <<<"$output")" -eq 2 ]

  echo '{"version": 2}' >"$BATS_TEST_TMPDIR/bad.json"
  run -2 --separate-stderr harness_dry_run probe-import "$BATS_TEST_TMPDIR/bad.json"
}

@test "a TERM mid-run still removes the sides' worktrees" {
  # The side signals the probe: the furthest ancestor running the cli.
  stub nix "case \$1 in
  eval) printf %s /nix/store/0123456789abcdfghijklmnpqrsvwxyz-claude-kategory ;;
  run)
    pid=\$PPID
    while [ \"\$pid\" -gt 1 ]; do
      if tr '\\0' ' ' </proc/\$pid/cmdline | grep -q '$BATS_TEST_TMPDIR/harness-dry-run probe-base'; then probe=\$pid; fi
      pid=\$(cut -d ' ' -f 4 /proc/\$pid/stat)
    done
    kill -TERM \"\$probe\"
    ;;
esac"

  run -143 --separate-stderr harness_dry_run probe-base happy Max

  cleaned_up
}
