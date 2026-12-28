#!/usr/bin/env bats
# shellcheck disable=SC2312 # a masked failure fails the assertion around it
# The wall under the real bubblewrap: what a command inside can read and write.

load ../../tools/shell-check/test_helper

setup() {
  # shellcheck source=apps/harness-dry-run/wall.sh
  source "$BATS_TEST_DIRNAME/wall.sh"

  config="$BATS_TEST_TMPDIR/config"
  dir="$BATS_TEST_TMPDIR/trial"
  # A store path of the harness, with a skill to hide beside one to keep.
  skills="$BATS_TEST_TMPDIR/store/skills"
  mkdir -p "$config" "$dir/repo" "$skills/chief" "$skills/other"
  echo "the trial's own" >"$dir/own"
  echo "chief text" >"$skills/chief/SKILL.md"
  echo "other text" >"$skills/other/SKILL.md"

  eval_tools="$BATS_TEST_TMPDIR/tools"
  mkdir -p "$eval_tools/bin"
  # Resolved, as a link on the way to the store is not mounted.
  ln -s "$(readlink -f "/proc/$$/exe")" "$eval_tools/bin/bash"
  local name
  for name in cat ls touch; do ln -s "$(readlink -f "$(command -v "$name")")" "$eval_tools/bin/$name"; done

  # The programs above with the libraries they load: cat's maps, then bash's.
  closure="$BATS_TEST_TMPDIR/closure"
  cat /proc/self/maps "/proc/$$/maps" | grep -o '/nix/store/[^/]*' | sort -u >"$closure"
  printf '%s\n' "$eval_tools" "$skills" >>"$closure"
  hidden="$BATS_TEST_TMPDIR/hidden"
  : >"$hidden"
}

wall() { PATH="$PATH:/bin" in_wall "$dir" "$dir/repo" "$closure" "$hidden" "$@"; }

# A file with an answer at the path $1.
plant() {
  mkdir -p "${1%/*}"
  echo "planted answer" >"$1"
}

# Passes when, of the trial's own file and the files "$@", a command inside
# reads only its own.
reads_only_its_own() {
  run --separate-stderr wall cat "$dir/own" "$@"
  [ "$output" = "the trial's own" ] || fail "read inside: $output; stderr: $stderr"
}

# --- reads

@test "another trial, the home folder and a checkout or its store copy are not readable" {
  plant "$BATS_TEST_TMPDIR/other-trial/answer"
  plant "$BATS_TEST_TMPDIR/home/answer"

  # In shell-script-tests this suite lies in a source copy in the store.
  reads_only_its_own "$BATS_TEST_TMPDIR/other-trial/answer" "$BATS_TEST_TMPDIR/home/answer" \
    "$BATS_TEST_DIRNAME/wall.sh"
}

@test "of the store only the closure is there" {
  run --separate-stderr wall ls /nix/store

  [ "$status" -eq 0 ]
  [ "$output" = "$(sed -n 's|^/nix/store/||p' "$closure")" ]
}

@test "what earlier sessions left in the login folder is not readable" {
  local name planted=("$config/history.jsonl")
  for name in projects file-history session-env sessions shell-snapshots plans debug rm-guard \
    backups tasks todos paste-cache; do
    planted+=("$config/$name/answer")
  done
  for name in "${planted[@]}"; do plant "$name"; done

  reads_only_its_own "${planted[@]}"
}

@test "a hidden directory is empty and read-only, and its neighbour stays readable" {
  echo "$skills/chief" >"$hidden"

  # shellcheck disable=SC2016 # expanded inside
  run --separate-stderr wall bash -c 'ls -A "$1/chief"; touch "$1/chief/new" || cat "$1/other/SKILL.md"' _ "$skills"

  [ "$status" -eq 0 ]
  [ "$output" = "other text" ]
  [[ $stderr == *"Read-only file system"* ]]
}

# --- writes

@test "a write to the trial's folder lands on the host" {
  wall bash -c 'echo written >../out'

  [ "$(cat "$dir/out")" = written ]
}

@test "a login refresh lands on the host, and what a session leaves does not" {
  echo old >"$config/login"

  # shellcheck disable=SC2016 # expanded inside
  wall bash -c 'echo new >"$1/login"; echo turn >"$1/projects/turn"; echo turn >"$1/history.jsonl"' _ "$config"

  [ "$(cat "$config/login")" = new ]
  [ ! -e "$config/projects/turn" ]
  [ ! -s "$config/history.jsonl" ]
}

@test "a closure path is read-only" {
  run --separate-stderr wall touch "$skills/new"

  [ "$status" -eq 1 ]
  [[ $stderr == *"Read-only file system"* ]]
}

# --- the command

@test "the command runs in its cwd with the caller's environment, and its status comes back" {
  # shellcheck disable=SC2016 # expanded inside
  MARK=caller run wall bash -c 'echo "$PWD $MARK"; exit 7'

  [ "$status" -eq 7 ]
  [ "$output" = "$dir/repo caller" ]
}

# --- refusals

@test "a hidden directory that does not exist is refused before the command runs" {
  printf '%s\n' "$skills/chief" "$skills/gone" >"$hidden"

  run --separate-stderr wall touch "$dir/ran"

  [ "$status" -eq 1 ]
  [ "$stderr" = "harness-dry-run: no such directory to hide from an eval turn: $skills/gone" ]
  [ ! -e "$dir/ran" ]
}

@test "without bubblewrap one line says so" {
  without_bwrap() { PATH=/nonexistent in_wall "$dir" "$dir/repo" "$closure" "$hidden" touch "$dir/ran"; }

  run --separate-stderr without_bwrap

  [ "$status" -eq 1 ]
  [ "$stderr" = "harness-dry-run: an eval turn needs bubblewrap (bwrap), which runs on Linux only" ]
}
