# shellcheck shell=bash
# What the script suites share. They run the `.sh` beside them, so a value Nix
# would splice in is a variable the suite sets, and what the script calls is a stub.

bats_require_minimum_version 1.5.0

# `git commit` starts maintenance in the background. Its repack removes empty
# object directories, so it can remove the one the next commit just made, and
# that commit fails.
export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=maintenance.auto GIT_CONFIG_VALUE_0=false

# A program named $1 on PATH, with $2 as its body. It finds bash through the
# suite's own: the build sandbox has no /usr/bin/env.
stub() {
  local bin="$BATS_TEST_TMPDIR/bin"
  mkdir -p "$bin"
  printf '#!%s\n%s\n' "$BASH" "$2" >"$bin/$1"
  chmod +x "$bin/$1"
  PATH="$bin:$PATH"
}

# The script $2 on PATH as the program $1, under the shell options
# writeShellApplication runs it with: for a script another one calls by name.
script_on_path() {
  stub "$1" "exec '$BASH' -euo pipefail '$2' \"\$@\""
}

# Fails the test with $*: bats runs a test under `set -e`, which ignores a
# failed `! cmd`, so an assertion that something is false reads
# `! cmd || fail "..."`.
fail() {
  echo "FAIL: $*" >&2
  return 1
}

# Fails with the file that explains why.
fail_showing() {
  cat "$1" >&2
  fail "$2"
}

# Background processes, stopped and reaped when the test ends, even a failed
# one, so none outlives its world. A process holding bats's fd 3 would hang the
# run until it exits.
background=()
in_background() {
  "$@" >/dev/null 2>&1 3>&- &
  background+=("$!")
}
# TERM first, as timeout -k does: a program may clean up in a TERM trap, and a
# KILL at once would orphan what it started. KILL is for one still alive after
# the wait. Without /proc `dead` is true at once, so nothing is killed.
stop_background() {
  local pid
  [ "${#background[@]}" -eq 0 ] || {
    kill "${background[@]}" || true
    for pid in "${background[@]}"; do
      wait_until_seconds=5 wait_until dead "$pid" || kill -KILL "$pid" || true
    done
    wait "${background[@]}" || true
  } 2>/dev/null
}
# A process that was killed stays a zombie until reaped, so check its state.
# shellcheck disable=SC2312 # a process gone mid-read fails the comparison, as it should
alive() { [ -e "/proc/$1" ] && [ "$(cut -d " " -f 3 "/proc/$1/stat")" != Z ]; }
dead() { ! alive "$1"; }

# A writer frozen halfway: with a program in the background copying from the
# FIFO $1, feeds it $2 and returns once that much stands in a file under the
# directory $3. finish_write feeds it the rest, $1, and waits for the program.
# Opened for reading too, so a program that died cannot hang the open.
write_half() {
  exec 8<>"$1"
  printf %s "$2" >&8
  wait_until grep -rqF -- "$2" "$3"
}
finish_write() {
  printf %s "$1" >&8
  exec 8>&-
  wait "${background[-1]}"
}

# How long wait_until waits: wall-clock, so a loaded runner gets the same time,
# and generous, since only a broken test reaches it.
export wait_until_seconds=30

# Runs the command "$@" until it succeeds, or fails naming it once
# wait_until_seconds pass. It runs in this shell, so it can be a function, but
# never `!`: negate with a named function, as `dead` does. Exported, with
# wait_for: a stub can wait on the test.
wait_until() {
  local deadline=$((SECONDS + wait_until_seconds))
  until "$@" >/dev/null; do
    [ "$SECONDS" -lt "$deadline" ] || {
      echo "not within ${wait_until_seconds}s: $*" >&2
      return 1
    }
    sleep 0.02
  done
}
wait_for() { wait_until test -e "$1"; }
export -f wait_until wait_for
