# shellcheck shell=bash disable=SC2154 # Nix sets the package values first
# The per-worktree ghcid session behind `<name>-quick-typecheck` and
# `<name>-quick-test`: a GHCi kept warm, so asking whether the code typechecks
# costs a reload, not a build. Ported from Ivy-Apps/haskell-template's
# nix/ghcid. Nix sets before it: name (the dev shell it spawns), package_dir,
# source_dirs, skipped_dirs, test_flags, failure_report, respawn_on and version.
#
# What looks arbitrary:
# - The next call respawns the session after a cabal file edit: else an added
#   module leaves a stale `All good` for ever. Not ghcid's own `--restart`: it
#   takes longer than settle_seconds, so the waiting caller gave up on it.
# - Each session touches $session before cabal reads the cabal files. A verdict
#   counts only when newer than that stamp and it newer than every cabal file:
#   ghcid never sees a cabal edit, yet reloads the modules edited with it.
# - State lives outside the worktree: an output file under ghcid's watch makes
#   it re-trigger on its own writes.
# - Kills go by process tree: the GHCi ghcid owns carries nothing to match on.
# - quick-test runs in the same session through ghcid's `--test` hook, so a
#   worktree holds one GHCi. It runs the unit suite (`testSuites.test`) only.
#   Unfiltered it runs that suite compiled, faster for all of it, and writes
#   no failure report: `--rerun` reruns the last filtered run's failures.
# - A typecheck first waits for a verdict newer than every source, then
#   touches the reload trigger twice and takes only a verdict written after the
#   second touch: ghcid never interrupts a running load, so a load that began
#   before the first touch still writes after it, with the old sources. Its
#   rounds only move forward: 0, 1, 2, then accept. Only round 0 compares
#   sources with the verdict: a forced reload rewrites it, which hides a new
#   module ghcid does not watch.

idle_seconds=1800 # a session can hold up to 16 GB: reclaim it after 30m unused
# For a verdict, before giving up loudly. Above a slow cold load, and under the 5
# minutes an agent's prompt cache lives. Not 180: a background subagent's command
# moves to the background at that age anyway, so a shorter wait saves nothing.
wait_seconds=270
spawn_seconds=10 # until a spawned daemon must show in the process table
# A live daemon that has not rewritten its verdict in this long never will: the
# stale input is outside its module graph.
settle_seconds=30
# For systemd to forget a stopped scope: under a second as measured. Below
# spawn_seconds: the holder of the start lock waits this long before it spawns,
# and a caller that lost the lock gives the daemon only spawn_seconds to show.
unload_seconds=8
test_seconds=600
poll_seconds=0.2
death_log_lines=40

# Exits 0 when the package typechecks, 1 with GHC's errors when not, and 2
# with the reason when no verdict could be had.
run_quick_typecheck() {
  enter_session
  typecheck
}

# With a filter (see parse_quick_test), the examples it selects run in the
# session: exit 0 when they pass, 1 when they fail, none match or the code does
# not typecheck, 2 on a usage error or when no answer could be had. Without
# one, the `<name>-test` runner of the same suite. Either way it first says how
# many spec modules the other suites hold, which it never runs.
run_quick_test() {
  enter_session
  parse_quick_test "$@"
  report_skipped
  if [ "$#" -eq 0 ]; then
    exec nix run "$root#$name-test"
  fi
  # shellcheck disable=SC2310 # a predicate
  if "$rerun" && ! failures_recorded; then
    printf '%s: no failure recorded in %s, so nothing to rerun\n' "$name" "$failure_report" >&2
    exit 0
  fi
  typecheck
  request_run
  await_run
  report_run "${matches[@]}"
}

# Sets `matches`, hspec's `--match` patterns, ORed, and `rerun` from
# quick-test's arguments. `-m`/`--match` starts a pattern, as hspec's rerun
# hint prints it; the bare words after it join it, as `just` drops quoting. A
# word ending in `Spec` or `.hs` selects the modules of the spec files it names
# (spec_patterns). Other bare words join one pattern. `--rerun` reruns the
# last run's failures. Exits 2 on anything else, and on arguments that select
# nothing, such as a bare `-m`: hspec would run the whole suite.
parse_quick_test() {
  matches=()
  rerun=false
  local words="" given=$#
  while [ "$#" -gt 0 ]; do
    case $1 in
      -m | --match)
        add_match "$words"
        words=""
        ;;
      --rerun) rerun=true ;;
      -*) quick_test_usage ;;
      *Spec | *.hs)
        add_match "$words"
        words=""
        spec_patterns "$1"
        ;;
      *) words=${words:+$words }$1 ;;
    esac
    shift
  done
  add_match "$words"
  if [ "$given" -gt 0 ] && [ "${#matches[@]}" -eq 0 ] && ! "$rerun"; then
    quick_test_usage
  fi
}

quick_test_usage() {
  printf 'usage: %s-quick-test [--rerun] [FooSpec | path/FooSpec.hs | -m pattern | word]...\n' "$name" >&2
  exit 2
}

add_match() {
  [ -z "$1" ] || matches+=("$1")
}

# Adds the describe path hspec-discover gives each spec file the token $1
# names: `/State.Foo/` for <feature>/tests/State/FooSpec.hs. A bare `FooSpec`
# names every FooSpec.hs, a path the one whose path it ends with or that ends
# with it: the script runs in the package dir, so a path from the repository
# root is longer. A module name, `State.FooSpec`, is read as its path. A source
# module's path names its spec's: <feature>/State/Foo.hs, `/State.Foo/`.
# Says which modules it found, as a basename repeats across dirs.
spec_patterns() {
  local token=$1 dir paths path module
  local -a found=() patterns
  [[ "$token" == *.hs ]] || token=${token//./\/}.hs
  for dir in "${source_dirs[@]}"; do
    paths=$(find "$dir" -type f -name "${token##*/}")
    while IFS= read -r path; do
      if [[ "/$path" == *"/$token" || "/$token" == *"/$path" ]]; then
        # From its first capitalized folder: those above it are the package's.
        [[ "$path" =~ (^|/)([[:upper:]].*)$ ]] || continue
        module=${BASH_REMATCH[2]}
        module=${module%.hs}
        module=${module//\//.}
        found+=("${module%Spec}")
      fi
    done <<<"$paths"
  done
  if [ "${#found[@]}" -eq 0 ]; then
    printf '%s: no spec file matches "%s"\n' "$name" "$1" >&2
    exit 2
  fi
  printf '%s: %s runs %s\n' "$name" "$1" "${found[*]}" >&2
  patterns=("${found[@]/#//}")
  matches+=("${patterns[@]/%//}")
}

# One line per suite quick-test never runs: its runner call names its spec dir
# too (default.nix). Counts modules, not examples: those only a run can count.
report_skipped() {
  local dir specs
  for dir in "${skipped_dirs[@]}"; do
    specs=$(find "$dir" -type f -name '*Spec.hs' -printf x)
    printf '%s: skipped %s spec modules in %s (run %s-%s)\n' "$name" "${#specs}" "$dir" "$name" "$dir" >&2
  done
}

# hspec reruns the whole suite when its report is missing or lists no failure.
failures_recorded() {
  [ -s "$failure_report" ] && ! grep -q 'failureReportPaths = \[\]' "$failure_report"
}

# $1: the session's state directory, $2: its worktree root. Kills the daemon
# after idle_seconds unused or once the worktree is removed, and ends with it.
run_ghcid_watchdog() {
  session_paths "$1"
  local used
  while sleep 60; do
    pgrep -f "$daemon_match" >/dev/null || return 0
    used=$(stat -c %Y "$lastuse")
    if [ ! -d "$2" ] || [ "$((EPOCHSECONDS - used))" -ge "$idle_seconds" ]; then
      kill_matching "$daemon_match"
      return 0
    fi
  done
}

# Run from the package directory: names this worktree's session files.
enter_session() {
  local key
  root=$(git rev-parse --show-toplevel)
  key=$(sha256sum <<<"$PWD")
  # Cabal allows one .cabal file in a package directory.
  cabal_files=(*.cabal cabal.project)
  session_paths "${XDG_CACHE_HOME:-$HOME/.cache}/haskell-ghcid/${key:0:16}"
}

session_paths() {
  state=$1
  outf=$state/out
  logf=$state/log
  stamp=$state/started
  session=$state/session
  lock=$state/lock
  lastuse=$state/lastuse
  test_request=$state/test.request
  test_trigger=$state/test.trigger
  test_report=$state/test.report
  test_result=$state/test.result
  # Unique per worktree, so it finds this daemon with no PID file to go stale.
  daemon_match="ghcid .*--outputfile $outf"
  watchdog_match="$name-ghcid-watchdog $state"
}

typecheck() {
  ensure_daemon
  local status=0
  # shellcheck disable=SC2310 # the status is the verdict
  await_verdict || status=$?
  case "$status" in
    0) report ;;
    2) no_answer "the ghcid daemon exited" ;;
    3)
      # GHCi stops at the first module that fails, so a red verdict still holds:
      # the stale files are ones it never reached.
      # Not `$(report)`: its `exit 2` would end only the subshell and read as red.
      # shellcheck disable=SC2310 # its status is the verdict
      if ! report >/dev/null; then
        report || true
        printf '%s: ghcid stops before these, so they are unchecked:\n' "$name" >&2
        stale_inputs >&2
        exit 1
      fi
      printf '%s\n' \
        "$name: ghcid is not watching these, so they cannot be checked. A new" \
        "module needs registering in ${cabal_files[0]}; a scratch file needs deleting." >&2
      stale_inputs >&2
      exit 2
      ;;
    *)
      printf '%s: no verdict within %ss; see %s\n' "$name" "$wait_seconds" "$logf" >&2
      exit 2
      ;;
  esac
}

# Exits 2 with the reason $1 and the end of the session's log.
no_answer() {
  local log why=$1
  # shellcheck disable=SC2310 # a predicate
  ! killed_for_memory || why+=" (out of memory: killed by the kernel)"
  printf '%s: %s. The end of %s:\n' "$name" "$why" "$logf" >&2
  # ghcid pads every screen it renders with blank lines.
  log=$(grep -v '^[[:space:]]*$' "$logf" || true)
  tail -n "$death_log_lines" <<<"$log" >&2
  exit 2
}

# Whether the kernel OOM-killed a process of this session's scope: --collect
# drops the unit and its result, so only the journal still says so. The id is
# systemd's SD_MESSAGE_UNIT_OUT_OF_MEMORY. The unit's own result, `oom-kill`, is
# logged over a second later, too late for the caller. False where there is no
# journal.
killed_for_memory() {
  command -v journalctl >/dev/null || return 1
  local since unit killed
  since=$(stat -c %.6Y "$stamp")
  unit=$(scope_unit).scope
  killed=$(journalctl --user --quiet --output=cat --since "@$since" \
    --unit "$unit" MESSAGE_ID=fe6faa94e7774663a0da52717891d8ef 2>/dev/null || true)
  [ -n "$killed" ]
}

# Losing the lock is no error: its holder is starting the daemon we wait for.
ensure_daemon() {
  mkdir -p "$state"
  touch "$lastuse"
  # shellcheck disable=SC2310 # predicates
  if needs_start && acquire_lock; then
    # shellcheck disable=SC2310 # a predicate
    if needs_start; then
      kill_matching "$daemon_match"
      kill_matching "$watchdog_match"
      start_daemon
    fi
    rm -rf "$lock"
  fi
}

needs_start() {
  pgrep -f "$daemon_match" >/dev/null || return 0
  local stamped="" file
  [ ! -f "$stamp" ] || stamped=$(<"$stamp")
  [ "$stamped" = "$version" ] || return 0
  for file in "${respawn_on[@]/#/$root/}" "${cabal_files[@]}"; do
    [ ! "$file" -nt "$stamp" ] || return 0
  done
  return 1
}

# `mkdir` is the portable atomic mutex: two callers at once must not each
# spawn a daemon of many GB.
acquire_lock() {
  if mkdir "$lock" 2>/dev/null; then
    printf '%s\n' "$$" >"$lock/owner"
    return 0
  fi
  reclaim_lock
}

# Takes a lock whose owner died. Possession first: `mv` is atomic, so of two
# callers that saw the same dead owner exactly one wins, and a live owner gets
# its lock back untouched.
reclaim_lock() {
  local claim=$lock.claim.$$ owner
  mv "$lock" "$claim" 2>/dev/null || return 1
  owner=$(cat "$claim/owner" 2>/dev/null || true)
  if [ -n "$owner" ] && kill -0 "$owner" 2>/dev/null; then
    mv "$claim" "$lock" 2>/dev/null || rm -rf "$claim"
    return 1
  fi
  rm -rf "$claim"
  mkdir "$lock" 2>/dev/null || return 1
  printf '%s\n' "$$" >"$lock/owner"
}

# The daemon runs in the package's dev shell, so its toolchain is evaluated
# here, once per spawn, not on every call. Its log holds this session only.
# The watchdog stays outside the memory scope: it is tiny, and must outlive a
# daemon the scope's cap killed.
start_daemon() {
  rm -f "$outf" "$session"
  : >"$test_request"
  printf '%s\n' "$version" >"$stamp"
  : >"$logf"
  local -a scope=()
  local hook
  hook=$(test_hook)
  # shellcheck disable=SC2310 # a predicate
  if ghci_slice_defined; then
    scope=(systemd-run --user --scope --collect --quiet
      --unit="$(scope_unit)" --slice=ghci.slice
      -p MemoryMax=16G -p MemorySwapMax=0)
    stop_scope
  fi
  # A subshell detaches them: macOS has no setsid.
  (
    close_inherited
    nohup "${scope[@]}" nix develop "$root#$name" --no-warn-dirty --quiet -c \
      ghcid --command "$name-repl $(printf %q "$session")" --outputfile "$outf" --no-title \
      --test "$hook" --reload "$test_trigger" \
      >>"$logf" 2>&1 </dev/null &
    nohup "$name-ghcid-watchdog" "$state" "$root" >>"$logf" 2>&1 </dev/null &
  )
}

# The daemon outlives its caller, so a lock the caller holds on a descriptor
# (`flock`) would stay held with it.
close_inherited() {
  local fd
  for fd in /dev/fd/*; do
    fd=${fd##*/}
    [ "$fd" -le 2 ] || exec {fd}>&-
  done
}

scope_unit() {
  local escaped
  escaped=$(systemd-escape --path "$PWD")
  printf 'ghcid-%s' "$escaped"
}

# A dead ghcid leaves its scope loaded while a GHCi child still ends, up to the
# 90 s stop timeout after an OOM kill, and systemd refuses a second unit of one
# name. SIGKILL first, or `stop` waits that long too. The unit stays loaded after
# `stop` returns while the kernel still frees a big GHCi's memory, so this waits
# for that as well. No scope is no error.
stop_scope() {
  local unit load deadline=$((EPOCHSECONDS + unload_seconds))
  unit=$(scope_unit).scope
  systemctl --user kill --signal=KILL "$unit" 2>/dev/null || true
  systemctl --user stop "$unit" 2>/dev/null || true
  while [ "$EPOCHSECONDS" -lt "$deadline" ]; do
    load=$(systemctl --user show -p LoadState --value "$unit" 2>/dev/null || true)
    [ "$load" = loaded ] || return 0
    sleep "$poll_seconds"
  done
}

# Only the factory defines this user slice (modules/home/factory). There GHCi
# runs in its own scope under it, so a GHCi past its cap is OOM-killed alone:
# left in the claude-rc@ unit, oomd kills that whole unit, every session with
# it. The scope is named after the package directory, so a worktree's escaped
# path prefixes its scopes' names: `factory-ctl kill ghcid` stops them by that
# (software-factory/ctl/memory.sh; checks.ghci-scope-names pins the names).
# Elsewhere (macOS, a laptop) the daemon starts as a plain process. Defined
# means a unit file: systemd reports any slice name `loaded`, file or not.
ghci_slice_defined() {
  command -v systemctl >/dev/null || return 1
  local unit_file
  unit_file=$(systemctl --user show -p FragmentPath --value ghci.slice 2>/dev/null) || return 1
  [ -n "$unit_file" ]
}

# Returns 0 once the verdict describes what is on disk, 2 once the daemon is
# gone, 3 once it is alive but no longer reacting (an input outside its module
# graph), 1 when wait_seconds run out. Round 0 waits for a verdict newer than
# every source, round 1 for a load that ends after the first request, round 2
# for one that ends after the second. Only round 0 checks the sources: a
# forced reload rewrites the verdict, so a module outside the graph is never
# newer than it afterwards.
await_verdict() {
  local deadline=$((EPOCHSECONDS + wait_seconds)) wrote_at seen=0 stale round=0
  spawned_by=$((EPOCHSECONDS + spawn_seconds))
  settled_by=$((EPOCHSECONDS + settle_seconds))
  while [ "$EPOCHSECONDS" -lt "$deadline" ]; do
    # shellcheck disable=SC2249 # round is 0, 1 or 2, and each has its arm
    # shellcheck disable=SC2310 # predicates
    case "$round" in
      0)
        stale=$(stale_inputs)
        if verdict_holds "$stale"; then
          request_reload
          round=1
        fi
        ;;
      1)
        if fresh; then
          request_reload
          round=2
        fi
        ;;
      2)
        if fresh && stale=$(stale_session) && verdict_holds "$stale"; then
          return 0
        fi
        ;;
    esac
    # shellcheck disable=SC2310 # a predicate
    daemon_alive || return 2
    # Every reload rewrites the verdict, so its mtime is the heartbeat.
    wrote_at=$(stat -c %Y "$outf" 2>/dev/null || echo 0)
    if [ "$wrote_at" -ne "$seen" ]; then
      seen=$wrote_at
      settled_by=$((EPOCHSECONDS + settle_seconds))
    elif [ "$seen" -gt 0 ] && [ "$EPOCHSECONDS" -ge "$settled_by" ]; then
      return 3
    fi
    sleep "$poll_seconds"
  done
  return 1
}

# ghcid already reloads on a change to the trigger (`--reload`).
request_reload() {
  touch "$test_trigger"
}

# Whether a load ended after the last request. True when the trigger is
# missing, so callers request first.
fresh() {
  [ "$outf" -nt "$test_trigger" ]
}

# A daemon spawned moments ago may not be in the process table yet.
daemon_alive() {
  [ "$EPOCHSECONDS" -lt "$spawned_by" ] || pgrep -f "$daemon_match" >/dev/null
}

# Whether the verdict is a finished load's and $1, the stale inputs, is empty.
verdict_holds() {
  local first=""
  [ ! -s "$outf" ] || read -r first <"$outf" || true
  # ghcid writes this when `cabal repl` exits, then exits itself.
  [ -n "$first" ] && [ -z "$1" ] && [ "$first" != "Ghcid has stopped." ]
}

# Prints what is newer than the verdict, so it does not describe the disk:
# sources against the verdict, cabal files against the session start.
stale_inputs() {
  stale_session
  # shellcheck disable=SC2310 # a predicate
  ! verdict_in_session ||
    find "${source_dirs[@]}" -type f -name '*.hs' -newer "$outf" -print -quit 2>/dev/null
}

# Prints the session stamp when the verdict predates the session, else the
# cabal files edited after the session started.
stale_session() {
  # shellcheck disable=SC2310 # a predicate
  if ! verdict_in_session; then
    echo "$session"
    return 0
  fi
  local file
  for file in "${cabal_files[@]}"; do
    [ ! "$file" -nt "$session" ] || printf '%s\n' "$file"
  done
}

verdict_in_session() {
  [ -f "$session" ] && [ "$outf" -nt "$session" ]
}

# Green is one line; red is GHC's output verbatim. Exits 2 when GHCi loaded no
# module: it unloads them all on an error ghcid cannot parse, such as a component
# missing from the repl, and ghcid calls that `All good (0 modules)`. Exits 2
# too when ghcid stopped: it writes that just before its process ends.
report() {
  local first=""
  read -r first <"$outf" || true
  # shellcheck disable=SC2094 # print_capped only names the file it reads
  case "$first" in
    "All good (0 modules"*) no_answer "GHCi loaded no module" ;;
    "Ghcid has stopped.") no_answer "the ghcid daemon exited" ;;
    "All good"*", at "*)
      printf '%s)\n' "${first%, at *}"
      return 0
      ;;
    "All good"*)
      printf '%s\n' "$first"
      return 0
      ;;
    *)
      print_capped "$outf" <"$outf"
      return 1
      ;;
  esac
}

# ghcid takes no commands once running, so a run is requested through files:
# the request id, then hspec's arguments, one per line. Touching the trigger
# reloads, and after a good load the hook runs it. Runs `matches` and, when
# `rerun`, the failures hspec recorded last time. The report path is absolute:
# GHCi's cwd is not the package dir.
request_run() {
  local -a args=(--no-color --format=failed-examples "${test_flags[@]}" "--failure-report=$PWD/$failure_report")
  local pattern
  for pattern in "${matches[@]}"; do
    args+=(--match "$pattern")
  done
  ! "$rerun" || args+=(--rerun)
  request_id="$$-$RANDOM-$EPOCHSECONDS"
  rm -f "$test_report" "$test_result"
  printf '%s\n' "$request_id" "${args[@]}" >"$test_request"
  request_reload
}

# Waits for this request's result: one for another id is a run it cut short.
await_run() {
  local deadline=$((EPOCHSECONDS + test_seconds))
  # shellcheck disable=SC2310 # a predicate
  until own_result; do
    # shellcheck disable=SC2310 # a predicate
    if ! daemon_alive; then
      no_answer "the ghcid daemon exited mid-run"
    fi
    # An edit between the typecheck and the run broke it.
    # shellcheck disable=SC2310 # its status is the verdict
    if fresh && ! report >/dev/null; then
      report
      exit 1
    fi
    if [ "$EPOCHSECONDS" -ge "$deadline" ]; then
      printf '%s: no result within %ss; see %s\n' "$name" "$test_seconds" "$logf" >&2
      exit 2
    fi
    sleep "$poll_seconds"
  done
}

own_result() {
  local line=""
  [ ! -s "$test_result" ] || read -r line <"$test_result" || true
  [ "${line%% *}" = "$request_id" ]
}

# The arguments: the filter's patterns. The result line is
# `<id> <examples> <failures>`, or `<id> aborted: <why>`.
report_run() {
  local result
  result=$(<"$test_result")
  result=${result#"$request_id "}
  # shellcheck disable=SC2094 # print_capped only names the file it reads
  case "$result" in
    aborted:*)
      printf '%s: the run %s; see %s\n' "$name" "$result" "$logf" >&2
      exit 2
      ;;
    "0 "*)
      {
        printf '%s: no test matches' "$name"
        printf ' "%s"' "$@"
        printf '\n'
      } >&2
      exit 1
      ;;
    *" 0") print_capped "$test_report" <"$test_report" ;;
    *)
      print_capped "$test_report" <"$test_report"
      exit 1
      ;;
  esac
}

# The `--test` expression: one line, every name qualified, since multi-unit
# GHCi refuses `:script` and `:module` and the hook sees no Prelude. Empty
# request: nothing. Else it runs the first unit's suite, the unit suite, with
# stdout on the report
# (`bracket` hands stdout back however the run ends). An async exception, such
# as the interrupt of the reload `request_run` triggers, writes no result and
# keeps the request, so the run that reload starts reruns it. Any other end
# clears the request if it still holds this id (another caller may have
# replaced it), then writes the result.
test_hook() {
  local -a parts=(
    "do { request <- Data.List.lines Data.Functor.<$> System.IO.readFile \"$test_request\""
    "; _ <- Control.Exception.evaluate (Data.List.length request)"
    "; case request of { [] -> Control.Monad.return ()"
    "; (rid : args) -> do { outcome <- Control.Exception.try (System.IO.withFile \"$test_report\" System.IO.WriteMode (\\report ->"
    "Control.Exception.bracket"
    "(GHC.IO.Handle.hDuplicate System.IO.stdout Control.Applicative.<* GHC.IO.Handle.hDuplicateTo report System.IO.stdout)"
    "(\\ghcid -> System.IO.hFlush System.IO.stdout Control.Monad.>> GHC.IO.Handle.hDuplicateTo ghcid System.IO.stdout)"
    "(\\_ -> System.Environment.withArgs args (Test.Hspec.Runner.hspecWithResult Test.Hspec.Runner.defaultConfig Main.spec))))"
    "; case outcome of { Data.Either.Left e | Data.Maybe.isJust (Control.Exception.fromException e :: Data.Maybe.Maybe Control.Exception.SomeAsyncException) -> Control.Exception.throwIO e"
    "; _ -> do { now <- Data.List.lines Data.Functor.<$> System.IO.readFile \"$test_request\""
    "; _ <- Control.Exception.evaluate (Data.List.length now)"
    "; Control.Monad.when (Data.List.take 1 now Data.Eq.== [rid]) (System.IO.writeFile \"$test_request\" \"\")"
    "; System.IO.writeFile \"$test_result\" (rid Data.List.++ \" \" Data.List.++ Data.Either.either"
    "(\\e -> \"aborted: \" Data.List.++ Control.Exception.displayException (e :: Control.Exception.SomeException))"
    "(\\summary -> Data.List.unwords (Data.List.map Text.Show.show [Test.Hspec.Runner.summaryExamples summary, Test.Hspec.Runner.summaryFailures summary]))"
    "outcome) } } } } }"
  )
  printf '%s ' "${parts[@]}"
}

# Kills every process matching $1 and its descendants, the whole tree listed
# before any signal, so no child is reparented out of sight mid-walk.
kill_matching() {
  local pid
  victims=()
  while read -r pid; do
    add_tree "$pid"
  done < <(pgrep -f "$1" || true)
  [ "${#victims[@]}" -gt 0 ] || return 0
  kill -TERM "${victims[@]}" 2>/dev/null || true
  sleep 0.5
  kill -KILL "${victims[@]}" 2>/dev/null || true
}

add_tree() {
  local child
  victims+=("$1")
  while read -r child; do
    add_tree "$child"
  done < <(pgrep -P "$1" || true)
}
