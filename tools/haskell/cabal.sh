# shellcheck shell=bash disable=SC2154 # Nix sets the package values first
# The cabal runners of a Haskell package (tools/haskell), run in its
# directory with its toolchain on PATH. Nix sets before it: cabal_file,
# source_dirs, components, hlint_flags, typos_config, test_flags, failure_report
# (quick-test's, under dist-newstyle) and bins, the variables the test suites
# read naming a built executable.

run_build() {
  seed_dist
  run_logged build_all
}

# Every component, the test suites too: cabal.project enables tests.
build_all() {
  cabal build -v1 all
}

# A unit suite $1, or with more arguments the examples of it `--match`
# selects, which must be at least one. Builds only that suite: `cabal test`
# builds a suite's own dependencies, so one feature's edit compiles no other.
run_test() {
  test_run test_suite "$@"
}

# As run_test, for a suite whose specs run the package's executables: builds
# every component first and exports bins.
run_test_bins() {
  test_run test_with_bins "$@"
}

# Runs the suite $2 through the function $1, with the hspec options the
# words after them make.
test_run() {
  refuse_unlisted "$cabal_file"
  local how=$1 suite=$2
  shift 2
  local -a options
  hspec_options "$@"
  seed_dist
  run_logged "$how" "$suite" "${options[@]}"
}

# Fills the caller's options with a suite's hspec options. Any words are one
# pattern, which must match an example.
hspec_options() {
  options=(--no-color --format=failed-examples "${test_flags[@]}")
  if [ "$#" -gt 0 ]; then
    options+=(--match "$*" --fail-on=empty)
  fi
}

# hpc's report on the library modules after the unit suite $1, or the examples
# of it the words after it select, and a file of the code no example ran. A
# module no spec links is in neither. Unoptimized and in its own build dir, so
# dist-newstyle stays warm. A red suite is reported too, and fails the run.
run_coverage() {
  refuse_unlisted "$cabal_file"
  local suite=$1 dir=dist-coverage status=0 binary
  local -a options hpc_flags build=(-v1 "--builddir=$dir" --enable-coverage -O0)
  shift
  hspec_options "$@"
  run_logged cabal build "${build[@]}" "$suite"
  binary=$(cabal list-bin "${build[@]}" -v0 "$suite")
  # A run adds its counts to a tix file it finds.
  rm -f "$dir/unit.tix"
  # shellcheck disable=SC2310 # run_logged returns the suite's status
  HPCTIXFILE=$PWD/$dir/unit.tix run_logged "$binary" "${options[@]}" || status=$?
  hpc_flags "$dir"
  hpc report "$dir/unit.tix" --per-module "${hpc_flags[@]}"
  hpc draft "$dir/unit.tix" --srcdir=. "${hpc_flags[@]}" >"$dir/unrun.txt"
  echo "code no example ran: $PWD/$dir/unrun.txt"
  [ "$status" -eq 0 ] || echo "the suite failed: its log is above the report" >&2
  return "$status"
}

# Fills the caller's hpc_flags with the mix dirs in the build dir $1 and the
# modules of its libraries, no test's: `hpc draft` fails on a module
# hspec-discover generates.
hpc_flags() {
  local mix module
  local -a dirs mixes
  shopt -s globstar nullglob
  dirs=("$1"/build/**/vanilla/mix)
  mixes=("$1"/build/**/vanilla/mix/**/*.mix)
  shopt -u globstar nullglob
  hpc_flags=("${dirs[@]/#/--hpcdir=}")
  for mix in "${mixes[@]}"; do
    case "$mix" in
      */t/* | *testlib/* | *-tests/*) ;;
      *)
        module=${mix##*/}
        hpc_flags+=("--include=${module%.mix}")
        ;;
    esac
  done
}

# The test suite $1 with the hspec options after it.
test_suite() {
  local suite=$1
  shift
  cabal test -v1 "$suite" --test-show-details=direct "${@/#/--test-option=}"
}

# test_suite after building every component, in the same log, and exporting
# bins. Chained, since run_logged's `||` turns off `set -e` in here.
test_with_bins() {
  # shellcheck disable=SC2310 # each returns its own failure
  build_all && export_bins && test_suite "$@"
}

# Runs a command with all its output in a log under $TMPDIR, never the cwd:
# the lint check's is the read-only store. Prints the log's path first, so a
# killed run still names it. Then on failure the log without_noise, capped; on
# success its last lines, hspec's summary among them. A build's may all be noise.
# Keeps the command's status. Never a variable named `log`: bats exports one.
run_logged() {
  local logfile status=0
  # No suffix: BSD mktemp replaces only trailing Xs.
  logfile=$(mktemp "${TMPDIR:-/tmp}/${0##*/}.XXXXXX")
  echo "log: $logfile"
  "$@" >"$logfile" 2>&1 || status=$?
  # shellcheck disable=SC2312 # pipefail fails on a grep failure too
  if [ "$status" -eq 0 ]; then
    without_noise "$logfile" | tail -n 10
  else
    without_noise "$logfile" | print_capped "$logfile"
  fi
  return "$status"
}

# The log $1 without the lines that fill the cap and name no failure: GHC's
# padded `[ 78 of 125] Compiling ...` and cabal's plan and configure lines.
without_noise() {
  grep -Ev \
    -e '^\[ *[0-9]+ of [0-9]+\]' \
    -e '^(Configuring|Preprocessing|Building) .*-[0-9.]+\.\.\.$' \
    -e '^ - [A-Za-z0-9-]+-[0-9.]+ \(' \
    -e '^In order, the following will be built' \
    -e '^Build profile: ' \
    -e '^Resolving dependencies\.\.\.$' \
    "$1" || [ "$?" -eq 1 ]
}

# Every linter, each reporting, so one run shows every miss. A linter with no
# file to check is skipped: fourmolu fails on none, typos reads the whole tree.
run_lint() {
  local -a hs=() cabal=()
  # shellcheck disable=SC2310 # lint_targets returns each failure itself
  lint_targets "$@" || return
  local status=0
  if [ "${#hs[@]}" -gt 0 ]; then
    hlint -j "${hlint_flags[@]}" "${hs[@]}" || status=1
    fourmolu -q --mode check -- "${hs[@]}" || status=1
  fi
  if [ "${#cabal[@]}" -gt 0 ]; then
    cabal-fmt --check "${cabal[@]}" || status=1
  fi
  if [ "$((${#hs[@]} + ${#cabal[@]}))" -gt 0 ]; then
    typos --config "$typos_config" "${hs[@]}" "${cabal[@]}" || status=1
  fi
  return "$status"
}

# Fills the caller's hs and cabal with the files to lint. With `--full`, every .hs
# under the source dirs and the cabal file. Else the source and cabal files changed since
# the merge-base with origin/main, untracked ones too; with no merge-base,
# every file. CI lints every file that way: its sandbox has no git. A base $1,
# such as the epic branch a task was cut from, stands in for origin/main and has
# no such fallback: linting other files would hide a mistyped one.
lint_targets() {
  local base status=0
  case "$#:${1-}" in
    0:)
      if ! base=$(git merge-base origin/main HEAD 2>/dev/null); then
        full_targets
        return
      fi
      ;;
    1:--full)
      full_targets
      return
      ;;
    1:[!-]*)
      base=$(git merge-base "$1" HEAD) || {
        status=$?
        echo "lint: no merge-base with $1, so nothing was linted" >&2
        return "$status"
      }
      ;;
    *)
      echo "usage: lint [--full | <base>]" >&2
      return 2
      ;;
  esac
  local -a specs=() files=()
  local dir file list
  # `glob` magic, so `**` reads the same under GIT_GLOB_PATHSPECS or not.
  for dir in "${source_dirs[@]}"; do
    specs+=(":(glob)$dir/**/*.hs")
  done
  specs+=("$cabal_file")
  # A file, not a process substitution, so a git failure fails the lint.
  list=$(mktemp)
  {
    git diff --relative --name-only --diff-filter=d -z "$base" -- "${specs[@]}" &&
      git ls-files -z --others --exclude-standard -- "${specs[@]}"
  } >"$list" || status=$?
  mapfile -d '' files <"$list"
  rm -f "$list"
  [ "$status" -eq 0 ] || return "$status"
  for file in "${files[@]}"; do
    case "$file" in
      *.hs) hs+=("$file") ;;
      *) cabal+=("$file") ;;
    esac
  done
  if [ "$#" -eq 1 ] && [ "${#files[@]}" -eq 0 ]; then
    echo "lint: no file to lint since $1"
  fi
}

full_targets() {
  hs_files hs
  cabal=("$cabal_file")
}

# Accepts the outputs a test run wrote: hspec-golden writes each beside its
# golden as `<golden>.actual`, on every run. One newer than its golden, or
# with none, replaces it. An older one is stale, from a run before the golden
# last changed, so it is deleted: a partial run never reverts a golden.
# hspec-golden writes a missing golden just after its actual, so a first
# run's actual is deleted too, by design. Runs no git: `git diff` shows what
# changed.
run_accept() {
  local actual golden
  local -a actuals revived=()
  shopt -s globstar nullglob
  # A package keeps its goldens in test/ or golden/, a feature its own below it.
  actuals=({test,golden,features}/**/*.actual)
  shopt -u globstar nullglob
  for actual in "${actuals[@]}"; do
    golden=${actual%.actual}
    # True too when the golden is missing.
    if [ "$actual" -nt "$golden" ]; then
      [ -e "$golden" ] || revived+=("$golden")
      mv "$actual" "$golden"
    else
      rm "$actual"
    fi
  done
  for golden in "${revived[@]}"; do
    echo "check this golden should exist, then git add it: $golden"
  done
}

# Each formatter, each running, so a fourmolu failure still formats the cabal
# file.
run_format() {
  local status=0
  local -a files
  hs_files files
  fourmolu-fixpoint "${files[@]}" || status=1
  cabal-fmt --inplace "$cabal_file" || status=1
  return "$status"
}

# The quick runners' GHCi session, every component in one multi-unit repl.
# $1 is touched first, before cabal reads the cabal files: ghcid.sh's stamp.
# GHC runs through ghc-capped (ghc-capped.sh), its heap capped.
run_repl() {
  seed_dist
  prune_stale_units
  touch "$1"
  export_bins
  exec cabal repl -v1 --enable-multi-repl --with-repl=ghc-capped "${components[@]}"
}

# Removes the units of libraries the package no longer lists from cabal's
# package database: a renamed library's, or a seed's from another branch. cabal
# leaves them there, and GHCi loads nothing ("Home units are not closed") when
# the old entry of a listed library still leads through one back to a listed
# library. No other runner needs this. A build running in this worktree could
# still read a unit removed here: rare, and a rerun passes. A failed removal
# only warns, as GHCi's own error then says the rest.
prune_stale_units() {
  local db conf unit lib
  local -a stale=()
  db=dist-newstyle/packagedb/ghc-$(ghc --numeric-version)
  for conf in "$db"/*-inplace*.conf; do
    [ -e "$conf" ] || continue # no match: the glob itself
    unit=${conf##*/}
    unit=${unit%.conf}
    lib=${unit##*-inplace}
    lib=${lib#-}
    # The main library's unit has no name: its target is the package's.
    case " ${components[*]} " in
      *":lib:${lib:-${components[0]%%:*}} "*) ;;
      *) stale+=("$unit") ;;
    esac
  done
  [ "${#stale[@]}" -gt 0 ] || return 0
  # --force: a listed library's old entry may depend on them.
  ghc-pkg --package-db="$db" unregister --force --unit-id "${stale[@]}" ||
    echo "dist-newstyle: could not remove the stale units: ${stale[*]}" >&2
}

# Paths only: a session's executables are the last build's. Returns a failure
# itself: test_with_bins calls it where `set -e` is off.
export_bins() {
  local var path
  for var in "${!bins[@]}"; do
    path=$(cabal list-bin -v0 "exe:${bins[$var]}") || return
    export "$var=$path"
  done
}

# A missing dist-newstyle is copied from the newest sibling worktree's warm
# one, so a fresh worktree's first build is not cold. The reproducibility
# rule does not reach it: dist-newstyle is cabal's cache, not Nix's, and GHC
# recompiles by source hash, so a seeded build's outputs match a cold one's.
# One trap: until the next build, export_bins names the sibling's executables
# (.claude/rules/haskell.md). A failed copy builds cold: a seed is only a cache.
seed_dist() {
  [ ! -e dist-newstyle ] || return 0
  local prefix sibling
  # Outside a checkout there is no sibling.
  prefix=$(git rev-parse --show-prefix 2>/dev/null) || return 0
  sibling=$(warm_sibling "$prefix")
  [ -n "$sibling" ] || return 0
  copy_dist "$sibling"
}

# The newest `<worktree>/$1dist-newstyle` holding an object file: a repl's
# holds none. This worktree's own is missing, so it never qualifies.
warm_sibling() {
  local list line dir objects newest=""
  # A variable, not a process substitution, so a git failure fails the run.
  list=$(git worktree list --porcelain)
  while IFS= read -r line; do
    case "$line" in
      "worktree "*)
        dir="${line#worktree }/$1dist-newstyle"
        if [ -d "$dir" ] && objects=$(find "$dir" -name '*.o' -print -quit) &&
          [ -n "$objects" ] && { [ -z "$newest" ] || [ "$dir" -nt "$newest" ]; }; then
          newest=$dir
        fi
        ;;
      *) ;;
    esac
  done <<<"$list"
  printf '%s' "$newest"
}

# Copies $1 beside the target, then renames it into place: the rename fails
# on a racer's dist-newstyle, so a crash or a lost race leaves no torn one.
# The sibling's hspec failure report stays behind: quick-test's `--rerun`
# would rerun its failures.
copy_dist() {
  local tmp err
  tmp=$(mktemp -d .dist-seed.XXXXXX)
  if err=$(cp -a "$1" "$tmp/dist-newstyle" 2>&1 && rm -f "$tmp/$failure_report" &&
    mv "$tmp/dist-newstyle" . 2>&1); then
    rmdir "$tmp"
    printf 'dist-newstyle: seeded from %s; rm -rf dist-newstyle to build cold\n' "$1" >&2
  else
    rm -rf "$tmp"
    printf 'dist-newstyle: no seed from %s, building cold: %s\n' "$1" "${err%%$'\n'*}" >&2
  fi
}
