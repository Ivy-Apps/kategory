# shellcheck shell=bash disable=SC2154 # Nix sets the package values first
# The cabal runners of a Haskell package (programs/haskell), run in its
# directory with its toolchain on PATH. Nix sets before it: cabal_file,
# source_dirs, components, test_flags and bins, the suite's variables naming a
# built executable.

# Every component, the test suite too: cabal.project enables tests.
run_build() {
  cabal build -v1 all
}

# The suite, or with arguments the examples `--match` selects, which must be
# at least one. Builds first: a spec may run an executable.
run_test() {
  local -a options=(--no-color --format=failed-examples "${test_flags[@]}")
  if [ "$#" -gt 0 ]; then
    options+=(--match "$*" --fail-on=empty)
  fi
  run_build
  export_bins
  cabal test -v1 --test-show-details=direct "${options[@]/#/--test-option=}"
}

# Every linter, each reporting, so one run shows every miss. A linter with no
# file to check is skipped: fourmolu fails on none.
run_lint() {
  local -a hs=() cabal=()
  # shellcheck disable=SC2310 # lint_targets returns each failure itself
  lint_targets "$@" || return
  local status=0
  if [ "${#hs[@]}" -gt 0 ]; then
    hlint -j "${hs[@]}" || status=1
    fourmolu -q --mode check -- "${hs[@]}" || status=1
  fi
  if [ "${#cabal[@]}" -gt 0 ]; then
    cabal-fmt --check "${cabal[@]}" || status=1
  fi
  return "$status"
}

# Fills the caller's hs and cabal with the files to lint. With `--full`, every .hs
# under the source dirs and the cabal file. Else the source and cabal files changed since
# the merge-base with origin/main, untracked ones too; with no merge-base,
# every file. CI lints every file that way: its sandbox has no git.
lint_targets() {
  case "$#:${1-}" in
    0:) ;;
    1:--full)
      full_targets
      return
      ;;
    *)
      echo "usage: lint [--full]" >&2
      return 2
      ;;
  esac
  local base
  if ! base=$(git merge-base origin/main HEAD 2>/dev/null); then
    full_targets
    return
  fi
  local -a specs=() files=()
  local dir file list status=0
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
}

full_targets() {
  hs_files hs
  cabal=("$cabal_file")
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

# Sets the array named $1 to every `.hs` under source_dirs, hidden ones too, as
# fourmolu's own walk of a directory finds them.
hs_files() {
  local -n into=$1
  local dir
  into=()
  shopt -s globstar nullglob dotglob
  for dir in "${source_dirs[@]}"; do
    into+=("$dir"/**/*.hs)
  done
  shopt -u globstar nullglob dotglob
}

# The quick runners' GHCi session, every component in one multi-unit repl.
# $1 is touched first, before cabal reads the cabal files: ghcid.sh's stamp.
# GHC runs through ghc-capped (ghc-capped.sh), its heap capped.
run_repl() {
  touch "$1"
  export_bins
  exec cabal repl -v1 --enable-multi-repl --with-repl=ghc-capped "${components[@]}"
}

# Paths only: a session's executables are the last build's.
export_bins() {
  local var path
  for var in "${!bins[@]}"; do
    path=$(cabal list-bin -v0 "exe:${bins[$var]}")
    export "$var=$path"
  done
}
