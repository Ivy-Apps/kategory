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

# Every linter, each reporting, so one run shows every miss.
run_lint() {
  local status=0
  local -a files
  hs_files files
  hlint "${source_dirs[@]}" || status=1
  fourmolu -q --mode check -- "${files[@]}" || status=1
  cabal-fmt --check "$cabal_file" || status=1
  return "$status"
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
