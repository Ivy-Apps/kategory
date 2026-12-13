# shellcheck shell=bash disable=SC2154 # Nix sets the package values first
# The cabal runners of a Haskell package (programs/haskell), run in its
# directory with its toolchain on PATH. Nix sets before it: cabal_file,
# source_dirs, components, test_flags and bins, the suite's variables naming a
# built executable.

# Every component, the test suite too: cabal.project enables tests.
run_build() {
  cabal build -v1 all
}

# Every suite, or with arguments the examples `--match` selects, which must be
# at least one across the suites. Builds first: a spec may run an executable.
run_test() {
  local -a options=(--no-color --format=failed-examples "${test_flags[@]}")
  run_build
  export_bins
  if [ "$#" -eq 0 ]; then
    cabal test -v1 --test-show-details=direct "${options[@]/#/--test-option=}"
    return
  fi
  # Not hspec's --fail-on=empty: a suite the pattern misses would fail. Each
  # suite's footer, `<n> examples, <m> failures`, says how many ran.
  local output
  output=$(mktemp)
  trap 'rm -f "$output"' RETURN
  options+=(--match "$*")
  # No pipe into tee: a pipe would mask cabal's status without pipefail.
  local status=0
  cabal test -v1 --test-show-details=direct "${options[@]/#/--test-option=}" >"$output" || status=$?
  cat "$output"
  if [ "$status" -ne 0 ]; then
    return "$status"
  fi
  if ! grep -Eq '^[1-9][0-9]* examples?, ' "$output"; then
    echo "no example matches: $*" >&2
    return 1
  fi
}

# Every linter, each reporting, so one run shows every miss.
run_lint() {
  local status=0
  hlint "${source_dirs[@]}" || status=1
  fourmolu -q --mode check "${source_dirs[@]}" || status=1
  cabal-fmt --check "$cabal_file" || status=1
  return "$status"
}

run_format() {
  fourmolu -q --mode inplace "${source_dirs[@]}"
  cabal-fmt --inplace "$cabal_file"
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
