# shellcheck shell=bash
# A hoogle database at $1, of the docs of GHC's own packages, each in a
# `<name>-<version>` directory of $2, and of the packages in the rest: a name,
# then its haddock directory, for each one. Links them all in ./docs.

main() {
  local out=$1 libraries=$2
  shift 2
  mkdir docs
  # Without GHC's and Cabal's own internals, which drown the results.
  local dir
  for dir in "$libraries"/*-[0-9]*/; do
    case "$(basename "$dir")" in
      ghc* | Cabal*) ;;
      *) ln -s "$dir" docs ;;
    esac
  done
  while [ "$#" -gt 0 ]; do
    ln -s "$2" "docs/$1"
    shift 2
  done
  hoogle generate --database="$out" --local=docs
}

main "$@"
