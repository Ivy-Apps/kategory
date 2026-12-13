# shellcheck shell=bash
# The GHC the quick runners' repl runs, through `cabal repl --with-repl`: its
# heap capped at 12 GiB, so a runaway GHCi dies with "heap overflow" before it
# drains the machine's memory. Not `--repl-options`: under --enable-multi-repl
# cabal passes those to no GHC. -j and a 64 MiB allocation area: GHCi's
# loads compile modules in parallel. The last of -j/-jsem wins; this wrapper
# runs only the repl.
exec ghc +RTS -M12g -A64m -RTS -j "$@"
