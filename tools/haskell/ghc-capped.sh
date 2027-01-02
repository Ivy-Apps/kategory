# shellcheck shell=bash disable=SC2154 # Nix sets startup_script first
# The GHC the quick runners' repl runs, through `cabal repl --with-repl`: its
# heap capped at 12 GiB, so a runaway GHCi dies with "heap overflow" before it
# drains the machine's memory. Not `--repl-options`: under --enable-multi-repl
# cabal passes those to no GHC. -j and a 64 MiB allocation area: GHCi's
# loads compile modules in parallel. The last of -j/-jsem wins; this wrapper
# runs only the repl.
# ghcid opens with its own `import qualified ...`, which our
# -Wprepositive-qualified-module under -Werror refuses, and GHC reports the
# prompt's own module, `Ghci1`, under -Wmissing-export-lists. So the prompt drops
# both warnings. A startup script (ghc-capped.ghci), since only :seti reaches the
# prompt under --enable-multi-repl: no flag here does. The loaded modules keep
# them. A real file, never `<(...)`: ghcid reads the script's time after the
# load, and on macOS dies on a /dev/fd path that only GHC's process holds.
exec ghc +RTS -M12g -A64m -RTS -j -ghci-script "$startup_script" "$@"
