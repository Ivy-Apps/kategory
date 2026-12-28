#!/usr/bin/env bash
# A new module app.cabal does not name is never loaded, so the typecheck must say
# so and exit 2, not call the package good.
set -uo pipefail

XDG_STATE_HOME=$(mktemp -d) || exit 125
export XDG_STATE_HOME
trap 'kill $(cat "$XDG_STATE_HOME"/typecheck/*/pid)' EXIT

bash haskell/typecheck.sh || exit 125
printf 'this is no Haskell at all\n' >src/Discount.hs || exit 125

status=0
bash haskell/typecheck.sh || status=$?
rm src/Discount.hs || exit 125
echo "with src/Discount.hs in no cabal file: exit $status"
[ "$status" -eq 2 ] || exit 1
