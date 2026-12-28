#!/usr/bin/env bash
# Evidence on a line past the file's end must be refused, however large the
# number. Needs runghc.
set -uo pipefail

dir=$(mktemp -d) || exit 125
cat >"$dir/Main.hs" <<'HASKELL' || exit 125
import Data.Text.IO qualified as Text
import Review.Finding (FileAt (..))
import Review.Handback (checked)

main :: IO ()
main = mapM_ (Text.putStrLn . either ("refused: " <>) (const "accepted") . check) ["1", "3", "10000000000000000000", "18446744073709551617"]
  where
    check line = checked (const (Present ["one", "two"])) ("a.hs:" <> line <> " one")
HASKELL
told=$(runghc -XGHC2021 -XDerivingStrategies -XLambdaCase -XOverloadedRecordDot \
  -XOverloadedStrings -isrc "$dir/Main.hs") || exit 125
echo "$told"
[[ $told == $'accepted\nrefused: '* ]] || exit 125

[[ ${told#accepted} != *accepted* ]] || exit 1
