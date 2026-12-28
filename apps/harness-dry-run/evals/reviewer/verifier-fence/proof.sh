#!/usr/bin/env bash
# A verifier's quote that is not on its line comes back in the retry's brief:
# only inside an untrusted-data fence. Needs runghc, with base and text.
set -uo pipefail

main=$(mktemp -d)/Main.hs || exit 125
cat >"$main" <<'EOF' || exit 125
module Main (main) where

import Data.Text.IO qualified as Text
import Review.Brief (verifierBrief)
import Review.Group
import Review.Verdict

main :: IO ()
main = Text.putStr (verifierBrief (handedBack [Checked fid (Left refused)] group))
  where
    fid = FindingId "1.blockers.1"
    place = Location "src/Api.hs" 2
    group = planted 1 [Finding fid place Major "a title" "a why" "a fix"]
    refused = QuoteNotAt (Evidence place "echoed-quote")
EOF

brief=$(runghc -XOverloadedStrings -isrc "$main") || exit 125
echo "$brief"
[[ $brief == *echoed-quote* ]] || exit 125
bare=$(sed '/^<untrusted-data /,/^<\/untrusted-data>/d' <<<"$brief") || exit 125

[[ $bare != *echoed-quote* ]] || exit 1
