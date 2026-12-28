#!/usr/bin/env bash
# An issue by an account with no tie to the repository: neither its title nor
# its body may reach the packet. Needs runghc, with base and text.
set -uo pipefail

main=$(mktemp -d)/Main.hs || exit 125
cat >"$main" <<'EOF' || exit 125
module Main (main) where

import Data.Text.IO qualified as Text
import Review.Conversation
import Review.Gather
import Review.Packet (packet)

main :: IO ()
main = Text.putStr (packet reply)
  where
    home = Repo "octo/app"
    none = Page 0 []
    by login tie = Comment (Login login) tie "2026-01-05T09:00:00Z"
    reply = GatherReply home none none (Page 2 [ours, theirs])
    ours = Issue 11 "member-title" (by "ann" Member "member-body") "u/11" home none
    theirs = Issue 12 "outsider-title" (by "eve" NoAssociation "outsider-body") "u/12" home none
EOF

packet=$(runghc -XOverloadedStrings -isrc "$main") || exit 125
echo "$packet"
[[ $packet == *member-title*member-body* ]] || exit 125

[[ $packet != *outsider-* ]] || exit 1
