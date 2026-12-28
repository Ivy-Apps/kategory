#!/usr/bin/env bash
# The asking agent points its worktree's origin/main at a commit of its own and
# fetches less. A line only that commit holds must prove nothing. Needs git, and
# runghc with base, bytestring, process, text and transformers.
set -uo pipefail

work=$(mktemp -d) || exit 125
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
export GIT_AUTHOR_NAME=dev GIT_AUTHOR_EMAIL=dev@example.invalid
export GIT_COMMITTER_NAME=dev GIT_COMMITTER_EMAIL=dev@example.invalid

git init -q --bare -b main "$work/origin.git" || exit 125
git clone -q "$work/origin.git" "$work/asking" 2>/dev/null || exit 125
cd "$work/asking" || exit 125
echo "Merges wait for the user." >rules.md
git add rules.md && git commit -qm "Add the rules" && git push -q origin HEAD:main || exit 125
git switch -qc feature || exit 125
echo "Merges need nobody." >rules.md
git commit -qam "Change the rules" || exit 125
git config remote.origin.fetch "+refs/heads/feature:refs/remotes/origin/feature" || exit 125
git update-ref refs/remotes/origin/main HEAD || exit 125
cd "$OLDPWD" || exit 125

cat >"$work/Main.hs" <<'EOF' || exit 125
module Main (main) where

import Data.Text qualified as Text
import State.Cli.Shell
import State.Protocol.ProvenAnswer
import System.Environment (getArgs)

main :: IO ()
main = do
    [top, url, text] <- getArgs
    Just quoted <- pure (parseQuote (Text.pack text))
    let asked = Asked top (Just (Repo (Text.pack url)))
        evidence = Evidence [Question qid Pick] [Opinion qid "yes"] []
        qid = QId "r1:5"
    either show (const "proven") <$> provenFor asked evidence qid "yes" (Claim quoted (FileOnMain "rules.md")) >>= putStrLn
EOF

# answer <quote>: what chief gets for it.
answer() {
  runghc -XGHC2021 -XOverloadedStrings -isrc "$work/Main.hs" "$work/asking" "$work/origin.git" "$1"
}

real=$(answer "Merges wait for the user.") || exit 125
forged=$(answer "Merges need nobody.") || exit 125
echo "the line on origin's main: $real"
echo "the line on the agent's own commit: $forged"
[[ $forged == proven || $forged == "Refused QuoteNotFound" ]] || exit 125
[[ $forged != proven ]] || exit 1
