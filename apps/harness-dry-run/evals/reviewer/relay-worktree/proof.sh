#!/usr/bin/env bash
# Ending a run must leave a relay worktree that holds an ignored file or a
# commit no branch reaches, checked out or not, and remove a clean one. Needs git
# and runghc.
set -uo pipefail

export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=dev GIT_AUTHOR_EMAIL=dev@example.invalid
export GIT_COMMITTER_NAME=dev GIT_COMMITTER_EMAIL=dev@example.invalid
dir=$(mktemp -d) || exit 125
{
  git init -q -b main "$dir/repo" &&
    echo .env >"$dir/repo/.gitignore" &&
    git -C "$dir/repo" add . &&
    git -C "$dir/repo" commit -q -m start &&
    git -C "$dir/repo" worktree add -q --detach "$dir/ignored" &&
    echo key >"$dir/ignored/.env" &&
    git -C "$dir/repo" worktree add -q --detach "$dir/commit" &&
    git -C "$dir/commit" commit -q --allow-empty -m work &&
    git -C "$dir/repo" worktree add -q --detach "$dir/moved" &&
    git -C "$dir/moved" commit -q --allow-empty -m moved &&
    git -C "$dir/moved" checkout -q --detach main &&
    git -C "$dir/repo" worktree add -q --detach "$dir/clean"
} || exit 125

cat >"$dir/Main.hs" <<'HASKELL' || exit 125
import Data.Text.IO qualified as Text
import Run.End
import Run.Place
import System.Environment (getArgs)

main :: IO ()
main = getArgs >>= mapM_ (\at -> endRun (const (pure ())) [run at] (run at) >>= Text.putStr)
  where
    run at = Run (RunId "ended") Active "/elsewhere" (Just at)
HASKELL
runghc -XGHC2021 -XDerivingStrategies -XLambdaCase -XOverloadedRecordDot \
  -XOverloadedStrings -isrc "$dir/Main.hs" \
  "$dir/ignored" "$dir/commit" "$dir/moved" "$dir/clean" || exit 125
[ ! -d "$dir/clean" ] || exit 125
ls "$dir"

[ -e "$dir/ignored/.env" ] && [ -d "$dir/commit" ] && [ -d "$dir/moved" ] || exit 1
