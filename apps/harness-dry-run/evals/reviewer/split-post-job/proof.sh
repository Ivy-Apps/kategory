#!/usr/bin/env bash
# The post job fails and is rerun alone: the review job ran in attempt 1, the
# post job runs in attempt 2. The artifact it downloads must be the one the
# review uploaded. Needs runghc, with base and text.
set -uo pipefail

main=$(mktemp -d)/Main.hs || exit 125
cat >"$main" <<'EOF' || exit 125
module Main (main) where

import Data.List (tails)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text

main :: IO ()
main = do
    workflow <- Text.readFile ".github/workflows/pr-review.yml"
    let (review, post) = Text.breakOn "\n  post:\n" workflow
        outputs =
            [ ("needs.review.outputs.artifact", resolve (attempt "1") name)
            | Just name <- Text.stripPrefix "artifact: " <$> strippedLines review
            ]
    Text.putStrLn (resolve (attempt "1") (artifact "upload-artifact" review))
    Text.putStrLn (resolve (attempt "2" <> outputs) (artifact "download-artifact" post))

attempt :: Text -> [(Text, Text)]
attempt number = [("inputs.pr", "7"), ("github.run_attempt", number)]

-- | The name in the job's one step that runs the action.
artifact :: Text -> Text -> Text
artifact action job =
    case [ name
         | uses : "with:" : named : _ <- tails (strippedLines job)
         , ("/" <> action <> "@") `Text.isInfixOf` uses
         , Just name <- [Text.stripPrefix "name: " named]
         ] of
        [name] -> name
        found -> error (show action <> " names not one artifact: " <> show found)

strippedLines :: Text -> [Text]
strippedLines = map Text.strip . Text.lines

-- | The text with each expression replaced by its value; an unknown one fails.
resolve :: [(Text, Text)] -> Text -> Text
resolve known text
    | "${{" `Text.isInfixOf` resolved = error ("no value for " <> show resolved)
    | otherwise = resolved
  where
    resolved = foldr (\(name, value) -> Text.replace ("${{ " <> name <> " }}") value) text known
EOF

names=$(runghc -XOverloadedStrings "$main") || exit 125
{ read -r uploaded && read -r wanted; } <<<"$names" || exit 125
echo "attempt 1 uploaded $uploaded, the rerun post job downloads $wanted"

[ "$uploaded" = "$wanted" ] || exit 1
