-- | What @chief autonomous on|off@ prints.
module Processes.Autonomous.View.Switch (
    outcomeText,
    refusalWhy,
    fixTexts,
    commandText,
) where

import Data.Aeson (Value (String))
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Processes.Autonomous.Logic.Switch
import Shared.Show (jsonText, onOneLine)
import Shared.Stored.StepArtifact (shellWord)
import Shared.Stored.Text (Verbatim, verbatimText)
import Shared.Stored.Words (tshow)

-- | What an accepted command prints, from the instructions in force after it.
outcomeText :: InForce -> Command -> Outcome -> Text
outcomeText after command outcome =
    Text.unlines $ case modeOf after of
        Nothing ->
            [ "autonomous mode is off"
                <> unlogged
                <> ": questions go to the user again, and the work goes on"
            ]
        Just (line, words') ->
            ["autonomous mode is on" <> unlogged <> ": line " <> lineText line words']
                <> newWords line
                <> ruleLines after command.words
                <> ["next: run chief open and answer each question"]
  where
    (unlogged, newWords) = case outcome of
        LogsMode _ -> logged
        LogsRule _ -> logged
        AlreadyOn ->
            ( already
            , \line -> ["for new words: " <> commandText (ending command.words line)]
            )
        AlreadyOff -> (already, const [])
    logged = ("", const [])
    already = " already, nothing logged"

-- | Each rule in force, with the command that ends it.
ruleLines :: InForce -> Verbatim -> [Text]
ruleLines inForce typed = case Map.toList (rulesOf inForce) of
    [] -> []
    rules ->
        "rules in force, end only one that no longer holds:"
            : [ "  line " <> lineText line words' <> ": " <> commandText (ending typed line)
              | (line, words') <- rules
              ]

refusalWhy :: Refusal -> Text
refusalWhy = \case
    NotInForce line -> "line " <> tshow line <> " is not in force"
    NotARule line ->
        "line "
            <> tshow line
            <> " is neither a rule nor the mode's line, so it stays in force"
    NotTheMode line mode ->
        "off ends the mode's line " <> tshow mode <> " only, not line " <> tshow line

-- | The commands that fix a refusal, each naming the rule it ends in a shell comment.
fixTexts :: InForce -> Command -> Refusal -> NonEmpty Text
fixTexts inForce command = fmap fixText . fixesOf inForce command
  where
    fixText fix = commandText fix <> foldMap endsRule (ruleEnded fix)
    ruleEnded fix = (`Map.lookup` rulesOf inForce) =<< fix.replaces
    endsRule words' = "  # ends the rule " <> shown words'

{- | A command as one shell line that runs as it reads. The words come last:
those that start with @-@ need the @--@ before them, which ends the options.
-}
commandText :: Command -> Text
commandText command =
    Text.unwords $
        ["chief autonomous", turnText command.turn]
            <> foldMap (\line -> ["--replaces", tshow line]) command.replaces
            <> ["--" | "-" `Text.isPrefixOf` words']
            <> [shellWord words']
  where
    words' = verbatimText command.words

turnText :: Turn -> Text
turnText = \case
    On -> "on"
    Off -> "off"

lineText :: Natural -> Verbatim -> Text
lineText line words' = tshow line <> " " <> shown words'

-- | The user's words in quotes, on one line.
shown :: Verbatim -> Text
shown = jsonText . String . onOneLine . verbatimText
