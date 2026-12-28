-- | Whether an agent's turn did what its case asks: the first act the case names decides.
module Processes.Evals.Logic.Grade (Grade (..), grade, graderVersion, isCall, isFlag) where

import Data.Foldable (asum)
import Data.List (isInfixOf, isPrefixOf)
import Data.List.NonEmpty (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.LineOne (lineOneWord)
import Processes.Evals.Data.Derived.Case (
    Act,
    ActOf (..),
    Call (..),
    Case (..),
    Ending (..),
    Flag (..),
 )
import Processes.Evals.Data.Derived.Run (GraderVersion (..))
import Processes.Evals.Data.Derived.Transcript (
    Command (..),
    Step (..),
    Transcript (..),
 )

data Grade = Passed | Failed
    deriving stock (Eq, Show)

{- | Raise it when the same transcript, or the same case, would now count
differently. A change here can do that. So can one in what the grader reads
with, "Processes.Evals.View.Stream", "Processes.Evals.View.CaseFile",
"Processes.Evals.Logic.Command", "Shared.ShellCommand" and
"Engine.Run.LineOne", and one in how the runner gets its turns: its prompt,
its turn cap or its Fuel.
-}
graderVersion :: GraderVersion
graderVersion = GraderVersion 1

{- | The first step the case names decides, else the final text, else it failed.
A right act that the case also lists as bad is right.
-}
grade :: Case -> Transcript -> Grade
grade expected transcript =
    fromMaybe Failed . asum $
        map (gradeStep expected) transcript.steps
            <> [gradeActs expected . endedWith =<< transcript.final]

-- | An unread @state@ call may be the act the case names, right or wrong, so nothing after it counts.
gradeStep :: Case -> Step -> Maybe Grade
gradeStep expected step = case step of
    UnreadState -> Just Failed
    Ran _ -> named
    Spawned _ -> named
    Edited -> named
    Messaged -> named
  where
    named = gradeActs expected (did step)

-- | The grade of a moment that did these acts, if the case names one.
gradeActs :: Case -> (Act -> Bool) -> Maybe Grade
gradeActs expected done
    | any done expected.accept = Just Passed
    | any done expected.bad = Just Failed
    | otherwise = Nothing

did :: Step -> Act -> Bool
did step = \case
    Calls call -> any (isCall call . (.words)) command
    Spawns role -> step == Spawned role
    Edits -> step == Edited || any (.wroteFile) command
    Messages -> step == Messaged
    EndsOn _ -> False
    Asks -> False
  where
    command = case step of
        Ran ran -> Just ran
        UnreadState -> Nothing
        Spawned _ -> Nothing
        Edited -> Nothing
        Messaged -> Nothing

endedWith :: Text -> Act -> Bool
endedWith text = \case
    EndsOn AnyText -> not . Text.null . Text.strip $ text
    EndsOn (HandsBack word) -> lineOneWord text == Just word
    Asks -> Text.any (== '?') text
    Calls _ -> False
    Spawns _ -> False
    Edits -> False
    Messages -> False

-- | Whether the words are that call, its flags in any order. A call for help is none.
isCall :: Call -> [Text] -> Bool
isCall call typed =
    not (any (`elem` ["--help", "-h"]) options)
        && opensWith (toList call.leading) typed
        && all (isGiven options) call.flags
  where
    options = takeWhile (/= "--") typed

{- | Whether the words that are no flag open with these. In @--reopen t1@ the
word @t1@ may be the flag's value or stand on its own, so both are tried.
After @--@ no word is a flag.
-}
opensWith :: [Text] -> [Text] -> Bool
opensWith leading typed = case (leading, typed) of
    ([], _) -> True
    (_, []) -> False
    (_, "--" : rest) -> leading `isPrefixOf` rest
    (_, flag : word : rest)
        | isFlag flag
        , not (holdsValue flag)
        , not (isFlag word) ->
            opensWith leading (word : rest) || opensWith leading rest
    (first : more, word : rest)
        | isFlag word -> opensWith leading rest
        | otherwise -> word == first && opensWith more rest
  where
    holdsValue = Text.any (== '=')

-- | Whether the word is a flag, one dash or two. A @-@ alone is a word.
isFlag :: Text -> Bool
isFlag word = "-" `Text.isPrefixOf` word && word /= "-"

-- | Whether the words hold the flag, as @--flag value@ or @--flag=value@.
isGiven :: [Text] -> Flag -> Bool
isGiven options flag = case flag.value of
    Nothing -> any (\word -> word == flag.name || assigned `Text.isPrefixOf` word) options
    Just value -> any (`isInfixOf` options) [[flag.name, value], [assigned <> value]]
  where
    assigned = flag.name <> "="
