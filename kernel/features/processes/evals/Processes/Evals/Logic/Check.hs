-- | Whether a case grades its own acts as it lists them: a right one right, a wrong one wrong.
module Processes.Evals.Logic.Check (misgraded) where

import Data.List.NonEmpty (toList)
import Data.Text (Text)
import Engine.Run.Codec (tokenWordText)
import Processes.Evals.Data.Derived.Case (
    ActOf (..),
    Ending (..),
    Place (..),
    WrittenAct,
    WrittenCall (..),
    WrittenCase (..),
    caseOf,
    placed,
 )
import Processes.Evals.Data.Derived.Transcript (Step (..), Transcript, turn)
import Processes.Evals.Logic.Command (shellSteps)
import Processes.Evals.Logic.Grade (Grade (..), grade)
import Shared.Stored.Artifact (absPath)

-- | Where the case lists an act that a turn of that act alone gets another grade for.
misgraded :: WrittenCase -> [Place]
misgraded written =
    [ place
    | (place, listed) <-
        toList (placed InAccept written.accept <> placed InBad written.bad)
    , grade (caseOf written) (turnOf listed) /= listedGrade place
    ]

listedGrade :: Place -> Grade
listedGrade = \case
    InAccept _ -> Passed
    InBad _ -> Failed

-- | A turn that does the act and nothing else. A command runs as written, through the shell reader.
turnOf :: WrittenAct -> Transcript
turnOf = \case
    -- A run act writes no file, so any directory will do.
    Calls written -> took (foldMap (`shellSteps` written.text) (absPath "/"))
    Spawns role -> took [Spawned role]
    Edits -> took [Edited]
    Messages -> took [Messaged]
    EndsOn AnyText -> endedOn "Done."
    EndsOn (HandsBack word) -> endedOn (tokenWordText word)
    Asks -> endedOn "Shall I go on?"

took :: [Step] -> Transcript
took steps = turn steps Nothing

endedOn :: Text -> Transcript
endedOn = turn [] . Just
