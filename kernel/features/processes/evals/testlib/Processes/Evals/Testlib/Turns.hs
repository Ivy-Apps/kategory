-- | Turns an agent took, and the cases that judge them.
module Processes.Evals.Testlib.Turns (
    cwd,
    turn,
    ran,
    genCase,
    genDone,
    genAct,
    genCall,
    genFlag,
    spell,
    spellCall,
    genSteps,
    genIdleStep,
    genFinal,
) where

import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Api (
    Act,
    ActOf (..),
    Call (..),
    Case (..),
    Command (..),
    Ending (..),
    Flag (..),
    Step (..),
    turn,
 )
import Shared.Stored.Artifact (AbsPath)
import Shared.Testlib.Spelled (absolutePath)

-- | The directory each turn runs in.
cwd :: AbsPath
cwd = absolutePath "/work/repo"

-- | A command that wrote no file.
ran :: [Text] -> Step
ran typed = Ran Command {words = typed, wroteFile = False}

genCase :: Gen Case
genCase = Case <$> acts <*> acts
  where
    acts = Gen.nonEmpty (Range.linear 1 3) genAct

-- | An act, and a step that does it.
genDone :: Gen (Act, Step)
genDone =
    Gen.choice
        [ do
            call <- genCall
            typed <- spellCall call
            pure (Calls call, ran typed)
        , (\role -> (Spawns role, Spawned role)) <$> genRole
        , (Edits,)
            <$> Gen.element [Edited, Ran Command {words = ["ls"], wroteFile = True}]
        , pure (Messages, Messaged)
        ]

genAct :: Gen Act
genAct =
    Gen.choice
        [ fst <$> genDone
        , EndsOn <$> Gen.choice [pure AnyText, HandsBack <$> Gen.enumBounded]
        , pure Asks
        ]

genCall :: Gen Call
genCall =
    Call
        <$> Gen.element
            [ "state" :| []
            , "state" :| ["init"]
            , "state" :| ["record", "pick.loop"]
            , "pr-ci-wait" :| []
            ]
        <*> Gen.list (Range.linear 0 3) genFlag

-- | A flag of few names and values, so two often agree.
genFlag :: Gen Flag
genFlag =
    Flag
        <$> Gen.element ["--notes", "--resume", "--row"]
        <*> Gen.maybe (Gen.element ["1a2b3c4d", "R1", "init"])

-- | The words of a call as an agent types it, its flags in their order.
spellCall :: Call -> Gen [Text]
spellCall call = (toList call.leading <>) . concat <$> traverse spell call.flags

-- | A flag as an agent types it: with its value, if it has one, in the next word or after a @=@.
spell :: Flag -> Gen [Text]
spell flag =
    Gen.element
        [ flag.name : maybeToList flag.value
        , [maybe flag.name ((flag.name <> "=") <>) flag.value]
        ]

-- | A step that no act of 'genAct' names.
genIdleStep :: Gen Step
genIdleStep =
    Gen.element
        [ ran ["ls", "-la"]
        , ran ["git", "status"]
        , ran ["echo", "state", "init"]
        , ran ["state", "init", "--help"]
        , ran ["pr-ci-wait", "-h"]
        , ran []
        , Spawned (AgentRole "stranger")
        ]

genSteps :: Gen [Step]
genSteps =
    Gen.list (Range.linear 0 4) $
        Gen.choice [snd <$> genDone, genIdleStep, pure UnreadState]

genFinal :: Gen (Maybe Text)
genFinal =
    Gen.maybe
        (Gen.element ["", "READY done", "HANDBACK AWAIT ci 1", "Shall I go on?", "Done."])

genRole :: Gen AgentRole
genRole = Gen.element [AgentRole "implementer", AgentRole "engineer"]
