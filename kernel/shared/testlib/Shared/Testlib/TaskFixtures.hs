-- | Tasks a test names, and the breakdown and commits they come with.
module Shared.Testlib.TaskFixtures (
    plainTask,
    roundTask,
    breakdownJson,
    breakdownArgs,
    taskAddArgs,
    taskJson,
    encoded,
    refTo,
    sha,
    mergeSha,
    commit,
    ticketUrl,
) where

import Data.Aeson.Encoding (Encoding, encodingToLazyByteString, list)
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Shared.Stored.Codec (taskEncoding)
import Shared.Stored.FlowName (FlowName (..), flowText)
import Shared.Stored.Fuel (Fuel (..), fuelName)
import Shared.Stored.Id (TaskRef (..))
import Shared.Stored.StepArtifact (
    Base (..),
    Branch (..),
    Commit (..),
    PlanCall (..),
    Sha (..),
    Shape (..),
    Task (..),
    TaskId (..),
    Url (..),
    baseText,
    branchText,
    nonBlankText,
    planName,
    repoText,
    shellPathText,
    taskIdText,
    topicText,
    urlText,
 )
import Shared.Testlib.Spelled (titled)

-- | The ticket an architect run writes its design into.
ticketUrl :: Url
ticketUrl = Url "https://github.com/o/r/issues/1"

-- | A task on its own branch off main, Balanced, light, after these tasks.
plainTask :: Text -> [Text] -> Task
plainTask name deps =
    Task
        { id = TaskId name
        , title = titled ("Task " <> name)
        , deps = map TaskId deps
        , base = OnDefault
        , branch = Branch name
        , fuel = Balanced
        , qa = False
        , heavy = False
        , security = Set.empty
        , shape = OwnPr
        , plan = ChildConfirms
        , repo = Nothing
        , worktree = Nothing
        , flow = EngineerFlow
        }

-- | A round on the existing PR @pr@: a plain task otherwise.
roundTask :: Text -> Text -> Task
roundTask name pr = (plainTask name []) {shape = RoundOn (Url pr)}

-- | The breakdown file the 10x writes for these tasks, in this order.
breakdownJson :: [Task] -> Text
breakdownJson = encoded . list taskEncoding

{- | The calls that record an agreed breakdown of these tasks, in this
order: the override past the plan's agreement, a @state task add@ per task,
then @breakdown.done@.
-}
breakdownArgs :: [Task] -> [[Text]]
breakdownArgs tasks =
    ["override", "breakdown", "the", "plan", "is", "agreed"]
        : map taskAddArgs tasks
            <> [["record", "breakdown.done"]]

{- | @state task add@'s arguments for this task, every option given, so the
task it records is this one whole.
-}
taskAddArgs :: Task -> [Text]
taskAddArgs task =
    ["task", "add", taskIdText task.id, nonBlankText task.title]
        <> ["--base", baseText task.base, "--branch", branchText task.branch]
        <> ["--fuel", fuelName task.fuel]
        <> ["--after", names (map taskIdText task.deps)]
        <> ["--qa", yesNo task.qa, "--heavy", yesNo task.heavy]
        <> ["--security", names (map topicText (Set.toList task.security))]
        <> ["--shape", shapeArg task.shape, "--plan", planName task.plan]
        <> foldMap (\repo -> ["--repo", repoText repo]) task.repo
        <> foldMap (\path -> ["--worktree", Text.pack (shellPathText path)]) task.worktree
        <> ["--flow", flowText task.flow]
  where
    names = \case
        [] -> "none"
        listed -> Text.intercalate "," listed
    yesNo = \case
        True -> "yes"
        False -> "no"
    shapeArg = \case
        OwnPr -> "own_pr"
        RoundOn url -> "round_on:" <> urlText url

-- | A task as the log spells it.
taskJson :: Task -> Text
taskJson = encoded . taskEncoding

encoded :: Encoding -> Text
encoded = decodeUtf8 . LBS.toStrict . encodingToLazyByteString

{- | The task of this id, as an event names it. The fold reads a task event
by its id alone, so a test of the fold names any breakdown: the seq here.
The shell's writers name the right one, which their own tests check.
-}
refTo :: Text -> TaskRef
refTo name = TaskRef (TaskId name) 1

sha :: Sha
sha = Sha "abc123"

-- | A full commit sha, as a slice's merge records it.
mergeSha :: Sha
mergeSha = Sha (Text.replicate 4 "0123456789")

commit :: Commit
commit = Commit sha Set.empty
