-- | Generators of a breakdown's tasks and of where each is built.
module Shared.Testlib.TaskGen (
    genTasks,
    genTaskNumber,
    genTaskAt,
    genBaseAt,
    genRepo,
    genWorktree,
    genShape,
    genRunFlow,
) where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Text qualified as Text
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.StepArtifact (
    Base (..),
    Branch (..),
    Repo (..),
    ReviewTarget (..),
    RunFlow (..),
    Shape (..),
    ShellPath,
    Task (..),
    TaskId (..),
    Tasks (..),
    Url (..),
    shellPath,
 )
import Shared.Testlib.ArtifactGen (genEpicName)
import Shared.Testlib.Spelled (tasksOf)
import Shared.Testlib.TextGen (genNonBlank, genSet, genText)

-- | A base for the task @ti@: the default, an epic, or one of @t1@ to the one before it.
genBaseAt :: Int -> Gen Base
genBaseAt i =
    Gen.choice
        ( [pure OnDefault, OnEpic <$> genEpicName]
            <> [ OnTask . TaskId . ("t" <>) . Text.pack . show
                    <$> Gen.int (Range.linear 1 (i - 1))
               | i > 1
               ]
        )

{- | A breakdown of up to five tasks, @t1@ to @tn@, each depending on some
earlier ones.
-}
genTasks :: Gen Tasks
genTasks = do
    n <- Gen.int (Range.linear 1 5)
    tasks <- traverse genTaskAt [1 .. n]
    pure (tasksOf (NonEmpty.fromList tasks))

-- | The number a task is named by: @t1@ to @t6@.
genTaskNumber :: Gen Int
genTaskNumber = Gen.int (Range.linear 1 6)

-- | The task @ti@, depending on some of @t1@ to the one before it.
genTaskAt :: Int -> Gen Task
genTaskAt i =
    Task (taskNamed i)
        <$> genNonBlank
        <*> Gen.subsequence (map taskNamed [1 .. i - 1])
        <*> genBaseAt i
        <*> (Branch <$> genText)
        <*> Gen.enumBounded
        <*> Gen.bool
        <*> Gen.bool
        <*> genSet Gen.enumBounded
        <*> genShape
        <*> Gen.enumBounded
        <*> Gen.maybe genRepo
        <*> Gen.maybe genWorktree
        <*> Gen.enumBounded
  where
    taskNamed n = TaskId ("t" <> Text.pack (show n))

-- | An @OWNER/REPO@, each side a word.
genRepo :: Gen Repo
genRepo = Repo <$> part <*> part
  where
    part = Gen.text (Range.linear 1 10) (Gen.element ['a', 'Z', '0', '-', '.', '_'])

-- | An absolute path of the characters a shell reads as none of its syntax.
genWorktree :: Gen ShellPath
genWorktree =
    Gen.mapMaybe
        (shellPath . ('/' :))
        (Gen.string (Range.linear 0 20) (Gen.element ("aZ09._/@+-" :: String)))

genShape :: Gen Shape
genShape = Gen.choice [pure OwnPr, RoundOn . Url <$> genText]

genRunFlow :: Gen RunFlow
genRunFlow =
    Gen.choice
        [ Leads <$> Gen.enumBounded
        , Reviews
            <$> Gen.enumBounded
            <*> Gen.choice [ReviewsPr . Url <$> genText, ReviewsFrom . Branch <$> genText]
        ]
