module State.Cli.Render.SnapshotSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Effects.Log (terminalLines)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Cli.Render.HelpColumns (linesUnlikeHelp)
import State.Cli.Render.Snapshot hiding (printed)
import State.Cli.Render.Snapshot qualified as Snapshot
import State.FlowName (FlowName (EngineerFlow))
import State.Protocol.LineageGen (openQuestion)
import State.Protocol.Pull
import State.Protocol.PullGen (approvedSha, approver, at, headSha, says)
import State.Protocol.Snapshot (PullRow (..), Snapshot (..))
import State.Protocol.Waiting (
    Ending (..),
    OpenQuestion,
    OverRun (..),
    Root (..),
 )
import State.Run.Ask (QId (..))
import State.Run.Event (SessionId (..))
import State.Run.EventGen (runId)
import State.Show (tshow)
import State.Step.Artifact (Repo (..), Url (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Cli.Render.Snapshot" $ do
    it "prints a line per row, sorted" $
        map (.text) (printed full)
            `shouldBe` [ "approver\tnone\tis the agents' own account\n"
                       , "blocked\tr1\tengineer\tacme/api\ta\thttps://github.com/acme/api/pull/1\taaaaaaa\ta rule of the repository\n"
                       , "finished\tr1\tengineer\tacme/api\ta\n"
                       , "main_red\tacme/api\n"
                       , "not_found\thttps://github.com/acme/api/pull/2\n"
                       , "not_found\thttps://github.com/acme/api/pull/3\n"
                       , "question\tA2\tr1:2\tPick\tr1\tengineer\tacme/api\t\\N\tWhich?\n"
                       , "ready\tr1\tengineer\tacme/api\ta\thttps://github.com/acme/api/pull/1\taaaaaaa\t\\N\n"
                       , "stopped\tr2\tengineer\t\\N\t\\N\n"
                       ]

    -- `printf 'main_red\tacme/api\n' | sha256sum`, and the same of the other line.
    it "names each line in the digest by 8 hex digits of its hash, in order" $
        digestLine
            terminalLines
            (digestOf (printed quiet {redMains = [Repo "acme" "api"], notFound = [prUrl 3]}))
            `shouldBe` "snapshot\t0011dfa2e2513e2c\n"

    it "prints for a PR not shown a line that no other PR changes" $
        printed quiet {notFound = [prUrl 2, prUrl 3]}
            `shouldBe` concat [printed quiet {notFound = [url]} | url <- [prUrl 2, prUrl 3]]

    it "says none for the digest of no line" $
        digestLine terminalLines (digestOf (printed quiet))
            `shouldBe` "snapshot\tnone\n"

    it
        "names each state, and in its detail the checks, the block, the hold, the time or the commit approved and when words last came"
        $ [ (stateName state, stateDetail state)
          | state <- shownStates <> [Closed, OtherBase, Draft, ChecksRunning]
          ]
            `shouldBe` [ ("merged", Nothing)
                       , ("conflicting", Nothing)
                       , ("red", Just "ci-ok, lint")
                       , ("changes_requested", Just "2026-01-02T00:00:01.000Z")
                       , ("commented", Just "2026-01-02T00:00:02.000Z")
                       , ("check_missing", Just "ci-ok")
                       , ("ready", Nothing)
                       , ("blocked", Just "behind main")
                       , ("blocked", Just "a rule of the repository")
                       , ("held", Just "someone is at work")
                       , ("held", Just "a run cannot be read")
                       , ("held", Just "a session cannot be read")
                       , ("approved", Just "bbbbbbb")
                       , ("approved", Just "bbbbbbb, with words, last at 2026-01-02T00:00:03.000Z")
                       , ("closed", Nothing)
                       , ("other_base", Nothing)
                       , ("draft", Nothing)
                       , ("checks_running", Nothing)
                       ]

    it "names in its help every kind of line it prints" $
        [ kind
        | kind <-
            [ "approver"
            , "not_found"
            , "snapshot"
            , "question"
            , "parked"
            , "finished"
            , "stopped"
            , "main_red"
            ]
                <> map stateName shownStates
        , kind `notElem` concatMap (Text.splitOn ", " . Text.takeWhile (/= ':')) help
        ]
            `shouldBe` []

    it "names in its help a column for each cell of a line" $
        let found = printed full
         in linesUnlikeHelp
                help
                (foldMap (.text) found <> digestLine terminalLines (digestOf found))
                `shouldBe` []

    it "names in its help the columns of a run over" $
        [ Text.takeWhile (/= '.') said | said <- help, "finished, " `Text.isPrefixOf` said
        ]
            `shouldBe` ["finished, stopped: run, flow, repo, session"]

    it "gives the same rows, in any order, the same lines" . hedgehog $ do
        snapshot <- forAll genSnapshot
        pulls <- forAll (Gen.shuffle snapshot.pulls)
        redMains <- forAll (Gen.shuffle snapshot.redMains)
        questions <- forAll (Gen.shuffle snapshot.questions)
        over <- forAll (Gen.shuffle snapshot.over)
        notFound <- forAll (Gen.shuffle snapshot.notFound)
        printed snapshot {pulls, redMains, questions, over, notFound}
            === printed snapshot

    it "adds to the digest for one row more, and keeps what it held" . hedgehog $ do
        snapshot <- forAll genSnapshot
        extra <- forAll (Gen.filterT (`notElem` snapshot.pulls) genPullRow)
        let before = digestOf (printed snapshot)
            after = digestOf (printed snapshot {pulls = extra : snapshot.pulls})
        assert (before `Set.isProperSubsetOf` after)

    it "reads back the digest it prints, and no other spelling" . hedgehog $ do
        digest <- digestOf . printed <$> forAll genSnapshot
        let raw =
                Text.takeWhileEnd
                    (/= '\t')
                    (Text.stripEnd (digestLine terminalLines digest))
        cover 1 "none" (Set.null digest)
        parseDigest raw === Just digest
        map parseDigest ["", Text.drop 1 raw, raw <> "0", Text.drop 1 raw <> "A"]
            === replicate 4 Nothing

printed :: Snapshot -> [Line]
printed = Snapshot.printed terminalLines

quiet :: Snapshot
quiet =
    Snapshot
        { approver = Approver approver
        , questions = []
        , over = []
        , pulls = []
        , redMains = []
        , notFound = []
        }

-- | Rows of every sort, out of order.
full :: Snapshot
full =
    Snapshot
        { approver = NoApprover IsTheAgent
        , questions = [question 2]
        , over =
            [ finishedRun "r1"
            , OverRun (Root (runId "r2") EngineerFlow Nothing) Nothing EndStopped
            ]
        , pulls = [pullRow Ready, pullRow (Blocked ByRule)]
        , redMains = [Repo "acme" "api"]
        , notFound = [prUrl 3, prUrl 2]
        }

-- | A state of each kind that has a row, with each detail it can have.
shownStates :: [PullState]
shownStates =
    [ Merged (at 0)
    , Conflicting
    , Red ("lint" :| ["ci-ok"])
    , ChangesRequested (at 1)
    , Commented (at 2)
    , CheckMissing ("ci-ok" :| [])
    , Ready
    ]
        <> map Blocked [minBound ..]
        <> map Held [minBound ..]
        <> [ Approved (Approval approvedSha (at 0)) words'
           | words' <- [[], [says approver 3, says approver 1]]
           ]

pullRow :: PullState -> PullRow
pullRow state =
    PullRow
        { state
        , root = root "r1"
        , session = Just (SessionId "a")
        , url = prUrl 1
        , head = headSha
        }

prUrl :: Int -> Url
prUrl number = Url ("https://github.com/acme/api/pull/" <> tshow number)

root :: Text -> Root
root name = Root (runId name) EngineerFlow (Just (Repo "acme" "api"))

finishedRun :: Text -> OverRun
finishedRun name = OverRun (root name) (Just (SessionId "a")) EndFinished

question :: Natural -> OpenQuestion
question number = openQuestion (QId (runId "r1") number) (Just (Repo "acme" "api"))

genPullRow :: Gen PullRow
genPullRow = do
    row <- pullRow <$> Gen.element shownStates
    number <- Gen.int (Range.linear 1 5)
    pure row {url = prUrl number}

-- | One in ten has no row: independent lists are seldom all empty at once.
genSnapshot :: Gen Snapshot
genSnapshot = Gen.frequency [(1, pure quiet), (9, genRows)]
  where
    genRows = do
        pulls <- Gen.list (Range.linear 0 5) genPullRow
        redMains <- Gen.subsequence [Repo "acme" "api", Repo "acme" "web"]
        questions <- Gen.subsequence (map question [2, 3])
        over <- Gen.subsequence (map finishedRun ["r1", "r2", "r3"])
        notFound <- Gen.subsequence (map prUrl [6 .. 8])
        pure quiet {pulls, redMains, questions, over, notFound}
