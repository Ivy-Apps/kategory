module State.Cli.Render.SnapshotSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Effects.Log (terminalLines)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Cli.Render.Snapshot hiding (printed)
import State.Cli.Render.Snapshot qualified as Snapshot
import State.FlowName (FlowName (EngineerFlow))
import State.Protocol.Pull
import State.Protocol.PullGen (approvedSha, approver, at, headSha, says)
import State.Protocol.Snapshot (PullRow (..), Snapshot (..))
import State.Protocol.Waiting (
    Ending (..),
    Lead (..),
    Root (..),
    Row (..),
 )
import State.Run.Event (SessionId (..))
import State.Run.EventGen (runId)
import State.Show (tshow)
import State.Step.Artifact (Repo (..), Url (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Cli.Render.Snapshot" $ do
    it "prints a line per row, sorted" $
        map
            (.text)
            ( printed
                quiet
                    { approver = NoApprover IsTheAgent
                    , waiting = [over "r1"]
                    , pulls = [pullRow Ready, pullRow MainRed]
                    , redMains = [Repo "acme" "api"]
                    , notFound = 3
                    }
            )
            `shouldBe` [ "approver\tnone\tis the agents' own account\n"
                       , "finished\tr1\tengineer\tacme/api\ta\t\\N\n"
                       , "main_red\tacme/api\n"
                       , "main_red\tr1\tengineer\tacme/api\ta\thttps://github.com/acme/api/pull/1\taaaaaaa\t\\N\n"
                       , "not_found\n"
                       , "ready\tr1\tengineer\tacme/api\ta\thttps://github.com/acme/api/pull/1\taaaaaaa\t\\N\n"
                       ]

    -- `printf 'main_red\tacme/api\n' | sha256sum`, and the same of `not_found`.
    it "names each line in the digest by 8 hex digits of its hash, in order" $
        digestLine
            terminalLines
            (digestOf (printed quiet {redMains = [Repo "acme" "api"], notFound = 3}))
            `shouldBe` "snapshot\td1c90f94e2513e2c\n"

    it "keeps the line of the PRs not shown when their count changes" $
        printed quiet {notFound = 2} `shouldBe` printed quiet {notFound = 3}

    it "says none for the digest of no line" $
        digestLine terminalLines (digestOf (printed quiet))
            `shouldBe` "snapshot\tnone\n"

    it
        "names each state, and in its detail the checks, the hold, the time or the commit approved and when words last came"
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
                       , ("no_required_check", Nothing)
                       , ("main_red", Nothing)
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
            ]
                <> map stateName shownStates
        , kind `notElem` concatMap (Text.splitOn ", " . Text.takeWhile (/= ':')) help
        ]
            `shouldBe` []

    it "gives the same rows, in any order, the same lines" . hedgehog $ do
        snapshot <- forAll genSnapshot
        pulls <- forAll (Gen.shuffle snapshot.pulls)
        redMains <- forAll (Gen.shuffle snapshot.redMains)
        waiting <- forAll (Gen.shuffle snapshot.waiting)
        printed snapshot {pulls, redMains, waiting} === printed snapshot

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
        , waiting = []
        , pulls = []
        , redMains = []
        , notFound = 0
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
    , NoRequiredCheck
    , MainRed
    ]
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
        , url = Url "https://github.com/acme/api/pull/1"
        , head = headSha
        }

root :: Text -> Root
root name = Root (runId name) EngineerFlow (Just (Repo "acme" "api"))

over :: Text -> Row
over name = OverRow (root name) (Just (Lead (SessionId "a") Nothing)) EndFinished (at 0)

genPullRow :: Gen PullRow
genPullRow = do
    row <- pullRow <$> Gen.element shownStates
    number <- Gen.int (Range.linear 1 5)
    pure row {url = Url ("https://github.com/acme/api/pull/" <> tshow number)}

genSnapshot :: Gen Snapshot
genSnapshot = do
    pulls <- Gen.list (Range.linear 0 5) genPullRow
    redMains <- Gen.subsequence [Repo "acme" "api", Repo "acme" "web"]
    waiting <- Gen.subsequence (map over ["r1", "r2", "r3"])
    pure quiet {pulls, redMains, waiting}
