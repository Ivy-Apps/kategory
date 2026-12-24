module State.Cli.Render.SnapshotSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Effects.Log (terminalLines)
import Hedgehog (Gen, forAll, (/==), (===))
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
    Relayed (..),
    RelayedBy (..),
    Report (..),
    Root (..),
    Row (..),
 )
import State.Run.Ask (Kind (Pick), QId (..), Question (..))
import State.Run.Event (SessionId (..))
import State.Run.EventGen (oneLine, runId)
import State.Show (tshow)
import State.Step.Artifact (Repo (..), Url (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Cli.Render.Snapshot" $ do
    it "prints a line per row, sorted, then the digest of the lines above it" $
        Text.lines
            ( printed
                quiet
                    { approver = NoApprover IsTheAgent
                    , waiting = quiet.waiting {rows = [over "r1"], unreadable = 2}
                    , pulls = [pullRow Ready, pullRow (Blocked ByRule)]
                    , redMains = [Repo "acme" "api"]
                    , notFound = 3
                    }
            ).text
            -- The digest is `sha256sum`'s of the lines above.
            `shouldBe` [ "approver\tnone\tis the agents' own account"
                       , "blocked\tr1\tengineer\tacme/api\ta\thttps://github.com/acme/api/pull/1\taaaaaaa\ta rule of the repository"
                       , "finished\tr1\tengineer\tacme/api\ta\t\\N"
                       , "main_red\tacme/api"
                       , "not_found\t3"
                       , "ready\tr1\tengineer\tacme/api\ta\thttps://github.com/acme/api/pull/1\taaaaaaa\t\\N"
                       , "unreadable\t2"
                       , "snapshot\t60852d543e83b73f"
                       ]

    it "prints an answer its agent has not taken up, with no transcript" $
        take
            1
            (Text.lines (printed quiet {waiting = quiet.waiting {rows = [unmoved]}}).text)
            `shouldBe` ["unmoved\tA5\tr1:5\tr1\tengineer\tacme/api\ta\t\\N\tuser"]

    -- The digest is `printf '' | sha256sum`'s.
    it "prints the digest alone when nothing waits" $
        (printed quiet).text `shouldBe` "snapshot\te3b0c44298fc1c14\n"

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
            ["approver", "not_found", "snapshot", "unmoved", "finished", "unreadable"]
                <> map stateName shownStates
        , kind `notElem` concatMap (Text.splitOn ", " . Text.takeWhile (/= ':')) help
        ]
            `shouldBe` []

    it "gives the same rows, in any order, one text and digest" . hedgehog $ do
        snapshot <- forAll genSnapshot
        pulls <- forAll (Gen.shuffle snapshot.pulls)
        redMains <- forAll (Gen.shuffle snapshot.redMains)
        rows <- forAll (Gen.shuffle snapshot.waiting.rows)
        printed snapshot {pulls, redMains, waiting = snapshot.waiting {rows}}
            === printed snapshot

    it "gives one row more another digest" . hedgehog $ do
        snapshot <- forAll genSnapshot
        extra <- forAll genPullRow
        (printed snapshot {pulls = extra : snapshot.pulls}).digest
            /== (printed snapshot).digest

    it "reads back the digest it prints, and no other spelling" . hedgehog $ do
        shown <- printed <$> forAll genSnapshot
        let raw = Text.takeWhileEnd (/= '\t') (Text.stripEnd shown.text)
        parseDigest raw === Just shown.digest
        map parseDigest ["", Text.drop 1 raw, raw <> "0", Text.drop 1 raw <> "A"]
            === replicate 4 Nothing

printed :: Snapshot -> Printed
printed = Snapshot.printed terminalLines

quiet :: Snapshot
quiet =
    Snapshot
        { approver = Approver approver
        , waiting = Report {rows = [], silent = 0, older = 0, unreadable = 0}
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
        , url = Url "https://github.com/acme/api/pull/1"
        , head = headSha
        }

root :: Text -> Root
root name = Root (runId name) EngineerFlow (Just (Repo "acme" "api"))

over :: Text -> Row
over name = OverRow (root name) (Just (Lead (SessionId "a") Nothing)) EndFinished (at 0)

unmoved :: Row
unmoved =
    UnmovedRow
        ( Relayed
            (root "r1")
            (Just (Lead (SessionId "a") Nothing))
            (Question (QId (runId "r1") 5) Pick (oneLine "Which?"))
            ByTheUser
            7
            (at 0)
        )

genPullRow :: Gen PullRow
genPullRow = do
    row <- pullRow <$> Gen.element shownStates
    number <- Gen.int (Range.linear 1 5)
    pure row {url = Url ("https://github.com/acme/api/pull/" <> tshow number)}

genSnapshot :: Gen Snapshot
genSnapshot = do
    pulls <- Gen.list (Range.linear 0 5) genPullRow
    redMains <- Gen.subsequence [Repo "acme" "api", Repo "acme" "web"]
    rows <-
        Gen.list
            (Range.linear 0 4)
            (Gen.element (unmoved : map over ["r1", "r2", "r3"]))
    pure quiet {pulls, redMains, waiting = quiet.waiting {rows}}
