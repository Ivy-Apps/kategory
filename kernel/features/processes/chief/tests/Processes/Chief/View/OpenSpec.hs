module Processes.Chief.View.OpenSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Store.Tsv (terminalLines)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Data.Derived.LiveSessions (Activity (..))
import Processes.Chief.Logic.Open
import Processes.Chief.Logic.Pull (Outcome (..))
import Processes.Chief.Logic.Pull.OpenPrs (Author (..), NoPrs (..), OpenPr (..))
import Processes.Chief.Logic.Waiting (
    Ending (..),
    Lead (..),
    OpenQuestion (..),
    Relayed (..),
    Root (..),
 )
import Processes.Chief.Testlib.HelpColumns (linesUnlikeHelp)
import Processes.Chief.Testlib.LineageGen (at, leadSession, openQuestion)
import Processes.Chief.Testlib.PullGen (api)
import Processes.Chief.View.Open
import Shared.Stored.FlowName (FlowName (EngineerFlow))
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (PrAddress (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.View.Open" $ do
    it "prints each kind of row, its kind first" $
        Text.lines (printed rows)
            `shouldBe` [ "question\tA2\tr1:2\tPick\tr1\tengineer\tacme/api\t\\N\tWhich?"
                       , "unmoved\tr1:2\tr1\ta"
                       , "agent\tr1\tengineer\tacme/api\tcode\tasks: Which?\ts1\tFix it"
                       , "agent\tr2\tengineer\t\\N\tfinished\twaits: permission\ts2\t\\N"
                       , "agent\t\\N\t\\N\t\\N\t\\N\tbusy\ts3\t\\N"
                       , "dead\t2\t1"
                       , "pr\thttps://github.com/acme/api/pull/7\tready\tnone\t\\N\tFix it"
                       , "pr\thttps://github.com/acme/api/pull/7\tdraft\tfailing\tr1\tFix it"
                       , "dependabot\tacme/api\t2\t9, 8"
                       , "more\tacme/api\t3"
                       , "no_repo"
                       , "error\tagents\tno file"
                       , "error\tprs\tHTTP 502"
                       , "error\tacme/api\tGitHub shows this account no such repository"
                       ]

    it "says what to do about each error once, and about no repository" $
        map
            fixes
            [rows, [ErrorRow (GitHubFault "a"), ErrorRow (RepoFault api (Unread "b"))], []]
            `shouldBe` [
                           [ "name the repositories: chief open <owner/name>..."
                           , "run chief open again; if a session still cannot be read, end it"
                           , "run chief open again once GitHub answers"
                           , "check the name acme/api, and that this GitHub account may read it"
                           ]
                       , ["run chief open again once GitHub answers"]
                       , []
                       ]

    it "names in its help every kind of line it prints" $
        let named = foldMap (Text.splitOn ", " . Text.takeWhile (/= ':')) help
            kinds = "parked" : map (Text.takeWhile (/= '\t')) (Text.lines (printed rows))
         in filter (`notElem` named) kinds `shouldBe` []

    it "names in its help a column for each cell of a line" $
        linesUnlikeHelp help (printed rows) `shouldBe` []

    it "names in its help the columns of an unmoved answer" $
        [Text.takeWhile (/= '.') said | said <- help, "unmoved" `Text.isPrefixOf` said]
            `shouldBe` ["unmoved: question id, run, session"]

    it "keeps any title one cell on one line" . hedgehog $ do
        title <-
            forAll
                ( Gen.text
                    (Range.linear 0 12)
                    (Gen.choice [Gen.element ['\t', '\n', '\r', '\\'], Gen.unicode])
                )
        cover 20 "a tab or a line break" (Text.any (`elem` ("\t\n\r" :: String)) title)
        let text =
                printed
                    [ PrRow (OpenPr pr.address title False SomeoneElse Nothing) Nothing
                    , AgentRow (Agent NoRun Resting agent.session (Just title) Nothing)
                    ]
        map (length . Text.splitOn "\t") (Text.splitOn "\n" text) === [6, 8, 1]
  where
    rows =
        [ QuestionRow asked
        , UnmovedRow
            (Relayed asked.root (Just (Lead leadSession Nothing)) asked.question 4 (at 4) 4)
        , AgentRow agent
        , AgentRow
            ( Agent
                (InRun (Root (runId "r2") EngineerFlow Nothing) (Ended EndFinished))
                (AtDialog "permission")
                (SessionId "s2")
                Nothing
                Nothing
            )
        , AgentRow (Agent NoRun (Working "busy") (SessionId "s3") Nothing Nothing)
        , DeadRow 2 1
        , PrRow pr Nothing
        , PrRow pr {draft = True, checks = Just Failed} (Just (runId "r1"))
        , DependabotRow api (9 :| [8])
        , MoreRow api 3
        , NoRepoRow
        , ErrorRow (SessionsFault "no file")
        , ErrorRow (GitHubFault "HTTP 502")
        , ErrorRow (RepoFault api RepoNotShown)
        ]
    asked = openQuestion (QId (runId "r1") 2) (Just api)
    agent =
        Agent
            { run =
                InRun (Root (runId "r1") EngineerFlow (Just api)) (AtStep (StateName "code"))
            , activity = Asking "Which?"
            , session = SessionId "s1"
            , title = Just "Fix it"
            , since = Nothing
            }

printed :: [Row] -> Text
printed = terminalLines . map row

pr :: OpenPr
pr = OpenPr (PrAddress api 7) "Fix it" False SomeoneElse Nothing
