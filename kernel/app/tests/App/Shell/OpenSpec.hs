-- | @state chief open@ over the doubles: the whole list, and each part that fails alone.
module App.Shell.OpenSpec (spec) where

import App.Testlib.ChiefWorld
import App.Testlib.World
import Data.Aeson (Value (Null))
import Data.IORef (IORef, modifyIORef')
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Chief.Logic.LiveSessions (
    Activity (..),
    Listing (Partial),
    LiveSession (title),
 )
import Processes.Chief.Logic.Pull (Stage (..))
import Processes.Chief.Logic.Pull qualified as Pull (OpenFacts (branch))
import Processes.Chief.Testlib.GithubPulls (GitHub (..))
import Processes.Chief.Testlib.LineageGen qualified as LineageGen (live)
import Processes.Chief.Testlib.PullGen (approvable, at, pull)
import Shared.Stored.Id (runIdText)
import Shared.Stored.StepArtifact (Branch (..))
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "state chief open over the doubles" $ before newWorld $ do
    it "prints what waits, who works and the PRs not merged, and writes nothing" $ \world -> do
        (run, qid) <- working world
        before' <- logs world run

        opened <- state world ["chief", "open"]

        (opened.code, opened.err, cells opened.out)
            `shouldBe` ( 0
                       , []
                       ,
                           [
                               [ "question"
                               , codeFor "R" qid
                               , qid
                               , "Design"
                               , run
                               , "engineer"
                               , "o/r"
                               , "s2"
                               , "which store?"
                               ]
                           , ["agent", run, "engineer", "o/r", "gaps", "busy", "s2", "Fix it"]
                           , ["agent", "\\N", "\\N", "\\N", "\\N", "waits: permission", "s7", "\\N"]
                           , ["pr", prUrl <> "0", "draft", "none", "\\N", "PR 10"]
                           , ["pr", prUrl, "ready", "passing", run, "PR 1"]
                           , ["dependabot", "o/r", "2", "9, 8"]
                           ]
                       )
        logs world run `shouldReturn` before'

    it "counts a run whose session is gone, and shows its question still" $ \world -> do
        (_, qid) <- working world
        besideChief world []
        later world (25 * 60 * 60)

        opened <- state world ["chief", "open"]

        (opened.code, take 2 (map (take 3) (cells opened.out)))
            `shouldBe` (0, [["question", codeFor "R" qid, qid], ["dead", "1", "0"]])

    it
        "gives a session whose run does not read no row, and one with no run a plain row"
        $ \world -> do
            _ <- working world
            editLogIn world otherNotes appendUnread
            later world (25 * 60 * 60)

            opened <- state world ["chief", "open", "o/r"]

            ( opened.code
                , filter ((`elem` [["agent"], ["dead"]]) . take 1) (cells opened.out)
                )
                `shouldBe` ( 0
                           , [["agent", "\\N", "\\N", "\\N", "\\N", "waits: permission", "s7", "\\N"]]
                           )

    it "shows the questions of two roots, each with the code of its repository" $ \world -> do
        chiefAlone world
        first <- askedIn world "alpha"
        second <- askedIn world "beta"

        questions world
            `shouldReturn` [ ["question", codeFor "A" first, first]
                           , ["question", codeFor "B" second, second]
                           ]

    it "shows a child's question only once its root forwarded it to the user" $ \world -> do
        (root, qid) <- childAsking world

        unforwarded <- questions world
        atWorktree world "/work"
        succeeds world ["forward", qid]
        forwarded <- questions world

        root `shouldSatisfy` (/= Text.takeWhile (/= ':') qid)
        (unforwarded, forwarded) `shouldBe` ([], [["question", codeFor "X" qid, qid]])

    it "shows the other questions when a root's log does not read" $ \world -> do
        chiefAlone world
        _ <- askedIn world "alpha"
        second <- askedIn world "beta"
        editLogIn world "/alpha-notes" newerStart

        questions world `shouldReturn` [["question", codeFor "B" second, second]]

    it "shows a root's question when its child's log does not read" $ \world -> do
        _ <- childAsking world
        atWorktree world "/work"
        qid <- askedToUser world
        editLogIn world "/child" newerStart

        questions world `shouldReturn` [["question", codeFor "X" qid, qid]]

    it "shows a question's escape sequences as text, never raw" $ \world -> do
        chiefAlone world
        _ <- askedQId world ["--kind", "Design", "--to", "user", "\ESC[2Kwhich?"]

        opened <- state world ["chief", "open"]

        map last (take 1 (cells opened.out)) `shouldBe` ["\\x1b[2Kwhich?"]

    describe "a part that cannot be read is an error row, and exit 1" $ do
        it "GitHub, with the questions and the agents still there" $ \world -> do
            _ <- working world
            change world (\hub -> hub {down = Just "HTTP 502\n"})

            opened <- state world ["chief", "open"]

            (opened.code, firsts (take 3 opened.out), drop 3 opened.out)
                `shouldBe` ( 1
                           , ["question", "agent", "agent"]
                           ,
                               [ "error\tprs\tHTTP 502"
                               , "fix: run chief open again once GitHub answers"
                               ]
                           )

        it "a repository that GitHub does not show, with the PRs of the others" $ \world -> do
            _ <- working world

            opened <- state world ["chief", "open", "o/gone"]

            (opened.code, firsts opened.out)
                `shouldBe` ( 1
                           ,
                               [ "question"
                               , "agent"
                               , "agent"
                               , "error"
                               , "pr"
                               , "pr"
                               , "dependabot"
                               , "fix: check the name o/gone, and that this GitHub account may read it"
                               ]
                           )

        it "a session, with the others still there, and no run is called dead" $ \world -> do
            _ <- working world
            later world (25 * 60 * 60)
            modifyIORef' world $ \w ->
                w
                    { live =
                        Partial
                            "session s4: its file is no JSON"
                            [LineageGen.live "s7" Resting]
                    }

            opened <- state world ["chief", "open"]

            (opened.code, firsts opened.out)
                `shouldBe` ( 1
                           ,
                               [ "question"
                               , "agent"
                               , "error"
                               , "pr"
                               , "pr"
                               , "dependabot"
                               , "fix: run chief open again; if a session still cannot be read, end it"
                               ]
                           )

    it "says so when it knows no repository to ask about" $ \world -> do
        chiefAlone world

        opened <- state world ["chief", "open"]

        (opened.code, opened.out)
            `shouldBe` (0, ["no_repo", "fix: name the repositories: chief open <owner/name>..."])

    it "tells a session that is not chief nothing, exit 2" $ \world -> do
        sessionExported world

        opened <- state world ["chief", "open", "o/r"]

        (opened.code, opened.out) `shouldBe` (2, [])

{- | A chief, session @s1@, and a run of session @s2@ that handed PR 1 over and
asks the user: the ids of the run and of the question. One more session runs,
and GitHub has a draft, two PRs of Dependabot's and a merged one too.
-}
working :: IORef World -> IO (Text, Text)
working world = do
    withOrigin world "https://github.com/o/r.git"
    _ <- chiefOf world
    (run, qid) <- inOtherRun world $ do
        readied world
        asked <- askedToUser world
        run <- runIdText <$> otherRun world
        takenOverBy world "s2" Null run
        pure (run, asked)
    besideChief
        world
        [ (LineageGen.live "s2" (Working "busy")) {title = Just "Fix it"}
        , LineageGen.live "s7" (AtDialog "permission")
        ]
    change world $ \hub ->
        hub
            { pulls =
                Map.fromList
                    [ (1, pull (UpForMerge approvable))
                    , (7, pull (MergedAt (at 0)))
                    , (8, pull (UpForMerge dependabots))
                    , (9, pull (UpForMerge dependabots))
                    , (10, pull InDraft)
                    ]
            }
    pure (run, qid)
  where
    dependabots = approvable {Pull.branch = Branch "dependabot/npm/left-pad"}

-- | A chief whose session is the only one that runs.
chiefAlone :: IORef World -> IO ()
chiefAlone world = do
    _ <- chiefOf world
    besideChief world []

-- | A root run in the repository @o/<name>@ asks the user: its question's id.
askedIn :: IORef World -> Text -> IO Text
askedIn world name = do
    withOrigin world ("https://github.com/o/" <> name)
    addWorktree world dir
    atWorktree world dir
    _ <- startedIn world ["--notes", "/" <> name <> "-notes"]
    qid <- askedToUser world
    qid <$ atWorktree world "/work"
  where
    dir = "/" <> Text.unpack name

-- | Chief elsewhere, and a child of a run at @/work@ that asks its root: the ids of the root and the question.
childAsking :: IORef World -> IO (Text, Text)
childAsking world = do
    chiefElsewhere world
    besideChief world []
    root <- tenXAtFanOut world
    _ <- childRun world root "/child" "t1"
    qid <- askedQId world ["--kind", "Design", "which", "store?"]
    sessionExported world
    pure (root, qid)

-- | The questions @chief open@ shows: each one's kind, code and id.
questions :: IORef World -> IO [[Text]]
questions world =
    map (take 3) . filter ((== ["question"]) . take 1) . cells . (.out)
        <$> state world ["chief", "open"]

-- | The logs of chief's run and of this one, as the store holds them.
logs :: IORef World -> Text -> IO [[Text]]
logs world run = do
    chief <- called world ["chief", "check"]
    traverse (\one -> called world ["dump", one]) (run : chief)

cells :: [Text] -> [[Text]]
cells = map (Text.splitOn "\t")

-- | Each row's kind, and each fix whole.
firsts :: [Text] -> [Text]
firsts = map (Text.takeWhile (/= '\t'))
