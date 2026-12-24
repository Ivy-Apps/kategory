module State.Protocol.ChiefStartSpec (spec) where

import Control.Monad (void)
import Data.Aeson (Value (Null), object, (.=))
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Maybe (fromJust, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Artifact (AbsPath, absPath)
import State.Category.Fuel (Fuel (..))
import State.FlowName (LedFlow (Engineer))
import State.Protocol.Caller (OwnRun (..))
import State.Protocol.ChiefStart
import State.Protocol.Lineage (Lineage (..), Member (..))
import State.Protocol.LineageGen (
    engineer,
    finished,
    leadSession,
    led,
    onRound,
    one,
    rootOf,
    sessionBy,
    stopped,
    tenX,
 )
import State.Run.Ask (
    Link (Direct),
    Parent (..),
    Principal (..),
 )
import State.Run.Event (
    AgentLaunch (..),
    Event (SelfResumed, WorktreeMoved),
    SessionId (..),
    Verbatim,
    parseVerbatim,
 )
import State.Run.Event qualified as Envelope (Envelope (..))
import State.Run.Event qualified as Event (Start (..))
import State.Run.EventGen (absolutePath, runId, start)
import State.Run.Fold (RunState (..))
import State.Run.Id (EventRef (..))
import State.Run.SelfResume (SelfResume (SuccessorLaunched), Successor (..))
import State.Run.SelfResume qualified as SelfResume
import State.Run.Trigger (Trigger (..))
import State.Step.Artifact (
    Branch (..),
    NonBlank,
    PlanCall (ChildConfirms),
    PrAddress (..),
    Repo (..),
    Shape (OwnPr),
    parseNonBlank,
 )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.ChiefStart" $ do
    describe "startingJson" $
        it "writes a launch with every key of the launcher's contract" $
            fmap (startingJson . starting) (promptOf EngineerRole Nothing "go")
                `shouldBe` Right
                    ( object
                        [ "session" .= ("3f2a1b4c-0000-4000-8000-000000000000" :: Text)
                        , "title" .= ("fix it" :: Text)
                        , "repo" .= ("acme/widget" :: Text)
                        , "worktree" .= ("/work/.claude/worktrees/chief-fix-a" :: Text)
                        , "prompt" .= either (const "") promptText (promptOf EngineerRole Nothing "go")
                        , "dead" .= ["s7" :: Text]
                        , "tmux_gone" .= ([] :: [Text])
                        , "case" .= object ["kind" .= ("launch" :: Text), "branch" .= ("fix/a" :: Text)]
                        ]
                    )

    describe "newPrompt" $ do
        it "gives an engineer its base, its Fuel and a whole init line, the brief last" $
            fmap promptText (promptOf EngineerRole (Just Low) "don't; stop")
                `shouldBe` Right
                    "/engineer\n\
                    \Base: main\n\
                    \Fuel: low\n\
                    \state init --notes /tmp/engineer-acme-widget-fix-a-3f2a1b4c/ --goal 'don'\\''t; stop'\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

        it "leaves Fuel out where none is given, so the agent asks the user" $
            fmap promptText (promptOf EngineerRole Nothing "go")
                `shouldBe` Right
                    "/engineer\n\
                    \Base: main\n\
                    \state init --notes /tmp/engineer-acme-widget-fix-a-3f2a1b4c/ --goal go\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

        it "gives an architect the user's words as typed, then its Fuel" $
            fmap promptText (promptOf ArchitectRole (Just Max) "don't\nstop;")
                `shouldBe` Right
                    "/architect don't\n\
                    \stop;\n\
                    \Fuel: max\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

        it "gives a 10x engineer the user's words as typed" $
            fmap promptText (promptOf TenXRole Nothing "ship it")
                `shouldBe` Right
                    "/10x-engineer ship it\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

        it
            "refuses a prompt one byte over the limit, counted in UTF-8, and takes one at it"
            $ do
                let around =
                        "/10x-engineer \nYour brief, to read before you plan: state artifact show 0a1b2c3d:7"
                    room = maxPromptBytes - Text.length around
                    -- A two-byte character, and one more where the room is odd.
                    full = Text.replicate (room `div` 2) "\233" <> Text.replicate (room `mod` 2) "a"
                void (promptOf TenXRole Nothing full) `shouldBe` Right ()
                void (promptOf TenXRole Nothing (full <> "a"))
                    `shouldBe` Left (PromptTooLong (maxPromptBytes + 1))

        it "never_ends_in_a_semicolon" . hedgehog $ do
            role <- forAll Gen.enumBounded
            words' <-
                forAll
                    ( Gen.text
                        (Range.linear 0 20)
                        (Gen.choice [Gen.unicode, Gen.element ("; \n" :: String)])
                    )
            let prompt = promptOf role Nothing ("a" <> words' <> ";")
            fmap (Text.isSuffixOf ";" . promptText) prompt === Right False

    describe "leadOf" $ do
        it "refuses a Fuel for the 10x engineer, whose Fuel is fixed" $
            leadOf TenXRole (Just Low) `shouldBe` Left Max

        it "takes any Fuel, or none, for the others" . hedgehog $ do
            role <- forAll (Gen.element [EngineerRole, ArchitectRole])
            fuel <- forAll (Gen.maybe Gen.enumBounded)
            assert (either (const False) (const True) (leadOf role fuel))

    describe "parseTitle"
        $ for_
            [ ("fix - the; parser", True)
            , ("-p", False)
            , ("fix it;", False)
            , (" ", False)
            , ("a\nb", False)
            ]
        $ \(raw, taken) ->
            it ((if taken then "takes " else "refuses ") <> show raw) $
                isJust (parseTitle raw) `shouldBe` taken

    describe "placeNew" $ do
        let place found occupied = placeNew here found occupied Nothing []
            leftover = placeNew here (CheckedOutAt here) True
        it "cuts a branch no one has at a free path" $
            place NoBranch False `shouldBe` Right CutsBranch

        it "refuses a path something is at" $
            place NoBranch True `shouldBe` Left PathTaken

        it "refuses a branch that exists in no worktree" $
            map (place BranchExists) [False, True] `shouldBe` replicate 2 (Left BranchTaken)

        it "refuses a branch another worktree is on" $
            map (place (CheckedOutAt there)) [False, True]
                `shouldBe` replicate 2 (Left (BranchHeld there))

        it "refuses its own worktree once the directory is gone" $
            place (CheckedOutAt here) False `shouldBe` Left (BranchHeld here)

        it "goes on with a leftover no run started in" $
            leftover Nothing [launchedBy "s7" NoOwnRun] `shouldBe` Right ReusesLeftover

        it "refuses a leftover a run was placed in" $
            leftover (Just run) [] `shouldBe` Left (RunStartedThere run)

        it "refuses a leftover whose session started a run, wherever that run is" $
            leftover Nothing [launchedBy "s7" NoOwnRun, launchedBy "s8" (OwnRun run)]
                `shouldBe` Left (RunStartedThere run)

        it "refuses a leftover whose session's run does not read" $
            leftover Nothing [launchedBy "s7" OwnRunUnread]
                `shouldBe` Left (MaybeStartedThere (SessionId "s7"))

    describe "maybeLive" $
        it "lists each session not known to have started a run of its own" $
            maybeLive
                [ launchedBy "s1" NoOwnRun
                , launchedBy "s2" (OwnRun run)
                , launchedBy "s3" OwnRunUnread
                ]
                `shouldBe` [SessionId "s1", SessionId "s3"]

    describe "roundPrompt" $
        it "gives an engineer the PR, in its words and its init line, and the PR's base" $
            fmap
                promptText
                ( roundPrompt
                    session
                    repo
                    RoundBranches {head = branch, base = Branch "epic/x"}
                    one
                    (Just Low)
                    (EventRef (runId "0a1b2c3d") 7)
                    (verbatim "fix it")
                )
                `shouldBe` Right
                    "/engineer\n\
                    \Base: epic/x\n\
                    \Fuel: low\n\
                    \Round on PR: https://github.com/acme/api/pull/1\n\
                    \state init --notes /tmp/engineer-acme-widget-fix-a-3f2a1b4c/ --pr 'https://github.com/acme/api/pull/1' --goal 'fix it'\n\
                    \The branch here may be behind origin: pull it before you work.\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

    describe "parsePullRequest" $ do
        it "reads no PR where GitHub nulls it or its repository" $
            map
                (parsePullRequest . (\shown -> object ["data" .= object ["repository" .= shown]]))
                [Null, object ["pullRequest" .= Null]]
                `shouldBe` replicate 2 (Right Nothing)

        it "refuses a reply of another shape" $
            parsePullRequest (object []) `shouldSatisfy` either (const True) (const False)

    describe "takesRound" $ do
        let prIn state = PullRequest state branch (Branch "main")
        it "takes an open PR, its head's repository in any case" $
            takesRound repo (Just (prIn OpenPr (Just (Repo "Acme" "Widget"))))
                `shouldBe` Right (RoundBranches branch (Branch "main"))

        for_
            [ ("no PR", Nothing, NoSuchPr)
            , ("a closed one", Just (prIn ClosedPr (Just repo)), PrIsClosed)
            , ("a merged one", Just (prIn MergedPr (Just repo)), PrIsMerged)
            ,
                ( "a fork's"
                , Just (prIn OpenPr (Just (Repo "x" "widget")))
                , HeadElsewhere (Just (Repo "x" "widget"))
                )
            , ("a deleted fork's", Just (prIn OpenPr Nothing), HeadElsewhere Nothing)
            ]
            $ \(name, shown, why) ->
                it ("refuses " <> name) $ takesRound repo shown `shouldBe` Left why

    describe "notHeld" $ do
        let onOne = notHeld (PrAddress (Repo "Acme" "api") 1) . map rootOf
            r1 = runId "r1"
        it "refuses the PR of a run that is not over" $
            onOne [onRound "r1" one []] `shouldBe` Left (HeldByRun r1)

        it "names the root whose child run has the PR" $
            onOne [tenX [] [onRound "c1" one []]]
                `shouldBe` Left (HeldByRun (rootOf (tenX [] [])).state.run)

        it "refuses it for an unreadable child of a run that is not over" $
            onOne [tenX [] [Unread (runId "c1")]]
                `shouldBe` Left (MaybeHeldBy (rootOf (tenX [] [])).state.run (runId "c1"))

        it "passes over an unreadable child of a run in another repository" $ do
            let inWidget =
                    tenX
                        []
                        [ engineer "c1" [WorktreeMoved (absolutePath "/w") (Just repo)]
                        , Unread (runId "c2")
                        ]
            onOne [inWidget] `shouldBe` Right ()
            notHeld (PrAddress repo 1) [rootOf inWidget]
                `shouldBe` Left (MaybeHeldBy (rootOf inWidget).state.run (runId "c2"))

        it "takes it once its runs finished or stopped, or are on another PR" $ do
            onOne [onRound "r1" one finished, onRound "r2" one [stopped], engineer "r3" []]
                `shouldBe` Right ()
            notHeld (PrAddress (Repo "acme" "api") 2) [rootOf (onRound "r1" one [])]
                `shouldBe` Right ()

    describe "placeRound"
        $ for_
            [ ("reuses a standing worktree", Free, StandingAt there, Right (Reuses there))
            , ("places a branch in no worktree", Free, InNoWorktree, Right Places)
            , ("replaces a gone one elsewhere", Free, GoneAt there, Right (Replaces there))
            ,
                ( "replaces a gone one at the path"
                , Recorded
                , GoneAt here
                , Right (Replaces here)
                )
            , ("refuses the main checkout", Free, InMainCheckout there, Left (InMain there))
            , ("refuses a head that is nowhere", Free, HeadNowhere, Left HeadMissing)
            , ("refuses a taken path", Occupied, InNoWorktree, Left PlaceTaken)
            , ("refuses a path recorded for another", Recorded, InNoWorktree, Left PlaceTaken)
            ,
                ( "keeps a gone one while the path is another's"
                , Recorded
                , GoneAt there
                , Left PlaceTaken
                )
            ]
        $ \(name, at, found, placed) -> it name $ placeRound here at found `shouldBe` placed

    describe "a revive's JSON"
        $ it
            "names its run, its lead's session and the successors that never took it over"
        $ startingJson
            Starting
                { session
                , title
                , repo
                , worktree = here
                , prompt = revivePrompt Engineer run
                , dead = [SessionId "s7"]
                , kind = TakesOver run [tmuxOf 2]
                }
            `shouldBe` object
                [ "session" .= ("3f2a1b4c-0000-4000-8000-000000000000" :: Text)
                , "title" .= ("fix it" :: Text)
                , "repo" .= ("acme/widget" :: Text)
                , "worktree" .= ("/work/.claude/worktrees/chief-fix-a" :: Text)
                , "prompt" .= ("/engineer resume 0a1b2c3d" :: Text)
                , "dead" .= ["s7" :: Text]
                , "tmux_gone" .= ["relay-2" :: Text]
                , "case" .= object ["kind" .= ("revive" :: Text), "run" .= ("0a1b2c3d" :: Text)]
                ]

    describe "revivable" $ do
        let revives root = revivable (runId "chief") root.state root.logged
            r1 = runId "r1"
            inSession by from events = rootOf (led r1 from (map (SessionId by,) events))
        it "refuses the caller's own run" $
            revivable
                r1
                (rootOf (engineer "r1" [])).state
                (rootOf (engineer "r1" [])).logged
                `shouldBe` Left IsCallers

        it "refuses a run whose log names no session" $
            revives (rootOf (engineer "r1" [])) `shouldBe` Left LedByNone

        it "takes the session that started a run no session bound" $ do
            let root = rootOf (engineer "r1" [])
                started = (\line -> line {Envelope.session = Just (SessionId "s7")}) <$> root.logged
            revivable (runId "chief") root.state started
                `shouldBe` Right (Revival Engineer (SessionId "s7") [])

        it "names the successors launched since the latest bind alone" $ do
            let bind = sessionBy (ByInit Nothing)
            revives (inSession "b" start [successor 1, bind, successor 2])
                `shouldBe` Right (Revival Engineer (SessionId "b") [tmuxOf 2])

        it "refuses_every_run_that_is_over_or_a_child_and_else_names_its_latest_bind"
            . hedgehog
            $ do
                binds <-
                    forAll (Gen.list (Range.linear 0 5) (Gen.element ["b", "c", "d" :: Text]))
                ending <- forAll (Gen.element [Nothing, Just [stopped], Just finished])
                child <- forAll Gen.bool
                let from
                        | child = start {Event.principal = byParent}
                        | otherwise = start
                    root =
                        rootOf . led r1 from $
                            [(SessionId by, sessionBy (ByInit Nothing)) | by <- binds]
                                <> map (leadSession,) (concat ending)
                    latest = foldl' (\_ by -> SessionId by) leadSession binds
                case (child, ending) of
                    (False, Nothing) -> fmap (.leader) (revives root) === Right latest
                    (True, _) -> revives root === Left (IsChildOf (runId "p1"))
                    (False, Just _) -> assert (isLeft (revives root))

    describe "reviveRepo" $ do
        it "takes the run's repository, whatever its case" $
            reviveRepo (Just repo) (Repo "Acme" "Widget") `shouldBe` Right repo
        it "refuses another one, and any for a run of none" $ do
            reviveRepo (Just repo) (Repo "acme" "api") `shouldBe` Left (RunElsewhere repo)
            reviveRepo Nothing repo `shouldBe` Left RepoUnknown

    describe "dropsHolder"
        $ for_
            [ ("drops nothing for a branch in no worktree", InNoWorktree, Right Nothing)
            , ("drops the gone worktree that holds it", GoneAt there, Right (Just there))
            , ("refuses a standing one", StandingAt there, Left (BranchHeldAt branch there))
            ,
                ( "refuses the main checkout"
                , InMainCheckout there
                , Left (BranchHeldAt branch there)
                )
            , ("refuses a branch that is nowhere", HeadNowhere, Left (BranchLost branch))
            ]
        $ \(name, found, dropped) -> it name $ dropsHolder branch found `shouldBe` dropped
  where
    run = runId "0a1b2c3d"

-- | The launch of a run's successor, as its relay logs it.
successor :: Natural -> Event
successor n =
    SelfResumed
        ( SuccessorLaunched
            ( SelfResume.Launch
                (Successor title (tmuxOf n) (fromJust (parseNonBlank "linux")))
                n
            )
        )

tmuxOf :: Natural -> NonBlank
tmuxOf n = fromJust (parseNonBlank ("relay-" <> Text.pack (show n)))

byParent :: Principal
byParent = ByRole (Parent (runId "p1") Direct) OwnPr ChildConfirms

starting :: Prompt -> Starting
starting prompt =
    Starting
        { session
        , title
        , repo
        , worktree = here
        , prompt
        , dead = [SessionId "s7"]
        , kind = Launch branch
        }

promptOf :: Role -> Maybe Fuel -> Text -> Either PromptTooLong Prompt
promptOf role fuel words' =
    newPrompt
        session
        repo
        (Branch "main")
        branch
        (either (error . show) id (leadOf role fuel))
        (EventRef (runId "0a1b2c3d") 7)
        (verbatim words')

launchedBy :: Text -> OwnRun -> Launched
launchedBy by =
    Launched
        AgentLaunch {repo, worktree = here, branch, title, session = SessionId by}

session :: SessionId
session = SessionId "3f2a1b4c-0000-4000-8000-000000000000"

title :: NonBlank
title = fromJust (parseNonBlank "fix it")

repo :: Repo
repo = Repo "acme" "widget"

branch :: Branch
branch = Branch "fix/a"

here, there :: AbsPath
here = path "/work/.claude/worktrees/chief-fix-a"
there = path "/elsewhere"

path :: FilePath -> AbsPath
path = fromJust . absPath

verbatim :: Text -> Verbatim
verbatim = fromJust . parseVerbatim
