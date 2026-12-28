module Processes.Chief.Logic.ChiefStartSpec (spec) where

import Control.Monad (void)
import Data.Aeson (Value (Null), object, (.=))
import Data.Either (isLeft, isRight)
import Data.Foldable (for_)
import Data.List (unsnoc)
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Child (Stop (..), StopCause (ClosedByChief))
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (Reopened, Stopped, WorktreeMoved),
 )
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Principal (Link (Direct), Parent (..), Principal (..))
import Facts.Questions.Api (QuestionEvent (Forwarded))
import Facts.Questions.Data.Stored.Asking (Asker (Itself))
import Facts.Questions.Data.Stored.Question (Above (TheUser), Kind (Scope))
import Facts.Roadmap.Testlib.Fixtures (itemId)
import Facts.Workgraph.Api (WorkgraphEvent (EpicMoved))
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (Opens))
import Hedgehog (annotateShow, assert, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (ItemKey (..))
import Processes.Chief.Logic.ChiefStart
import Processes.Chief.Logic.Lineage (Lineage (..), Member (..))
import Processes.Chief.Testlib.LineageGen (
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
import Processes.Handover.Data.Stored.SelfResume (
    SelfResume (SuccessorLaunched),
    Successor (..),
 )
import Processes.Handover.Data.Stored.SelfResume qualified as SelfResume
import Processes.Handover.Logic.Relay (parseTitle)
import Processes.Hooks.Logic.Hook (Typed (..), typedOf)
import Run.Caller (OwnRun (..))
import Run.Event (Event (OfEngine, OfQuestion, OfWorkgraph, SelfResumed))
import Run.Event qualified as Envelope (Envelope (..))
import Run.State (RunState (..))
import Run.Testlib.EventGen (answeredHere, asksWhich)
import Run.Testlib.LogLines (start)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.FlowName (LedFlow (Engineer))
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (Digest (..), EventRef (..), RunId, SessionId (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.StepArtifact (
    Branch (..),
    NonBlank,
    PlanCall (ChildConfirms),
    PrAddress (..),
    Repo (..),
    Sha (..),
    Shape (OwnPr),
    Url (..),
    parseEpicName,
    parseNonBlank,
 )
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Trigger (Trigger (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (absolutePath, runId, titled, verbatim)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.ChiefStart" $ do
    describe "startingJson" $ do
        let contract tmuxGone kind =
                object
                    [ "session" .= ("3f2a1b4c-0000-4000-8000-000000000000" :: Text)
                    , "title" .= ("fix it" :: Text)
                    , "worktree" .= ("/work/.claude/worktrees/chief-fix-a" :: Text)
                    , "prompt" .= ("/engineer resume 0a1b2c3d" :: Text)
                    , "dead" .= ["s7" :: Text]
                    , "tmux_gone" .= (tmuxGone :: [Text])
                    , "item" .= ("ab00000000000000" :: Text)
                    , "case" .= object kind
                    ]
        it "writes a launch with every key of the launcher's contract" $
            startingJson (starting (Launch repo branch Nothing))
                `shouldBe` contract
                    []
                    [ "kind" .= ("launch" :: Text)
                    , "repo" .= ("acme/widget" :: Text)
                    , "branch" .= ("fix/a" :: Text)
                    , "roadmap" .= Null
                    ]

        it "names the roadmap item a launch builds, and its bases" $
            startingJson
                ( starting
                    ( Launch
                        repo
                        branch
                        (Just (Building (itemId "upper") (Set.fromList [itemId "other", itemId "lower"])))
                    )
                )
                `shouldBe` contract
                    []
                    [ "kind" .= ("launch" :: Text)
                    , "repo" .= ("acme/widget" :: Text)
                    , "branch" .= ("fix/a" :: Text)
                    , "roadmap"
                        .= object
                            [ "item" .= ("upper" :: Text)
                            , "bases" .= ["lower" :: Text, "other"]
                            ]
                    ]

        it "names a revive's run and the successors that never took it over" $
            startingJson (starting (TakesOver run [tmuxOf 2]))
                `shouldBe` contract
                    ["relay-2"]
                    ["kind" .= ("revive" :: Text), "run" .= ("0a1b2c3d" :: Text)]

    describe "newPrompt" $ do
        it "gives an engineer its base, its Fuel and a whole init line, the brief last" $
            fmap promptText (promptOf EngineerRole (Just Low) "don't; stop")
                `shouldBe` Right
                    "/engineer Base: main\n\
                    \Fuel: low\n\
                    \state init --notes /tmp/engineer-acme-widget-fix-a-3f2a1b4c/ --goal 'don'\\''t; stop'\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

        it "leaves Fuel out where none is given, so the agent asks the user" $
            fmap promptText (promptOf EngineerRole Nothing "go")
                `shouldBe` Right
                    "/engineer Base: main\n\
                    \state init --notes /tmp/engineer-acme-widget-fix-a-3f2a1b4c/ --goal go\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

        it
            "gives an architect its base, its Fuel and its brief, then the user's words as typed"
            $ fmap promptText (promptOf ArchitectRole (Just Max) "don't\nstop;")
                `shouldBe` Right
                    "/architect Base: main\n\
                    \Fuel: max\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7\n\
                    \The user's words:\n\
                    \don't\n\
                    \stop;\n\
                    \End of the user's words."

        it "is_never_read_as_a_take_over_whatever_the_goal" . hedgehog $ do
            role <- forAll (Gen.element [TenXRole, ArchitectRole])
            words' <-
                forAll (Gen.element ["resume the billing work", "resume", "resume 0a1b2c3d"])
            let typed = Text.drop 1 . Text.dropWhile (/= ' ') . promptText
            case typedOf . typed <$> promptOf role Nothing words' of
                Right (Just (Goal goal)) -> do
                    annotateShow goal
                    assert (words' `elem` Text.lines (verbatimText goal))
                other -> annotateShow other >> failure

        it
            "refuses a prompt one byte over the limit, counted in UTF-8, and takes one at it"
            $ do
                let around =
                        "/10x-engineer Base: main\nYour brief, to read before you plan: state artifact show 0a1b2c3d:7\nThe user's words:\n\nEnd of the user's words."
                    room = maxPromptBytes - Text.length around
                    -- A two-byte character, and one more where the room is odd.
                    full = Text.replicate (room `div` 2) "\233" <> Text.replicate (room `mod` 2) "a"
                void (promptOf TenXRole Nothing full) `shouldBe` Right ()
                void (promptOf TenXRole Nothing (full <> "a"))
                    `shouldBe` Left (PromptTooLong (maxPromptBytes + 1))

        it "never_ends_in_a_semicolon" . hedgehog $ do
            role <- forAll Gen.enumBounded
            words' <-
                forAll . Gen.text (Range.linear 0 20) $
                    Gen.choice [Gen.unicode, Gen.element ("; \n" :: String)]
            let prompt = promptOf role Nothing ("a" <> words' <> ";")
            fmap (Text.isSuffixOf ";" . promptText) prompt === Right False

    describe "itemPrompt" $ do
        it "gives an engineer the start's lines first, and a whole init line" $
            fmap
                promptText
                (itemPromptOf EngineerRole (Just Low) [issue 1, issue 2] secondStart)
                `shouldBe` Right
                    "/engineer Base: main\n\
                    \Commit what is here, then git pull --no-rebase origin fix/a. Never reset, rebase or force push.\n\
                    \You take over: an earlier agent ended before the PR was finished.\n\
                    \Fuel: low\n\
                    \Repository: acme/widget\n\
                    \state init --notes /tmp/engineer-acme-widget-fix-a-3f2a1b4c/ --goal 'Build the roadmap item log: https://github.com/acme/widget/issues/1 https://github.com/acme/widget/issues/2'\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

        it "gives a 10x its fixed Fuel, and the goal as no words of the user's" $
            fmap promptText (itemPromptOf TenXRole Nothing [issue 1] secondStart)
                `shouldBe` Right
                    "/10x-engineer Base: main\n\
                    \Commit what is here, then git pull --no-rebase origin fix/a. Never reset, rebase or force push.\n\
                    \You take over: an earlier agent ended before the PR was finished.\n\
                    \Fuel: max\n\
                    \Repository: acme/widget\n\
                    \Goal: Build the roadmap item log: https://github.com/acme/widget/issues/1\n\
                    \Your brief, to read before you plan: state artifact show 0a1b2c3d:7"

        it "names the item alone where it has no issue" $
            fmap
                (filter ("Goal: " `Text.isPrefixOf`) . Text.lines . promptText)
                (itemPromptOf TenXRole Nothing [] [])
                `shouldBe` Right ["Goal: Build the roadmap item log"]

        it "refuses a prompt one byte over the limit, and takes one at it" $ do
            let sized said = itemPromptOf EngineerRole Nothing [issue 1] [said]
                around = either (error . show) (Text.length . promptText) (sized "")
                room = maxPromptBytes - around
                -- A two-byte character, and one more where the room is odd.
                full = Text.replicate (room `div` 2) "\233" <> Text.replicate (room `mod` 2) "a"
            void (sized full) `shouldBe` Right ()
            void (sized (full <> "a")) `shouldBe` Left (PromptTooLong (maxPromptBytes + 1))

    describe "leadOf" $ do
        it "refuses a Fuel for the 10x engineer, whose Fuel is fixed" $
            leadOf TenXRole (Just Low) `shouldBe` Left Max

        it "takes any Fuel, or none, for the others" . hedgehog $ do
            role <- forAll (Gen.element [EngineerRole, ArchitectRole])
            fuel <- forAll (Gen.maybe Gen.enumBounded)
            assert (isRight (leadOf role fuel))

    describe "placeNew" $ do
        let place found at = placeNew here found at Nothing []
            leftover = placeNew here (StandingAt here) Occupied
        it "cuts a branch no one has at a free path" $
            place NoBranch Free `shouldBe` Right CutsBranch

        it "refuses a path something is at, or git records a worktree at" $
            map (place NoBranch) [Occupied, Recorded]
                `shouldBe` replicate 2 (Left PathTaken)

        it "refuses a branch that exists in no worktree" $
            map (place InNoWorktree) [Free, Occupied]
                `shouldBe` replicate 2 (Left BranchTaken)

        it
            "refuses a branch another worktree is on, standing, gone or the main checkout"
            $ [ place (at there) taken
              | at <- [StandingAt, GoneAt, InMainCheckout]
              , taken <- [Free, Occupied]
              ]
                `shouldBe` replicate 6 (Left (BranchHeld there))

        it "refuses its own worktree once the directory is gone" $
            place (GoneAt here) Recorded `shouldBe` Left (BranchHeld here)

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

    describe "leftoverAt" $
        it "goes on with one at the base's tip alone" $
            map
                (leftoverAt (Branch "epic/x") (Sha "a"))
                [Just (Sha "a"), Just (Sha "b"), Nothing]
                `shouldBe` [ Right ()
                           , Left (NotAtBase (Branch "epic/x"))
                           , Left (NotAtBase (Branch "epic/x"))
                           ]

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
                    (EventRef run 7)
                    (verbatim "fix it")
                )
                `shouldBe` Right
                    "/engineer Base: epic/x\n\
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
            parsePullRequest (object []) `shouldSatisfy` isLeft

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
        let onOne = notHeld (PrAddress (Repo "Acme" "api") 1) branch . map rootOf
            r1 = runId "r1"
            tenXRun = (rootOf (tenX [] [])).state.run
        it "refuses the PR of a run that is not over" $
            onOne [onRound "r1" one []] `shouldBe` Left (HeldByRun r1)

        it "names the root whose child run has the PR" $
            onOne [tenX [] [onRound "c1" one []]]
                `shouldBe` Left (HeldByRun tenXRun)

        it "refuses it for an unreadable child of a run that is not over" $
            onOne [tenX [] [Unread (runId "c1")]]
                `shouldBe` Left (MaybeHeldBy tenXRun (runId "c1"))

        it "passes over an unreadable child of a run in another repository" $ do
            let inWidget =
                    tenX
                        []
                        [ engineer "c1" [OfEngine (WorktreeMoved (absolutePath "/w") (Just repo))]
                        , Unread (runId "c2")
                        ]
            onOne [inWidget] `shouldBe` Right ()
            notHeld (PrAddress repo 1) branch [rootOf inWidget]
                `shouldBe` Left (MaybeHeldBy (rootOf inWidget).state.run (runId "c2"))

        it "refuses the head of an epic a run that is not over has open, and no other" $ do
            let building repo' name =
                    tenX
                        [ OfWorkgraph
                            (EpicMoved (fromJust (parseEpicName "x")) (Opens repo' (Branch name)))
                        ]
                        []
            onOne [building (Repo "acme" "api") "fix/a"]
                `shouldBe` Left (HeldByRun tenXRun)
            onOne [building repo "fix/a"] `shouldBe` Right ()
            onOne [building (Repo "acme" "api") "fix/b"] `shouldBe` Right ()

        it "takes it once its runs finished or stopped, or are on another PR" $ do
            onOne [onRound "r1" one finished, onRound "r2" one [stopped], engineer "r3" []]
                `shouldBe` Right ()
            notHeld (PrAddress (Repo "acme" "api") 2) branch [rootOf (onRound "r1" one [])]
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
            , ("refuses a head that is nowhere", Free, NoBranch, Left HeadMissing)
            , ("refuses a taken path", Occupied, InNoWorktree, Left PlaceTaken)
            , ("refuses a path recorded for another", Recorded, InNoWorktree, Left PlaceTaken)
            ,
                ( "keeps a gone one while the path is another's"
                , Recorded
                , GoneAt there
                , Left PlaceTaken
                )
            ]
        $ \(name, at, found, placed) -> it name $ placeRound here at found Nothing `shouldBe` placed

    describe "placeRound beside an active run" $
        it "refuses the standing worktree the run works in" $
            placeRound here Free (StandingAt there) (Just run)
                `shouldBe` Left (HeldByRun run)

    describe "revivable" $ do
        let revives root = revivable (runId "chief") root.state root.logged
            r1 = runId "r1"
            unbound = rootOf (engineer "r1" [])
            inSession by from = rootOf . led r1 from . map (SessionId by,)
        it "refuses the caller's own run" $
            revivable r1 unbound.state unbound.logged `shouldBe` Left IsCallers

        it "refuses a run whose log names no session" $
            revives unbound `shouldBe` Left LedByNone

        it "takes the session that started a run no session bound" $ do
            let started = (\line -> line {Envelope.session = Just (SessionId "s7")}) <$> unbound.logged
            revivable (runId "chief") unbound.state started
                `shouldBe` Right
                    (Revival Engineer (SessionId "s7") [] FromActive (start.worktree, start.repo))

        it "names the successors launched since the latest bind alone" $ do
            let bind = sessionBy (ByInit Nothing)
                bound = inSession "b" start [successor 1, bind, successor 2]
            revives bound
                `shouldBe` Right
                    ( Revival
                        Engineer
                        (SessionId "b")
                        [tmuxOf 2]
                        FromActive
                        (start.worktree, start.repo)
                    )

        it
            "still holds for a run left alone, not for one led, placed or closed anew since"
            $ do
                let after = rootOf . led r1 start
                    since line =
                        revives (after []) >>= \revival ->
                            let root = after [line]
                             in unchangedSince (runId "chief") revival root.state root.logged
                map
                    since
                    [ (SessionId "chief", SelfResumed SelfResume.Revived)
                    , (SessionId "b", sessionBy (ByInit Nothing))
                    , (leadSession, OfEngine (WorktreeMoved (absolutePath "/w") Nothing))
                    , (SessionId "chief", closedByChief "gone")
                    ]
                    `shouldBe` [ Right ()
                               , Left ChangedMeanwhile
                               , Left ChangedMeanwhile
                               , Left ChangedMeanwhile
                               ]

        it "close_then_reopen_gives_back_the_same_pending_questions" . hedgehog $ do
            answers <- forAll (Gen.list (Range.linear 0 6) Gen.bool)
            why <- forAll (Gen.text (Range.linear 0 20) Gen.unicode)
            -- The start and the bind come first, so question n is logged as seq n.
            let qids = map (QId r1) (zipWith const [2 ..] answers)
                asks = [asksWhich qid Scope Itself | qid <- qids]
                answered = [answeredHere qid (Chose "A") TheUser | (qid, True) <- zip qids answers]
                live = asks <> [OfQuestion (Forwarded qid TheUser) | qid <- qids] <> answered
                closed = live <> [closedByChief why]
                ledBy = inSession "a" start
                pendingOf root = root.state.pending
            cover 20 "some still pending" (any not answers)
            length (pendingOf (ledBy live)) === length (filter not answers)
            fmap (.from) (revives (ledBy live)) === Right FromActive
            fmap (.from) (revives (ledBy closed)) === Right FromClosed
            let reopened = ledBy (closed <> [OfEngine (Reopened "chief revived it")])
            pendingOf reopened === pendingOf (ledBy live)
            revives reopened === revives (ledBy live)

        it "refuses a child chief closed, naming its root" $
            revives
                ( rootOf $
                    led r1 start {Event.principal = byParent} [(leadSession, closedByChief "gone")]
                )
                `shouldBe` Left (IsChildOf (runId "p1"))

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
                    latest = maybe leadSession (SessionId . snd) (unsnoc binds)
                case (child, ending) of
                    (False, Nothing) -> fmap (.leader) (revives root) === Right latest
                    (True, _) -> revives root === Left (IsChildOf (runId "p1"))
                    (False, Just _) -> assert (isLeft (revives root))

    describe "reviveRepo" $ do
        it "takes the run's repository, whatever its case" $
            reviveRepo (Just repo) (Repo "Acme" "Widget") `shouldBe` Right ()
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
            , ("refuses a branch that is nowhere", NoBranch, Left (BranchLost branch))
            ]
        $ \(name, found, dropped) -> it name $ dropsHolder branch found `shouldBe` dropped

run :: RunId
run = runId "0a1b2c3d"

closedByChief :: Text -> Event
closedByChief = OfEngine . Stopped . Stop ClosedByChief

-- | The launch of a run's successor, as its relay logs it.
successor :: Natural -> Event
successor n =
    SelfResumed . SuccessorLaunched $
        SelfResume.Launch (Successor (titled "fix it") (tmuxOf n) (titled "linux")) n

tmuxOf :: Natural -> NonBlank
tmuxOf = fromJust . parseNonBlank . ("relay-" <>) . tshow

byParent :: Principal
byParent = ByRole (Parent (runId "p1") Direct) OwnPr ChildConfirms

starting :: Case -> Starting
starting kind =
    Starting
        { session
        , title = fromJust (parseTitle "fix it")
        , worktree = here
        , prompt = revivePrompt Engineer run
        , dead = [SessionId "s7"]
        , item = Just (ItemKey (Digest "ab00000000000000"))
        , kind
        }

promptOf :: Role -> Maybe Fuel -> Text -> Either PromptTooLong Prompt
promptOf role fuel words' =
    newPrompt
        session
        repo
        (Branch "main")
        branch
        (either (error . show) id (leadOf role fuel))
        (EventRef run 7)
        (verbatim words')

itemPromptOf ::
    Role -> Maybe Fuel -> [Url] -> [Text] -> Either PromptTooLong Prompt
itemPromptOf role fuel =
    itemPrompt
        session
        repo
        (Branch "main")
        branch
        (either (error . show) id (leadOf role fuel))
        (EventRef run 7)
        (itemId "log")

-- | What a start says of an item started before, in short.
secondStart :: [Text]
secondStart =
    [ "Commit what is here, then git pull --no-rebase origin fix/a. Never reset, rebase or force push."
    , "You take over: an earlier agent ended before the PR was finished."
    ]

issue :: Natural -> Url
issue number = Url ("https://github.com/acme/widget/issues/" <> tshow number)

launchedBy :: Text -> OwnRun -> Launched
launchedBy by =
    Launched
        AgentLaunch
            { repo
            , worktree = here
            , branch
            , title = titled "fix it"
            , session = SessionId by
            }

session :: SessionId
session = SessionId "3f2a1b4c-0000-4000-8000-000000000000"

repo :: Repo
repo = Repo "acme" "widget"

branch :: Branch
branch = Branch "fix/a"

here, there :: AbsPath
here = absolutePath "/work/.claude/worktrees/chief-fix-a"
there = absolutePath "/elsewhere"
