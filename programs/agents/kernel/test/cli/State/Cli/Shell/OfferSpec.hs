{- | Every command a wake prints is one the kernel takes: each goes through the
argument parser and its gate, over the doubles, as chief would type it.
-}
module State.Cli.Shell.OfferSpec (spec) where

import Control.Monad (when, (<=<))
import Data.Aeson (Value (Null), object, (.=))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (addUTCTime)
import Data.Traversable (for)
import Doubles.GitHubPulls (GitHub (..))
import Effects.Sessions (SessionState (Dead, Idle))
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld hiding (acts)
import State.Cli.Shell.World
import State.Cli.Shell.World qualified as World (World (..))
import State.Protocol.ChiefArchive (prStateQuery)
import State.Protocol.ChiefStart (prQuery)
import State.Protocol.LineageGen (live)
import State.Protocol.LiveSessions (Activity (..), Listing (Partial))
import State.Protocol.Pull
import State.Protocol.PullGen (
    agent,
    approvable,
    approvedSha,
    approver,
    blocked,
    check,
    pull,
    says,
 )
import State.Run.Event (SessionId (..))
import State.Step.Artifact (Branch (..), Sha (..), parsePrAddress)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the commands a wake prints"
    $ it
        "are each taken by the kernel, whoever started the agent and however it stands"
    $ do
        ran <- concat <$> traverse offered scenes

        [(scene, argv, err) | (scene, argv, code, err) <- ran, code /= 0] `shouldBe` []
        -- None was left out, so the line above says something of each.
        Set.fromList
            [verb | (_, argv, _, _) <- ran, verb <- verbs, verb `isPrefixOf` argv]
            `shouldBe` Set.fromList verbs

-- | Each command a wake can print, by its first words.
verbs :: [[Text]]
verbs =
    map
        ("chief" :)
        [ ["answer"]
        , ["tell"]
        , ["seen"]
        , ["merge"]
        , ["archive"]
        , ["start", "revive"]
        , ["start", "round"]
        , ["sessions", "last-text"]
        ]

data Scene = Scene
    { launched :: Bool
    , sessions :: Seen
    , standing :: Standing
    , cause :: Cause
    }
    deriving stock (Eq, Show)

data Seen = Alive | Gone | Unlisted
    deriving stock (Bounded, Enum, Eq, Show)

data Standing = GoesOn | Finished | StoppedShort
    deriving stock (Bounded, Enum, Eq, Show)

data Cause
    = AsksPick
    | AsksConfirm
    | ConfirmsPlan
    | AsksInText
    | AtADialog
    | TurnedQuiet
    | ArchitectQuiet
    | HoldsPr PrNow
    | MainIsRed
    deriving stock (Eq, Show)

data PrNow = IsApproved | HasConflict | IsBehind | HasWords | ChecksHang | IsMerged
    deriving stock (Bounded, Enum, Eq, Show)

scenes :: [Scene]
scenes =
    [ Scene {launched, sessions, standing, cause}
    | launched <- [False, True]
    , sessions <- [minBound ..]
    , standing <- [minBound ..]
    , cause <-
        [ AsksPick
        , AsksConfirm
        , ConfirmsPlan
        , AsksInText
        , AtADialog
        , TurnedQuiet
        , ArchitectQuiet
        , MainIsRed
        ]
            <> map HoldsPr [minBound ..]
    , -- A run that asks does not finish, and an architect has no way out of its flow.
    standing /= Finished
        || cause `notElem` [AsksPick, AsksConfirm, ConfirmsPlan, ArchitectQuiet]
    , {- Which agent broke main is chief's to find: a tell to one that is gone names
      its fix. A text and a dialog show only while their session runs.
      -}
    sessions /= Gone || cause `notElem` [MainIsRed, AsksInText, AtADialog]
    ]

-- | Each command the first wake of the scene prints, run in a copy of its world.
offered :: Scene -> IO [(Scene, [Text], Int, [Text])]
offered scene = do
    world <- newWorld
    (run', brief) <- set world scene
    woken <- ranFor 300 world (Shell.main ["chief", "watch"])
    printed <- readIORef world
    for (concatMap (commandsIn run' brief) woken.out) $ \argv -> do
        ran <- newIORef printed >>= (`state` throughWrapper argv)
        pure (scene, argv, ran.code, ran.err)

{- | What the kernel is asked for this command: the wrapper runs @sessions@ itself,
for the agent's session here, once the kernel says that the caller is chief.
-}
throughWrapper :: [Text] -> [Text]
throughWrapper = \case
    ["chief", "sessions", "last-text", "s2"] -> ["chief", "check"]
    argv -> argv

{- | The commands of a wake's line, as chief fills them in: a round's other flags
as its help lists them.
-}
commandsIn :: Text -> Text -> Text -> [[Text]]
commandsIn run' brief line
    | any (`Text.isPrefixOf` line) ["item ", "  "]
    , not ("  last text: " `Text.isPrefixOf` line) =
        []
    | otherwise =
        [ withFlags (typed (Text.strip (upToEnd (filled ("chief " <> rest)))))
        | rest <- drop 1 (Text.splitOn "chief " (Text.takeWhile (/= '(') line))
        ]
  where
    filled =
        Text.replace "<run>" run'
            . Text.replace "<text>" "go on"
            . Text.replace "<option>" "A"
            . Text.replace "<line>" "sqlite"
    upToEnd = Text.takeWhile (/= ',')
    -- What stands in single quotes is one word.
    typed text =
        concat
            [ if quoted then [part] else Text.words part
            | (quoted, part) <- zip (cycle [False, True]) (Text.splitOn "'" text)
            ]
    withFlags argv
        | ["start", "round"] `isInfixOf` argv =
            argv
                <> ["--repo", "/work", "--title", "fix it", "--brief", brief, "--goal", "fix it"]
        | otherwise = argv

-- | The scene, chief's calls next. The run of the agent, and the brief of a round.
set :: IORef World -> Scene -> IO (Text, Text)
set world scene = do
    withOrigin world "https://github.com/o/r"
    _ <- chiefOf world
    does
        [["record", "instructed", kind, "use sqlite"] | kind <- ["rule", "permission"]]
    putFile world "/work/brief.md" "the brief\n"
    stored <-
        succeeded
            =<< state world ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    brief <- case Text.words (Text.unlines stored) of
        "artifact" : one : _ -> pure one
        _ -> fail ("no artifact line: " <> show stored)
    exported world "STATE_SESSION" "s2"
    addWorktree world "/other"
    atWorktree world "/other"
    run' <- startedIn world (["--notes", Text.pack otherNotes] <> flow)
    takenOverBy world "s2" Null run'
    asked <- acts
    case scene.standing of
        GoesOn -> pure ()
        Finished -> does [["override", "gaps", "it", "ends", "here"], ["record", "gaps.done"]]
        StoppedShort -> does [["stop", "failed", "no", "access"]]
    atWorktree world "/work"
    sessionExported world
    when scene.launched (launchedS2 world)
    for_ asked $ \qid ->
        reportedBy
            world
            "second-opinion"
            "o1"
            ("Question " <> qid <> ": which store?\nJudge it alone.\n")
            ("READY " <> qid <> " A\n")
    exported world "STATE_APPROVER_FILE" approverFile
    putFile world approverFile "ana\n"
    modifyIORef' world $ \w ->
        w
            { World.sessions =
                [(SessionId "s2", if scene.sessions == Gone then Dead else Idle)]
            , github = hubNow (addUTCTime 60 w.clock) w.github
            , graphql = [(prStateQuery pr, prReply), (prQuery pr, prReply)]
            , originBranches = w.originBranches <> [Branch "fix/a"]
            }
    besideChief world [live "s2" activity | scene.sessions /= Gone]
    when (scene.sessions == Unlisted) $
        modifyIORef' world (\w -> w {live = Partial "a file is broken" []})
    later world wait
    pure (run', brief)
  where
    does calls = for_ calls (succeeded <=< state world)
    flow = case scene.cause of
        ArchitectQuiet -> ["--flow", "architect"]
        _ -> []
    asks kind = pure <$> askedQId world ["--kind", kind, "--to", "user", "which", "store?"]
    acts = case scene.cause of
        AsksPick -> asks "Pick"
        AsksConfirm -> asks "Confirm"
        ConfirmsPlan -> do
            putFile world "/other/plan.md" "the plan"
            does
                [ ["override", "plan", "it", "starts", "here"]
                , ["record", "plan.done", "/other/plan.md"]
                , ["override", "confirm", "it", "asks", "here"]
                ]
            asks "Confirm"
        HoldsPr _ -> [] <$ readied world
        MainIsRed -> [] <$ readied world
        _ -> [] <$ does [["record", "fuel.set", "max"] | null flow]
    activity = case scene.cause of
        AsksInText -> Asking "Ok?"
        AtADialog -> AtDialog "permission"
        _ -> Resting
    wait = case scene.cause of
        TurnedQuiet -> 7 * 3600
        ArchitectQuiet -> 7 * 3600
        -- Past what a lost session and a slow check take to count.
        _ -> 4000
    hubNow since hub = case scene.cause of
        MainIsRed -> held {facts = hub.facts {mainChecks = [check "ci-ok" Failed]}}
        HoldsPr IsMerged -> held {pulls = Map.singleton 1 (pull (MergedAt since))}
        HoldsPr HasConflict -> onOpen (\o -> o {mergeability = Conflicted}) held
        HoldsPr IsBehind -> onOpen (\o -> o {mergeability = Barred BehindMain}) held
        HoldsPr HasWords -> onOpen (\o -> o {said = [says approver 200]}) held
        HoldsPr ChecksHang ->
            onOpen
                (\o -> (blocked [check "ci-ok" Unfinished] o) {pushes = [(agent, since)]})
                held
        _ -> held
      where
        held =
            onHead approvedSha hub {pulls = Map.singleton 1 (pull (UpForMerge approvable))}
    pr = fromJust (parsePrAddress prUrl)
    prReply =
        object
            [ "data"
                .= object ["repository" .= object ["pullRequest" .= object shown]]
            ]
    Sha head' = approvedSha
    shown =
        [ "state"
            .= (if scene.cause == HoldsPr IsMerged then "MERGED" else "OPEN" :: Text)
        , "headRefOid" .= head'
        , "headRefName" .= ("fix/a" :: Text)
        , "baseRefName" .= ("main" :: Text)
        , "headRepository" .= object ["nameWithOwner" .= ("o/r" :: Text)]
        ]
