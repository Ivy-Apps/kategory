{- | Every command a wake prints is one the kernel takes: each goes through the
argument parser and its gate, over the doubles, as chief would type it.
-}
module App.Shell.OfferSpec (spec) where

import App.Shell qualified as Shell
import App.Testlib.ChiefWorld hiding (acts)
import App.Testlib.World
import App.Testlib.World qualified as World (World (..))
import Control.Monad (replicateM_, when)
import Data.Aeson (Value (Null), object, (.=))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (find, for_, traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Data.Traversable (for)
import Processes.Chief.Effects.Sessions (SessionState (Dead, Idle))
import Processes.Chief.Logic.ChiefArchive (prStateQuery)
import Processes.Chief.Logic.ChiefStart (prQuery)
import Processes.Chief.Logic.LiveSessions (Activity (..), Listing (Partial))
import Processes.Chief.Logic.LiveSessions qualified as LiveSessions (
    LiveSession (..),
 )
import Processes.Chief.Logic.Pull
import Processes.Chief.Testlib.GithubPulls (GitHub (..))
import Processes.Chief.Testlib.LineageGen (live)
import Processes.Chief.Testlib.PullGen (
    agent,
    approvable,
    approvedSha,
    approver,
    blocked,
    check,
    pull,
    says,
 )
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (Branch (..), Sha (..), parsePrAddress)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Golden (golden)
import Test.Hspec (Spec, beforeAll, describe, it, shouldBe)

spec :: Spec
spec = describe "a wake of each scene"
    . beforeAll (traverse (\s -> (s,) <$> offered s) scenes)
    $ do
        it "prints something, but where nothing is chief's to do" $ \woken ->
            [scene | (scene, []) <- woken] `shouldBe` filter isCalm scenes

        it "says what it is about, and offers these commands" $ \woken ->
            golden "inbox/offers.txt" (Text.unlines (map (uncurry sceneText) woken))

        it "prints only commands the kernel and its wrapper take, and each one there is" $ \woken -> do
            let ran =
                    [ (scene, offer) | (scene, lines') <- woken, line <- lines', offer <- line.offers
                    ]

            [refused' | refused'@(_, offer) <- ran, offer.code /= 0] `shouldBe` []
            -- None was left out, so the line above says something of each.
            Set.fromList [verb | (_, offer) <- ran, Just verb <- [verbOf offer.argv]]
                `shouldBe` Set.fromList verbs

-- | Whether nothing in the scene is chief's to do.
isCalm :: Scene -> Bool
isCalm scene = case (scene.standing, scene.cause) of
    (_, MainIsRed) -> False
    -- That it stopped shows once nobody may be at work in its session.
    (StoppedShort, HoldsPr IsMerged) -> scene.sessions `elem` [Busy, Unlisted]
    (StoppedShort, HoldsPr _) -> False
    -- The other agent still asks.
    (StoppedShort, SharesCode) -> False
    (StoppedShort, _) -> scene.sessions `elem` [Busy, Unlisted]
    -- It is merged once its run is over.
    (GoesOn, HoldsPr IsApproved) -> scene.sessions /= Gone
    (Finished, HoldsPr IsMerged) -> scene.sessions /= Alive
    (GoesOn, HoldsPr IsMerged) -> scene.sessions == Unlisted
    (_, HoldsPr _) -> False
    -- Its question shows once its session rests.
    (Finished, Parks) -> scene.sessions `elem` [Busy, Unlisted]
    (Finished, _) -> scene.sessions /= Alive
    -- Only its session tells of the rest.
    (GoesOn, cause) ->
        scene.sessions == Unlisted
            && cause `elem` [AsksInText, AtADialog, TurnedQuiet, ArchitectQuiet]

-- | A first line of an item: what it is, and the commands it holds.
data Line = Line {heading :: Text, offers :: [Offer]}

-- | A command as chief types it, and how it went in a copy of the scene's world.
data Offer = Offer {argv :: [Text], code :: Int, err :: [Text]}
    deriving stock (Eq, Show)

sceneText :: Scene -> [Line] -> Text
sceneText scene lines' =
    Text.unwords
        [ tshow scene.starter
        , tshow scene.sessions
        , tshow scene.standing
        , tshow scene.cause <> ":"
        ]
        <> foldMap (\line -> "\n  " <> line.heading <> ": " <> offersText line) lines'
  where
    offersText line = Text.intercalate ", " . nubOrd . map (verbText . (.argv)) $ line.offers
    verbText = maybe "?" (Text.unwords . drop 1) . verbOf

verbOf :: [Text] -> Maybe [Text]
verbOf argv = find (`isPrefixOf` argv) verbs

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
    { starter :: Starter
    , sessions :: Seen
    , standing :: Standing
    , cause :: Cause
    }
    deriving stock (Eq, Show)

-- | Who started the agent.
data Starter = TheUser | ThisChief | OtherChief
    deriving stock (Eq, Show)

-- | How the agent's session shows.
data Seen
    = Alive
    | Busy
    | -- | A @/clear@ gave it a new session, which bound nothing.
      Cleared
    | Gone
    | -- | It runs, but the list of the sessions is not whole and lacks it.
      Unlisted
    | -- | The same, and for longer than chief waits to say so.
      LongUnlisted
    deriving stock (Eq, Show)

data Standing = GoesOn | Finished | StoppedShort
    deriving stock (Bounded, Enum, Eq, Show)

data Cause
    = AsksPick
    | -- | An agent in another repository asks a question of the same code.
      SharesCode
    | -- | It asks, and its run goes on without the answer.
      Parks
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
    [ Scene {starter, sessions, standing, cause}
    | (starter, sessions, causes) <-
        [ (starter, sessions, everyCause)
        | starter <- [TheUser, ThisChief]
        , sessions <- [Alive, Gone, Unlisted]
        ]
            <> [ (ThisChief, Busy, someCauses)
               , (ThisChief, Cleared, someCauses)
               , (OtherChief, Alive, someCauses)
               , (OtherChief, Gone, someCauses)
               , (ThisChief, LongUnlisted, [HoldsPr HasConflict])
               ]
    , cause <- causes
    , standing <- [minBound ..]
    , mayBe standing cause
    , {- Which agent broke main is chief's to find: a tell to one that is gone names
      its fix. A text and a dialog show only while their session runs, and rests.
      -}
    sessions `notElem` [Gone, Busy]
        || cause `notElem` [MainIsRed, AsksInText, AtADialog]
    ]
  where
    everyCause =
        [ AsksPick
        , SharesCode
        , Parks
        , AsksConfirm
        , ConfirmsPlan
        , AsksInText
        , AtADialog
        , TurnedQuiet
        , ArchitectQuiet
        , MainIsRed
        ]
            <> map HoldsPr [minBound ..]
    someCauses =
        [AsksPick, Parks, AsksInText, TurnedQuiet, ArchitectQuiet, HoldsPr HasConflict]
    -- A run that waits for an answer does not finish, and an architect has no way out of its flow.
    mayBe standing cause =
        standing /= Finished
            || cause
                `notElem` [AsksPick, SharesCode, AsksConfirm, ConfirmsPlan, ArchitectQuiet]

-- | What the first wake of the scene prints, each command run in a copy of its world.
offered :: Scene -> IO [Line]
offered scene = do
    world <- newWorld
    (run', brief) <- set world scene
    woken <- ranFor wait world (Shell.main ["chief", "watch"])
    printed <- readIORef world
    for (items woken.out) $ \(heading, about) ->
        Line heading
            <$> traverse
                (typedIn printed scene.sessions)
                (foldMap (commandsIn run' brief) about)
  where
    -- Its change comes late, and a watch of the others ends before it says the list is not whole.
    wait = if scene.sessions == LongUnlisted then 900 else 300
    -- Each line that says what an item is, with it and those below it.
    items = \case
        [] -> []
        line : rest -> case headings [line] of
            [] -> items rest
            heading : _ ->
                let (below, others) = span (null . headings . pure) rest
                 in (heading, line : below) : items others

-- | The command run in a copy of this world, unless the wrapper refuses it.
typedIn :: World -> Seen -> [Text] -> IO Offer
typedIn printed sessions argv
    | refusedByWrapper sessions argv =
        pure Offer {argv, code = 2, err = ["the wrapper refuses it"]}
    | otherwise = do
        world <- newIORef printed
        ran <- state world (throughWrapper argv)
        pure Offer {argv, code = ran.code, err = ran.err}

-- | It ends no session at work, and starts none for a run whose own may live.
refusedByWrapper :: Seen -> [Text] -> Bool
refusedByWrapper sessions argv = case drop 1 argv of
    "archive" : _ -> sessions == Busy
    "start" : "revive" : _ -> sessions /= Gone
    _ -> False

{- | What the kernel is asked for this command: the wrapper runs @sessions@ itself,
for the agent's session here, once the kernel says that the caller is chief.
-}
throughWrapper :: [Text] -> [Text]
throughWrapper = \case
    ["chief", "sessions", "last-text", session] | session `elem` ["s2", "s3"] -> ["chief", "check"]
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
        [ withFlags . typed . Text.strip . upToEnd . filled $ "chief " <> rest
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
    brief <- instructedChief world
    twins <-
        if scene.cause == SharesCode
            then snd <$> agentOf world "s3" "/twin" [] (asks world "Pick")
            else pure []
    let twinned = not (null twins)
    withOrigin world "https://github.com/o/r"
    (run', asked) <-
        agentOf world "s2" "/other" (flowOf scene.cause) (comesTo world scene.cause)
    standsSo world scene
    when (scene.sessions == Cleared) $
        clearedTo world "s3"
    atWorktree world "/work"
    sessionExported world
    startedBy world twinned scene.starter
    for_ (zip ["o1", "o2"] (asked <> twins)) (uncurry (judged world))
    approverSet world
    showsPr world scene
    listsSessions world twinned scene
    later world (quietFor scene.cause)
    when (scene.sessions == LongUnlisted) $
        lostForLong world
    pure (run', brief)

-- | Chief, instructed in a run on o/rust; the id of the brief it stored.
instructedChief :: IORef World -> IO Text
instructedChief world = do
    withOrigin world "https://github.com/o/rust"
    _ <- chiefOf world
    does
        world
        [["record", "instructed", kind, "use sqlite"] | kind <- ["rule", "permission"]]
    putFile world "/work/brief.md" "the brief\n"
    stored <-
        called world ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    case Text.words (Text.unlines stored) of
        "artifact" : one : _ -> pure one
        _ -> fail ("no artifact line: " <> show stored)

-- | An agent of this session at this worktree, what it does last, and its run.
agentOf :: IORef World -> Text -> FilePath -> [Text] -> IO a -> IO (Text, a)
agentOf world session top flags lastly = do
    addWorktree world top
    atWorktree world top
    exported world "STATE_SESSION" (Text.unpack session)
    started <- startedIn world (["--notes", Text.pack top <> "-notes"] <> flags)
    takenOverBy world session Null started
    (started,) <$> lastly

flowOf :: Cause -> [Text]
flowOf = \case
    ArchitectQuiet -> ["--flow", "architect"]
    AsksPick -> []
    SharesCode -> []
    Parks -> []
    AsksConfirm -> []
    ConfirmsPlan -> []
    AsksInText -> []
    AtADialog -> []
    TurnedQuiet -> []
    HoldsPr _ -> []
    MainIsRed -> []

-- | The agent's run comes to this cause. The questions it waits on the user for.
comesTo :: IORef World -> Cause -> IO [Text]
comesTo world cause = case cause of
    AsksPick -> asks world "Pick"
    SharesCode -> asks world "Pick"
    Parks -> do
        does world [["record", "fuel.set", "max"]]
        qids <- asks world "Pick"
        [] <$ does world [["answer", qid, "--park", "it", "can", "wait"] | qid <- qids]
    AsksConfirm -> asks world "Confirm"
    ConfirmsPlan -> do
        putFile world "/other/plan.md" "the plan"
        does
            world
            [ ["override", "plan", "it", "starts", "here"]
            , ["record", "plan.done", "/other/plan.md"]
            , ["override", "confirm", "it", "asks", "here"]
            ]
        asks world "Confirm"
    HoldsPr _ -> [] <$ readied world
    MainIsRed -> [] <$ readied world
    AsksInText -> atMax
    AtADialog -> atMax
    TurnedQuiet -> atMax
    ArchitectQuiet -> pure []
  where
    atMax = [] <$ does world [["record", "fuel.set", "max"]]

asks :: IORef World -> Text -> IO [Text]
asks world kind = pure <$> askedQId world ["--kind", kind, "--to", "user", "which", "store?"]

-- | The agent's run goes on, finishes or stops short.
standsSo :: IORef World -> Scene -> IO ()
standsSo world scene = case scene.standing of
    -- Its turn ended, as claude-wake logs it: the gate archives none in its turn.
    GoesOn ->
        when
            (scene.cause == ArchitectQuiet && scene.sessions /= Busy)
            (does world [["wake", "arm"]])
    Finished ->
        does world [["override", "gaps", "it", "ends", "here"], ["record", "gaps.done"]]
    StoppedShort -> does world [["stop", "failed", "no", "access"]]

-- | The launch as its starter logs it, and that of the twin, if there is one, by this chief.
startedBy :: IORef World -> Bool -> Starter -> IO ()
startedBy world twinned = \case
    TheUser -> pure ()
    ThisChief -> launchedS2 world *> when twinned (launchedSession "s3" world)
    OtherChief -> do
        addWorktree world "/chief2"
        atWorktree world "/chief2"
        exported world "STATE_SESSION" "s8"
        other <- startedIn world ["--flow", "fleet", "--notes", "/chief2-notes"]
        takenOverBy world "s8" Null other
        launchedS2 world
        atWorktree world "/work"
        sessionExported world

-- | This second opinion agrees with option A on the question.
judged :: IORef World -> Text -> Text -> IO ()
judged world judge qid =
    reportedBy
        world
        "second-opinion"
        judge
        ("Question " <> qid <> ": which store?\nJudge it alone.\n")
        ("READY " <> qid <> " A\n")

-- | Which sessions still run, and the agent's PR on GitHub.
showsPr :: IORef World -> Scene -> IO ()
showsPr world scene = modifyIORef' world $ \w ->
    w
        { World.sessions =
            [ (SessionId "s2", if scene.sessions `elem` [Gone, Cleared] then Dead else Idle)
            , (SessionId "s3", Idle)
            ]
        , github = hubNow scene.cause (addUTCTime 60 w.clock) w.github
        , graphql = [(prStateQuery pr, reply), (prQuery pr, reply)]
        , originBranches = w.originBranches <> [Branch "fix/a"]
        }
  where
    pr = fromJust (parsePrAddress prUrl)
    reply = prReply scene.cause

-- | GitHub with the agent's PR as the cause has it, since this time.
hubNow :: Cause -> UTCTime -> GitHub -> GitHub
hubNow cause since hub = case cause of
    MainIsRed -> held {facts = hub.facts {mainChecks = [check "ci-ok" Failed]}}
    HoldsPr IsMerged -> held {pulls = Map.singleton 1 (pull (MergedAt since))}
    HoldsPr HasConflict -> onOpen (\o -> o {mergeability = Conflicted}) held
    HoldsPr IsBehind -> onOpen (\o -> o {mergeability = Barred BehindMain}) held
    HoldsPr HasWords -> onOpen (\o -> o {said = [says approver 200]}) held
    HoldsPr ChecksHang ->
        onOpen
            (\o -> (blocked [check "ci-ok" Unfinished] o) {pushes = [(agent, since)]})
            held
    HoldsPr IsApproved -> held
    AsksPick -> held
    SharesCode -> held
    Parks -> held
    AsksConfirm -> held
    ConfirmsPlan -> held
    AsksInText -> held
    AtADialog -> held
    TurnedQuiet -> held
    ArchitectQuiet -> held
  where
    held =
        onHead approvedSha hub {pulls = Map.singleton 1 (pull (UpForMerge approvable))}

-- | GitHub's reply to a query of the agent's PR.
prReply :: Cause -> Value
prReply cause =
    object
        [ "data"
            .= object ["repository" .= object ["pullRequest" .= object shown]]
        ]
  where
    Sha head' = approvedSha
    shown =
        [ "state" .= (if cause == HoldsPr IsMerged then "MERGED" else "OPEN" :: Text)
        , "headRefOid" .= head'
        , "headRefName" .= ("fix/a" :: Text)
        , "baseRefName" .= ("main" :: Text)
        , "headRepository" .= object ["nameWithOwner" .= ("o/r" :: Text)]
        ]

-- | The list of the sessions, the twin's in it if there is one.
listsSessions :: IORef World -> Bool -> Scene -> IO ()
listsSessions world twinned scene = do
    began <- clockOf world
    besideChief world $
        [(live one activity) {LiveSessions.since = Just began} | Just one <- [listed]]
            <> [live "s3" Resting | twinned]
    when (scene.sessions `elem` [Unlisted, LongUnlisted]) $
        modifyIORef' world (\w -> w {live = Partial "a file is broken" []})
  where
    listed = case scene.sessions of
        Gone -> Nothing
        Cleared -> Just "s3"
        Alive -> Just "s2"
        Busy -> Just "s2"
        Unlisted -> Just "s2"
        LongUnlisted -> Just "s2"
    activity = case (scene.sessions, scene.cause) of
        (Busy, _) -> Working "busy"
        (_, AsksInText) -> Asking "Ok?"
        (_, AtADialog) -> AtDialog "permission"
        _ -> Resting

-- | How long the scene stands before chief's first wake.
quietFor :: Cause -> NominalDiffTime
quietFor = \case
    TurnedQuiet -> 7 * 3600
    ArchitectQuiet -> 7 * 3600
    AsksPick -> toCount
    SharesCode -> toCount
    Parks -> toCount
    AsksConfirm -> toCount
    ConfirmsPlan -> toCount
    AsksInText -> toCount
    AtADialog -> toCount
    HoldsPr _ -> toCount
    MainIsRed -> toCount
  where
    -- Past what a lost session and a slow check take to count.
    toCount = 4000

-- | Chief hears all else there is while the session is missing, and the scene's change comes late.
lostForLong :: IORef World -> IO ()
lostForLong world = do
    hub <- (.github) <$> readIORef world
    change world (onPull (UpForMerge approvable))
    -- That it is approved, then that the sessions cannot all be read.
    replicateM_ 2 (ranFor 600 world (Shell.main ["chief", "watch"]) *> sawAll world)
    plan world [(400, const hub)]

-- | These calls in order, each of which must succeed.
does :: IORef World -> [[Text]] -> IO ()
does = traverse_ . succeeds
