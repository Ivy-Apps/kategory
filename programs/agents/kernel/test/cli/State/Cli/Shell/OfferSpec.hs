{- | Every command a wake prints is one the kernel takes: each goes through the
argument parser and its gate, over the doubles, as chief would type it.
-}
module State.Cli.Shell.OfferSpec (spec) where

import Control.Monad (replicateM_, when, (<=<))
import Data.Aeson (Value (Null), object, (.=))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (find, for_)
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
import State.Golden (golden)
import State.Protocol.ChiefArchive (prStateQuery)
import State.Protocol.ChiefStart (prQuery)
import State.Protocol.LineageGen (live)
import State.Protocol.LiveSessions (Activity (..), Listing (Partial))
import State.Protocol.LiveSessions qualified as LiveSessions (LiveSession (..))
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
import State.Show (tshow)
import State.Step.Artifact (Branch (..), Sha (..), parsePrAddress)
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
    offersText line =
        Text.intercalate
            ", "
            (nubOrd (maybe "?" (Text.unwords . drop 1) . verbOf . (.argv) <$> line.offers))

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
    for (items woken.out) $ \(heading, about) -> do
        offers <- for (concatMap (commandsIn run' brief) about) $ \argv ->
            if refusedByWrapper scene.sessions argv
                then pure Offer {argv, code = 2, err = ["the wrapper refuses it"]}
                else do
                    ran <- newIORef printed >>= (`state` throughWrapper argv)
                    pure Offer {argv, code = ran.code, err = ran.err}
        pure Line {heading, offers}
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
    withOrigin world "https://github.com/o/rust"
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
    twins <-
        if scene.cause == SharesCode
            then snd <$> agentOf "s3" "/twin" [] (asks "Pick")
            else pure []
    withOrigin world "https://github.com/o/r"
    (run', asked) <- agentOf "s2" "/other" flow acts
    case scene.standing of
        -- Its turn ended, as claude-wake logs it: the gate archives none in its turn.
        GoesOn ->
            when
                (scene.cause == ArchitectQuiet && scene.sessions /= Busy)
                (does [["wake", "arm"]])
        Finished -> does [["override", "gaps", "it", "ends", "here"], ["record", "gaps.done"]]
        StoppedShort -> does [["stop", "failed", "no", "access"]]
    when (scene.sessions == Cleared) $
        clearedTo world "s3"
    atWorktree world "/work"
    sessionExported world
    case scene.starter of
        TheUser -> pure ()
        ThisChief -> launchedS2 world *> when (twins /= []) (launchedSession "s3" world)
        OtherChief -> do
            addWorktree world "/chief2"
            atWorktree world "/chief2"
            exported world "STATE_SESSION" "s8"
            other <- startedIn world ["--flow", "fleet", "--notes", "/chief2-notes"]
            takenOverBy world "s8" Null other
            launchedS2 world
            atWorktree world "/work"
            sessionExported world
    for_ (zip ["o1", "o2"] (asked <> twins)) $ \(judge, qid) ->
        reportedBy
            world
            "second-opinion"
            judge
            ("Question " <> qid <> ": which store?\nJudge it alone.\n")
            ("READY " <> qid <> " A\n")
    approverSet world
    modifyIORef' world $ \w ->
        w
            { World.sessions =
                [ (SessionId "s2", if scene.sessions `elem` [Gone, Cleared] then Dead else Idle)
                , (SessionId "s3", Idle)
                ]
            , github = hubNow (addUTCTime 60 w.clock) w.github
            , graphql = [(prStateQuery pr, prReply), (prQuery pr, prReply)]
            , originBranches = w.originBranches <> [Branch "fix/a"]
            }
    began <- (.clock) <$> readIORef world
    besideChief world $
        [(live one activity) {LiveSessions.since = Just began} | Just one <- [listed]]
            <> [live "s3" Resting | twins /= []]
    when (scene.sessions `elem` [Unlisted, LongUnlisted]) $
        modifyIORef' world (\w -> w {live = Partial "a file is broken" []})
    later world wait
    when (scene.sessions == LongUnlisted) $ do
        hub <- (.github) <$> readIORef world
        change world (onPull (UpForMerge approvable))
        -- That it is approved, then that the sessions cannot all be read.
        replicateM_ 2 (ranFor 600 world (Shell.main ["chief", "watch"]) *> sawAll world)
        plan world [(400, const hub)]
    pure (run', brief)
  where
    -- An agent of this session at this worktree, what it does last, and its run.
    agentOf session top flags lastly = do
        addWorktree world top
        atWorktree world top
        exported world "STATE_SESSION" (Text.unpack session)
        started <- startedIn world (["--notes", Text.pack top <> "-notes"] <> flags)
        takenOverBy world session Null started
        (started,) <$> lastly
    listed = case scene.sessions of
        Gone -> Nothing
        Cleared -> Just "s3"
        Alive -> Just "s2"
        Busy -> Just "s2"
        Unlisted -> Just "s2"
        LongUnlisted -> Just "s2"
    does calls = for_ calls (succeeded <=< state world)
    flow = case scene.cause of
        ArchitectQuiet -> ["--flow", "architect"]
        _ -> []
    asks kind = pure <$> askedQId world ["--kind", kind, "--to", "user", "which", "store?"]
    acts = case scene.cause of
        AsksPick -> asks "Pick"
        SharesCode -> asks "Pick"
        Parks -> do
            does [["record", "fuel.set", "max"]]
            qids <- asks "Pick"
            [] <$ does [["answer", qid, "--park", "it", "can", "wait"] | qid <- qids]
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
    activity = case (scene.sessions, scene.cause) of
        (Busy, _) -> Working "busy"
        (_, AsksInText) -> Asking "Ok?"
        (_, AtADialog) -> AtDialog "permission"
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
