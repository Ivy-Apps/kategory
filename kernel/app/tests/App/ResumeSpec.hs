-- | @state resume@ over the doubles: the packet a fresh agent takes a run up from.
module App.ResumeSpec (spec) where

import App.Resume (loadedItems)
import App.Testlib.World (
    Act (..),
    Ran (..),
    World (..),
    addWorktree,
    agentStartedAs,
    appendEvent,
    appendSpan,
    appendUnread,
    askedQId,
    atWorktree,
    called,
    childRun,
    childWorktree,
    drive,
    editLog,
    hook,
    hookSucceeds,
    initRan,
    later,
    logRows,
    longRun,
    newWorld,
    nextPage,
    onGitHub,
    pagesFrom,
    prUrl,
    putFile,
    removeFile,
    removeWorktree,
    reviewedHandover,
    runOf,
    sessionStart,
    shouldRefuseWith,
    spawnResultOf,
    spawnedAndBound,
    spawnedAs,
    spawnedWith,
    startedIn,
    startedRun,
    state,
    stateCallFrom,
    stateIn,
    subagentOf,
    succeeded,
    succeeds,
    tenXAtFanOutBy,
    toImplement,
    unknownType,
    unreviewedHandover,
    userHandover,
    withOrigin,
 )
import Control.Monad (when)
import Data.Char (isDigit)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, partition, sortOn, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Data.Traversable (for)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Decision (DecidedBy (..), Decision (..))
import Engine.Run.Stored.Event (EngineEvent (Reopened, SpanEnded))
import Engine.Run.Stored.Event qualified as Event
import Engine.Run.Stored.Span (
    SpanEnding (..),
    TokenWord (..),
    Told (..),
    unreported,
 )
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Store.EventRow (EventRow)
import Engine.Store.Upcast (shipped)
import Facts.Notes.Api (Instruction (..), InstructionKind (RuleInstruction))
import Hedgehog (Gen, annotateShow, assert, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Api (
    Cost (..),
    Item (..),
    ItemRef (..),
    Span (..),
    Tokens (..),
    itemLoad,
 )
import Processes.Handover.Api qualified as Load
import Processes.Hooks.Api (Called (..))
import Run.Codec (Decoded (..), decodeRow, eventRow)
import Run.Event (Event (OfEngine), decisionEvent)
import Run.Testlib.Payload.Fixtures (dropping)
import Run.Testlib.RunGen (loadSteps)
import Shared.Artifact (sha256Of, sizeOf)
import Shared.Show (utf8Bytes)
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileKind (..),
    FileRef (..),
    UrlKind (..),
 )
import Shared.Stored.Id (SpanId (..))
import Shared.Stored.Text (knownVerbatim)
import Shared.Stored.Tier (Tier (..), tierText)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Golden (golden)
import Shared.Testlib.Spelled (absolutePath, uri)
import Shared.Testlib.Spelled qualified as Spelled
import Shared.Testlib.TaskFixtures (plainTask)
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    runIO,
    shouldBe,
    shouldContain,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    loadedSpec
    doubles

-- | Which indexed item a lead's call loads, by the command the packet printed for it.
loadedSpec :: Spec
loadedSpec = describe "loadedItems" $ do
    steps <- runIO loadSteps
    let loaded = loadedItems steps Spelled.run indexed
    it "maps a read of an indexed file's path to its item" $
        loaded (CalledRead (absolutePath "/w/plan.md")) `shouldBe` [planItem]
    it "maps a read of a file no item indexes to nothing" $
        loaded (CalledRead (absolutePath "/w/other.md")) `shouldBe` []
    it "maps the show of a stored file's seq to its item" $
        loaded (CalledShell "cd /w && state show r7f2:3 | head")
            `shouldBe` [planItem]
    it "maps the load the packet printed for a note to its note" $
        loaded (CalledShell (itemLoad Spelled.run noteItem.ref)) `shouldBe` [noteItem]
    it "maps a later page of a note's line to nothing: its first call was the load" $
        loaded (CalledShell (itemLoad Spelled.run noteItem.ref <> " --page 2@9"))
            `shouldBe` []
    it "maps a query, and a show of another run's line, to nothing" $
        [ loaded (CalledShell command)
        | command <-
            [ "state sql \"select text from notes where id = 2\""
            , "state show other:2"
            ]
        ]
            `shouldBe` [[], []]
    it "maps a load of a core item to nothing: the packet holds it already" $
        loaded (CalledRead (absolutePath "/w/core.md")) `shouldBe` []
    it
        "maps every sized useful or archive item's own load back to it, and no other item's"
        $ hedgehog
        $ do
            items <- forAll genItems
            [loadedItems steps Spelled.run items (loadCall item) | item <- items]
                === [[item | item.tier /= Core, sized item] | item <- items]
  where
    indexed = [noteItem, planItem, coreItem]
    noteItem = Item (NoteItem 2 (Load.Note "traps" "t")) Useful (Sized (Tokens 1)) []
    planItem = fileItem 3 "/w/plan.md" Plan Useful
    coreItem = fileItem 4 "/w/core.md" Plan Core
    sized item = case item.cost of
        Sized _ -> True
        Unsized -> False

{- | The call a lead makes to load an item as the packet prints it: a read
of a file whose bytes the run never stored, else the printed command.
-}
loadCall :: Item -> Called
loadCall item = case (item.ref, Text.isPrefixOf "state " printed) of
    (FileItem _ file, False) -> CalledRead file.ref.path
    _ -> CalledShell printed
  where
    printed = itemLoad Spelled.run item.ref

-- | Items of every kind at distinct seqs and paths, each at any tier.
genItems :: Gen [Item]
genItems = do
    kinds <-
        Gen.list
            (Range.linear 1 12)
            (Gen.element [note, stored, unstored, url, instruction, spanned])
    for (zip [1 ..] kinds) $ \(n, kind) -> do
        tier <- Gen.enumBounded
        tokens <- Gen.integral (Range.linear 0 50000)
        pure (kind n tier tokens)
  where
    note n tier tokens =
        Item
            (NoteItem n (Load.Note "a \"topic\"" "$text`"))
            tier
            (Sized (Tokens tokens))
            []
    stored n tier _ = fileItem n ("/w/" <> show n <> " it's.md") Plan tier
    unstored n tier _ = fileItem n ("/w/" <> show n <> ".jsonl") Transcript tier
    url n tier _ =
        Item (UrlItem n Issue (uri "https://github.com/o/r/issues/7")) tier Unsized []
    instruction n tier tokens =
        Item
            ( InstructionItem
                n
                (Instruction RuleInstruction (Spelled.verbatim "ask \"first\"") Nothing)
            )
            tier
            (Sized (Tokens tokens))
            []
    spanned n tier tokens =
        Item
            (SpanItem (Span (SpanId n) (AgentRole "researcher") Nothing (tokens * 4)))
            tier
            (Sized (Tokens tokens))
            []

-- | A file item of 4 bytes at this path, of this kind.
fileItem :: Natural -> FilePath -> FileKind -> Tier -> Item
fileItem n path kind tier =
    Item (FileItem n (FileArtifact kind file)) tier (Sized (Tokens 1)) []
  where
    file = FileRef (absolutePath path) (sha256Of bytes) (sizeOf bytes)
    bytes = encodeUtf8 "xxxx"

doubles :: Spec
doubles = describe "state resume over the doubles" . before newWorld $ do
    it
        "prints the packet: goal, instructions in force, handover, moved worktree, plan to read first, a need open and one done, questions, decisions, open workers, stopgaps, notes, other files, URL, a child run, a session, spans"
        $ \world -> do
            _ <- packedRun world
            golden "resume/packet.txt" <$> packet world

    it
        "names the command that logs a fresh run's goal, and leaves out every empty section"
        $ \world -> do
            _ <- startedRun world
            golden "resume/fresh.txt" <$> packet world

    for_
        [ ("upgrader", [])
        , ("review", ["--pr", prUrl])
        , ("pr-review", ["--pr", prUrl])
        ]
        $ \(flow, target) ->
            it ("prints a fresh " <> Text.unpack flow <> " run's packet") $ \world -> do
                modifyIORef' world onGitHub
                _ <- startedIn world (["--flow", flow] <> target)
                golden ("resume/fresh-" <> Text.unpack flow <> ".txt") <$> packet world

    it
        "prints the handover's summary in full, then each step, override and open question since it, its next steps marked stale"
        $ \world -> do
            _ <-
                drive
                    world
                    [ Record ["fuel.set", "balanced"]
                    , Record ["instructed", "goal", "fix the build"]
                    ]
            succeeds world $
                [ "handover"
                , "--reason"
                , "context"
                , "--summary"
                , "researched\nthe cache is cold"
                ]
                    <> ["--next", "plan the fix", "--reviewed"]
            for_
                [ ["record", "gather.research"]
                , ["ask", "--kind", "Design", "which", "store?"]
                , ["override", "plan", "the", "research", "is", "done"]
                ]
                (called world)
            picked <- askedQId world ["--kind", "Pick", "which", "lib?"]
            succeeds
                world
                ["rule", picked, "--answer", "zod", "--why", "already used", "--cost", "none"]
            golden "resume/since.txt" <$> packet world

    it
        "prints core in full, each useful item as a line with its cost and load command, the archive as a count and BIG items"
        $ \world -> do
            _ <- tieredRun world
            golden "resume/tiered.txt" <$> packet world

    it
        "tells a fresh agent to load now a core item it shows only by its load command or URL"
        $ \world -> do
            _ <- startedIn world ["--goal", "ship the packet"]
            putFile world "/work/dump.bin" (Text.replicate 1048577 "x")
            succeeds
                world
                ["artifact", "dump.bin", "--kind", "download", "--tier", "core"]
            url <- registered world (issue "issue" Core)

            out <- called world ["resume"]

            filter (startsWithAny ["dump.bin", "issue"]) (coreOf out)
                `shouldBe` [ "dump.bin  BIG  ~262k  read /work/dump.bin"
                           , "issue 00010203:"
                                <> tshow url
                                <> " https://github.com/o/r/issues/7"
                           ]
            filter (Text.isInfixOf "core item") (linesFrom "How to load:" out)
                `shouldBe` ["- Load a core item now when only its load command or URL is above."]

    it
        "lists what can move before a context handover: a rule, a permission and a file with a digest, an archived file and its digest counted, then its own command with --reviewed"
        $ \world -> do
            _ <- tieredUntilHandover world
            plan <-
                registered world ["artifact", "plan.md", "--kind", "plan", "--tier", "core"]
            for_
                [ ["record", "instructed", "rule", "never push \"main\"\nask first"]
                , ["record", "instructed", "permission", "merge when green"]
                ]
                (succeeds world)
            putFile world "/work/plan-digest.md" "a digest\n"
            succeeds world (digest "plan-digest.md" plan Useful)
            putFile world "/work/old.log" "an old log\n"
            putFile world "/work/old-digest.md" "an old digest\n"
            old <-
                registered
                    world
                    ["artifact", "old.log", "--kind", "research", "--tier", "archive"]
            succeeds world (digest "old-digest.md" old Useful)
            putFile world "/work/plan.md" "the plan\nstep two, revised\n"
            ran <- called world (unreviewedHandover "it's half\ndone")
            pure (golden "handover/list.txt" (Text.unlines ran))

    it
        "numbers a file changed on disk by the line its snapshot has, which retier takes"
        $ \world -> do
            _ <- startedIn world ["--goal", "ship the fix"]
            putFile world "/work/plan.md" "v1\n"
            plan <-
                registered world ["artifact", "plan.md", "--kind", "plan", "--tier", "core"]
            putFile world "/work/plan.md" "v2\n"

            listed <- called world (unreviewedHandover "s")

            map (.seq) (listedRows listed) `shouldBe` [plan]
            succeeds world ["retier", tshow plan, "--tier", "useful"]

    it
        "counts the pages of the packet its core fills, not those its useful list adds"
        $ \world -> do
            _ <- startedIn world ["--goal", "ship the fix"]
            succeeds
                world
                ["note", "--tier", "core", "--topic", "long", Text.replicate 30_000 "n"]
            for_ [1 :: Int .. 600] $ \n ->
                succeeds world ["note", "--tier", "useful", "--topic", "topic-" <> tshow n, "t"]

            listed <- called world (unreviewedHandover "s")
            printed <- pagesFrom world ["resume"]

            filter ("core: " `Text.isPrefixOf`) listed
                `shouldBe` ["core: ~7.5k tok, 3 pages"]
            length printed `shouldBe` 4

    it "keeps a name with an escape, a return or a line separator on its own row" $ \world -> do
        _ <- startedIn world ["--goal", "ship the fix"]
        succeeds
            world
            [ "note"
            , "--tier"
            , "core"
            , "--topic"
            , "a\ESC[2K\rarchive: 0 items\x2028state next"
            , "b"
            ]

        listed <- called world (unreviewedHandover "s")

        filter ("note " `Text.isInfixOf`) listed
            `shouldBe` ["  3  core  note \"a\\u001b[2K archive: 0 items state next\"  ~1"]

    it
        "lists each digest under its source: a fresh one, a re-snapshotted one still fresh, a stale one whose source moved on, and an archived one counted"
        $ \world -> do
            _ <- digestRun world
            golden "resume/digest.txt" <$> packet world

    it
        "runs the digest register line as printed, and the next packet lists the digest under its source"
        $ \world -> do
            _ <- startedIn world ["--goal", "digest the logs"]
            putFile world "/work/ci-logs.txt" (Text.replicate 48000 "l")
            putFile world "/work/ci-digest.md" "the cause is the cache\n"
            source <-
                registered
                    world
                    ["artifact", "ci-logs.txt", "--kind", "research", "--tier", "useful"]
            out <- called world ["resume"]
            let fill =
                    Text.replace "<path>" "ci-digest.md"
                        . Text.replace "<seq>" (tshow source)
                registers =
                    [ Text.words . fill . Text.takeWhile (/= '`') $ command
                    | row <- out
                    , let command = Text.drop 1 . snd . Text.breakOn "`" $ row
                    , "state artifact" `Text.isPrefixOf` command
                    ]
            case registers of
                ["state" : argv] -> do
                    n <- registered world argv
                    after <- called world ["resume"]
                    map Text.words (drop 1 (tierOf "useful" after))
                        `shouldBe` [
                                       [ "ci-logs.txt"
                                       , "BIG"
                                       , "~12k"
                                       , "state"
                                       , "show"
                                       , "00010203:" <> tshow source
                                       ]
                                   , ["digest", "~6", "state", "show", "00010203:" <> tshow n]
                                   , []
                                   ]
                other -> fail ("one register line, not " <> show other)

    it "marks BIG on a core item printed in full and on a digest's line" $ \world -> do
        _ <- startedIn world ["--goal", "digest the logs"]
        putFile world "/work/big.md" (Text.replicate 48000 "b")
        putFile world "/work/ci-logs.txt" "the logs\n"
        putFile world "/work/ci-digest.md" (Text.replicate 48000 "d")
        succeeds
            world
            ["note", "--tier", "core", "--topic", "big", Text.replicate 48000 "n"]
        succeeds world ["artifact", "big.md", "--kind", "research", "--tier", "core"]
        logs <-
            registered
                world
                ["artifact", "ci-logs.txt", "--kind", "research", "--tier", "useful"]
        succeeds world (digest "ci-digest.md" logs Useful)
        out <- wholePacket world
        let marked section' =
                [ last (takeWhile (/= "BIG") ws)
                | ws <- map Text.words section'
                , "BIG" `elem` ws
                ]
        (marked (coreOf out), marked (tierOf "useful" out))
            `shouldBe` (["\"big\"", "/work/big.md"], ["digest"])

    it
        "lists each note in its tier's section alone: a core one's text in core, a useful one's load line, an archived one's text nowhere"
        $ \_ -> hedgehog $ do
            tiers <-
                forAll
                    . Gen.list (Range.linear 1 8)
                    $ (,) <$> Gen.enumBounded <*> Gen.maybe Gen.enumBounded
            (out, noted) <- evalIO $ do
                world <- newWorld
                _ <- startedIn world ["--goal", "ship the fix"]
                noted <- for (zip [1 :: Int ..] tiers) $ \(i, (tier, retier)) -> do
                    let body = "body-" <> tshow i
                    n <- registered world ["note", "--tier", tierText tier, "--topic", "t", body]
                    for_ retier $ \moved ->
                        called world ["retier", tshow n, "--tier", tierText moved]
                    pure (n, body, fromMaybe tier retier)
                (,noted) <$> called world ["resume"]
            let loads n = Text.isSuffixOf ("state show 00010203:" <> tshow n)
                inside section' p = length (filter p section')
            for_ noted $ \(n, body, tier) ->
                ( inside (coreOf out) (Text.isInfixOf body)
                , inside (tierOf "useful" out) (loads n)
                , length (filter (Text.isInfixOf body) out)
                )
                    === case tier of
                        Core -> (1, 0, 1)
                        Useful -> (0, 1, 0)
                        Archive -> (0, 0, 0)
            map (fst . Text.breakOn " items") (take 1 (tierOf "archive" out))
                === ["archive [0.0]: " <> tshow (length [() | (_, _, Archive) <- noted])]

    describe "the order of a packet" $ do
        it
            "leads with the handover and what is open, then what binds the run, the rest of its state, core by notes, plan and files, and last what loads on demand"
            $ \world -> do
                run <- packedRun world
                putFile world "/work2/log.txt" "a log\n"
                for_
                    [ ["artifact", "log.txt", "--kind", "research", "--tier", "core"]
                        <> ["--label", "ci"]
                    , ["note", "--tier", "core", "--topic", "design", Text.replicate 48000 "n"]
                    , ["record", "gap", "--source", "harness", "--kind", "kernel"]
                        <> ["--severity", "blocker", "a", "gap"]
                    , ["record", "held", "t1", "https://github.com/o/r/pull/3#x"]
                    , ["ask", "--kind", "Design", "which", "cache?"]
                    ]
                    (succeeds world)

                out <- wholePacket world

                -- The long note is cut across pages, so a piece of it starts a line.
                titlesOf (filter (Text.any (/= 'n')) out)
                    `shouldBe` [ "resume run"
                               , "take over:"
                               , "handover " <> run <> ":35"
                               , "next:"
                               , "since the"
                               , "where:"
                               , "open questions"
                               , "goal: ship"
                               , "instructions (2,"
                               , "decisions (1,"
                               , "decided without"
                               , "owed to"
                               , "epics:"
                               , "tasks (breakdown"
                               , "held wakes"
                               , "open workers"
                               , "open gaps"
                               , "stopgaps (2,"
                               , "labels: ci"
                               , "child runs:"
                               , "sessions:"
                               , "Your Fuel"
                               , "note \"design\""
                               , "plan " <> run <> ":17"
                               , "research " <> run <> ":39"
                               , "useful [0.5]:"
                               , "archive [0.0]:"
                               , "How to"
                               , "- Core"
                               , "- Load"
                               , "- Load"
                               , "- BIG"
                               ]

        it "prints the live state commands last of the state, before the Fuel rows" $ \world -> do
            _ <- drive world (Record ["fuel.set", "balanced"] : toImplement)

            out <- called world ["resume"]

            take 2 (dropWhile (/= "live state") (titlesOf out))
                `shouldBe` ["live state", "Your Fuel"]

        it
            "keeps the handover, where the run stands and its open questions on page 1, over a goal longer than a page and many decisions"
            $ \world -> do
                _ <- startedIn world ["--goal", Text.replicate 30000 "g"]
                for_ [1 :: Int .. 40] $ \i -> do
                    picked <- askedQId world ["--kind", "Pick", "which", "lib", tshow i]
                    succeeds
                        world
                        ["rule", picked, "--answer", "zod", "--why", "used", "--cost", "none"]
                succeeds world (reviewedHandover "half")
                succeeds world ["ask", "--kind", "Design", "which", "store?"]

                out <- called world ["resume"]

                map (Text.takeWhile (/= ' ')) (titlesOf out)
                    `shouldBe` ["page", "resume", "take"]
                        <> ["handover", "next:", "since", "where:", "open", "state"]

    it "prints the brief a spawned lead was spawned with as its run's goal" $ \world -> do
        tenX <- tenXAtFanOutBy world [] [plainTask "t1" []]
        hookSucceeds world "spawn" (spawnedAs "engineer" "e1")
        hookSucceeds world "bind" (spawnResultOf "engineer" "e1")
        atWorktree world childWorktree
        started <-
            called world ["init", "--notes", "/child", "--parent", tenX, "--task", "t1"]
        hookSucceeds world "bind" (initRan "engineer" "e1" (Text.unlines started))
        golden "resume/child.txt" <$> packet world

    describe "the workers of a run" $ do
        it
            "lists those a restart lost apart from the one still open, each with its topic"
            $ \world -> do
                run <- restartedAtWork world

                workers <- workerLines world

                workers
                    `shouldBe` [ "open workers (1):"
                               , "  " <> run <> ":8 researcher - Topic: the cache"
                               , "lost at a restart (2):"
                               , "  " <> run <> ":3 researcher - Topic: the store, agent a1"
                               , "  " <> run <> ":5 Explore - Find the callers"
                               ]

        it "lists no lost worker once a handover followed the restart" $ \world -> do
            run <- restartedAtWork world

            succeeds world userHandover

            workers <- workerLines world
            workers
                `shouldBe` [ "open workers (1):"
                           , "  " <> run <> ":8 researcher - Topic: the cache"
                           ]

        it "lists a worker lost at a restart after the handover it was open at" $ \world -> do
            run <- startedIn world ["--goal", "fix the build"]
            hookSucceeds world "spawn" (spawnedWith "researcher" "a1" "Topic: the store")
            succeeds world userHandover

            _ <- hook world "resume" sessionStart

            workers <- workerLines world
            workers
                `shouldBe` [ "lost at a restart (1):"
                           , "  " <> run <> ":3 researcher - Topic: the store"
                           ]

        it "lists a lost worker that started again as open only" $ \world -> do
            run <- startedIn world ["--goal", "fix the build"]
            spawnedAndBound world "researcher" "a1" "Topic: the store"
            _ <- hook world "resume" sessionStart

            hookSucceeds world "begin" (agentStartedAs "researcher" "a1")

            workers <- workerLines world
            workers
                `shouldBe` [ "open workers (1):"
                           , "  " <> run <> ":7 researcher - Topic: the store"
                           ]

        it "shows the Fuel line of a brief that says nothing else" $ \world -> do
            run <- startedIn world ["--goal", "fix the build"]

            hookSucceeds world "spawn" (spawnedWith "researcher" "a1" "Fuel: Max\n")

            workers <- workerLines world
            workers
                `shouldBe` ["open workers (1):", "  " <> run <> ":3 researcher - Fuel: Max"]

    describe "since the handover" $ do
        it "prints nothing for a run with no handover, or none since it" $ \world -> do
            _ <- startedIn world ["--goal", "fix the build"]
            succeeds world ["ask", "--kind", "Design", "which", "store?"]
            before' <- called world ["resume"]
            succeeds world handover
            after <- called world ["resume"]
            (sinceLines before', sinceLines after) `shouldBe` ([], [])

        it
            "prints the newest 15 open questions asked since, after a count of the earlier ones"
            $ \world -> do
                run <- startedIn world ["--goal", "fix the build"]
                succeeds world handover
                for_ [1 :: Int .. 17] $ \i ->
                    called world ["ask", "--kind", "Design", "question", tshow i]
                out <- called world ["resume"]
                let since = sinceLines out
                (take 3 since, length since, drop 16 since)
                    `shouldBe` (
                                   [ "since the handover (17, its next steps may be stale):"
                                   , "  ... 2 earlier: state dump " <> run
                                   , "  " <> run <> ":8 asked Design: question 3"
                                   ]
                               , 17
                               , ["  " <> run <> ":36 asked Design: question 17"]
                               )

    it "keeps a file's labels on the snapshot a handover takes of it" $ \world -> do
        run <- startedIn world ["--goal", "fix the build"]
        putFile world "/notes/notes.md" "v1\n"
        succeeds world $
            ["artifact", "/notes/notes.md", "--kind", "notes"]
                <> ["--tier", "useful", "--label", "design"]
        putFile world "/notes/notes.md" "v2\n"
        succeeds world handover
        out <- called world ["resume"]
        filter (Text.isPrefixOf "labels: ") out
            `shouldBe` ["labels: design 2 (last " <> run <> ":4)"]

    it "names the init that binds a fresh session to an active run" $ \world -> do
        _ <- startedRun world
        run <- runOf world
        out <- called world ["resume"]
        filter (Text.isPrefixOf "take over: ") out
            `shouldBe` [ "take over: state init --resume "
                            <> run
                            <> "   (takes run "
                            <> run
                            <> " over, binds this session)"
                       ]

    it "names the reopen, not the take-over, for a stopped run" $ \world -> do
        _ <- startedRun world
        run <- runOf world
        succeeds world ["stop", "failed", "no", "access"]
        out <- called world ["resume"]
        filter (startsWithAny ["take over: ", "reopen: "]) out
            `shouldBe` [ "reopen: state init --resume "
                            <> run
                            <> " --reopen \"<why>\"   (takes stopped run "
                            <> run
                            <> " over where it stopped, binds this session)"
                       ]

    it "lists an older goal in force by its seq, but not the goal line's" $ \world -> do
        _ <- startedIn world ["--goal", "first"]
        succeeds world ["record", "instructed", "goal", "second"]
        out <- called world ["resume"]
        take 3 (linesFrom "goal: " out)
            `shouldBe` ["goal: second", "instructions (1, newest first):", "  2 goal \"first\""]

    it "leaves a fleet run's archived goals out, until one moves back" $ \world -> do
        _ <- startedIn world ["--flow", "fleet", "--goal", "first"]
        for_
            [["goal", "second"], ["rule", "ask first"], ["goal", "third"]]
            (\said -> called world (["record", "instructed"] <> said))
        let asked = takeWhile (/= "") . linesFrom "goal: " <$> called world ["resume"]
            retier seq' tier = called world ["retier", seq', "--tier", tier]

        _ <- retier "2" "archive"
        olderArchived <- asked
        _ <- retier "5" "archive"
        newestArchived <- asked
        _ <- retier "3" "archive"
        allArchived <- asked
        _ <- retier "2" "core"
        movedBack <- asked

        [olderArchived, newestArchived, allArchived, movedBack]
            `shouldBe` [
                           [ "goal: 5 goal \"third\""
                           , "instructions (2, newest first):"
                           , "  4 rule \"ask first\""
                           , "  3 goal \"second\""
                           ]
                       ,
                           [ "goal: 3 goal \"second\""
                           , "instructions (1, newest first):"
                           , "  4 rule \"ask first\""
                           ]
                       ,
                           [ "goal: none open, each is archived"
                           , "instructions (1, newest first):"
                           , "  4 rule \"ask first\""
                           ]
                       ,
                           [ "goal: 2 goal \"first\""
                           , "instructions (1, newest first):"
                           , "  4 rule \"ask first\""
                           ]
                       ]

    describe "an instruction moved out of core" $ do
        it
            "prints one line under useful: its kind, its words clipped, its cost and its load, a permission's saying it still holds"
            $ \world -> do
                _ <- startedIn world ["--goal", "ship the fix"]
                for_
                    [ ["rule", "ask first"]
                    ,
                        [ "permission"
                        , "merge \"it\"\nwhen every check is green and the reviewer has no blocker left"
                        ]
                    , ["rule", "keep it small"]
                    ]
                    (\said -> succeeds world (["record", "instructed"] <> said))

                succeeds world ["retier", "3", "--tier", "useful"]
                succeeds world ["retier", "4", "--tier", "useful"]

                golden "resume/moved.txt" <$> packet world

        it
            "lists a fleet run's older goal moved to useful as one line, its current goal whole"
            $ \world -> do
                _ <- startedIn world ["--flow", "fleet", "--goal", "first"]
                succeeds world ["record", "instructed", "goal", "second"]

                succeeds world ["retier", "2", "--tier", "useful"]

                out <- called world ["resume"]
                ( takeWhile (/= "") (linesFrom "goal: " out)
                    , map (take 2 . Text.words) (drop 1 (tierOf "useful" out))
                    )
                    `shouldBe` (["goal: 3 goal \"second\""], [["goal", "\"first\""], []])

        it
            "prints a goal that is current again whole and once, though it was moved to useful"
            $ \world -> do
                _ <- startedIn world ["--flow", "fleet", "--goal", "first"]
                succeeds world ["record", "instructed", "goal", "second"]
                succeeds world ["retier", "2", "--tier", "useful"]

                succeeds world ["retier", "3", "--tier", "archive"]

                out <- called world ["resume"]
                (filter ("first" `Text.isInfixOf`) out, take 1 (tierOf "useful" out))
                    `shouldBe` (["goal: 2 goal \"first\""], ["useful [0.5]: none"])

        it
            "leaves the core as it was once moved back, and lists it in one tier at a time"
            $ \_ -> hedgehog $ do
                kinds <-
                    forAll
                        (Gen.list (Range.linear 1 5) (Gen.element ["scope", "rule", "permission"]))
                moved <- forAll (Gen.subsequence (zipWith const [3 :: Int ..] kinds))
                (before', away, back) <- evalIO $ do
                    world <- newWorld
                    _ <- startedIn world ["--goal", "ship the fix"]
                    for_ (zip [3 :: Int ..] kinds) $ \(n, kind) ->
                        succeeds world ["record", "instructed", kind, "words-" <> tshow n]
                    let core = coreOf <$> called world ["resume"]
                        moveTo tier = for_ moved $ \n -> succeeds world ["retier", tshow n, "--tier", tier]
                    before' <- core
                    moveTo "useful"
                    away <- called world ["resume"]
                    moveTo "core"
                    (before',away,) <$> core
                back === before'
                let holding section' n = any (("words-" <> tshow n) `Text.isInfixOf`) section'
                [n | n <- zipWith const [3 ..] kinds, holding (tierOf "useful" away) n]
                    === moved
                [n | n <- zipWith const [3 ..] kinds, not (holding (coreOf away) n)] === moved

    it "prints a core file that repeats the goal as one line that costs nothing" $ \world -> do
        _ <- startedIn world ["--goal", "ship the fix\nand its test"]
        without <- called world ["resume"]
        putFile world "/work/intent.md" "\nship the fix\nand its test\n\n"

        seq' <-
            registered world ["artifact", "intent.md", "--kind", "notes", "--tier", "core"]

        out <- called world ["resume"]
        coreOf out
            `shouldBe` coreOf without
                <> [ "notes 00010203:"
                        <> tshow seq'
                        <> " /work/intent.md: the goal above, word for word"
                   , ""
                   ]
        coreSizeOf out `shouldBe` coreSizeOf without

    it "prints a core file that differs from the goal in full" $ \world -> do
        _ <- startedIn world ["--goal", "ship the fix"]
        putFile world "/work/intent.md" "ship the fix today\n"

        succeeds world ["artifact", "intent.md", "--kind", "notes", "--tier", "core"]

        out <- called world ["resume"]
        filter ("ship the fix today" `Text.isInfixOf`) out
            `shouldSatisfy` ((== 1) . length)

    it
        "refuses a fleet run's current goal useful, naming the tiers it takes, and a seq with nothing to move"
        $ \world -> do
            _ <- startedIn world ["--flow", "fleet", "--goal", "first"]
            _ <- called world ["record", "instructed", "goal", "second"]
            succeeds world ["retier", "2", "--tier", "useful"]

            current <- state world ["retier", "3", "--tier", "useful"]
            noItem <- state world ["retier", "99", "--tier", "archive"]

            (current.code, current.err)
                `shouldBe` ( 2
                           ,
                               [ "state retier: item 3 to useful - it is the run's current goal, which a fresh agent reads whole: it leaves only for the archive, once done"
                               , "fix: state retier 3 --tier archive  # kept for the record only"
                               , "fix: state retier 3 --tier core  # a fresh agent must read it"
                               ]
                           )
            (noItem.code, take 1 noItem.err)
                `shouldBe` ( 2
                           ,
                               [ "state retier: item 99 - the run logged no live note, artifact or instruction in force at this seq: none, or one voided or replaced"
                               ]
                           )

    it "prints a task an agent took as running, and a parked one taken again too" $ \world -> do
        _ <- tenXAtFanOutBy world [] [plainTask "t1" [], plainTask "t2" []]
        for_
            [ ["record", "spawning", "t1"]
            , ["record", "task", "t2", "parked", "out", "of", "scope"]
            , ["record", "spawning", "t2"]
            ]
            (called world)
        out <- called world ["resume"]
        map (take 2 . Text.words) (filter (Text.isPrefixOf "  t") out)
            `shouldBe` [["t1", "running"], ["t2", "running"]]

    it
        "lists the blockers open or with a fix proposed, oldest first, then counts the other open gaps, not the closed ones"
        $ \world -> do
            _ <- startedRun world
            run <- runOf world
            first <- nextSeq world
            let gapAt n = run <> ":" <> tshow (first + n)
                pr = "https://github.com/o/r/pull/8"
            for_
                [ ["papercut", "p", "open"]
                , ["blocker", "b", "fixed"]
                , ["blocker", "b", "proposed"]
                , ["papercut", "p", "wontfix"]
                , ["blocker", "b", "open"]
                , ["slowdown", "s", "open"]
                ]
                $ succeeds world
                    . (["record", "gap", "--source", "harness", "--kind", "kernel", "--severity"] <>)
            for_
                [ ["gap", "fixed", gapAt 1, "--pr", pr]
                , ["gap", "proposed", gapAt 2, "--pr", pr]
                , ["gap", "wontfix", gapAt 3, "out", "of", "scope"]
                ]
                (succeeds world)
            out <- called world ["resume"]
            takeWhile (/= "") (linesFrom "open gaps" out)
                `shouldBe` [ "open gaps (4, 2 blocker):"
                           , "  " <> gapAt 2 <> " harness kernel blocker \"b proposed\""
                           , "  " <> gapAt 4 <> " harness kernel blocker \"b open\""
                           , "  ... 2 more, none a blocker: state show"
                           ]

    describe "decided without the user" $ do
        it "prints no section for a run that logged no decision" $ \world -> do
            _ <- startedRun world
            decidedLines world >>= (`shouldBe` [])

        it
            "lists the important ones first, then the newest, ten in all, then counts the rest"
            $ \world -> do
                _ <- startedRun world
                at <- decisionsAt world
                for_ [1 :: Int .. 12] $ \i ->
                    decide world (if i `elem` [1, 3] then Important else Routine) (tshow i)
                let shown i = at i <> " by the lead" <> weighed i <> ": " <> tshow i
                    weighed i = if i `elem` [1, 3] then ", important" else ""
                decidedLines world
                    >>= ( `shouldBe`
                            ["decided without the user (12):"]
                                <> map (("  " <>) . shown) [3, 1, 12, 11, 10, 9, 8, 7, 6, 5]
                                <> ["  ... 2 more: state show"]
                        )

        it "leaves a voided one out" $ \world -> do
            _ <- startedRun world
            at <- decisionsAt world
            voided <- nextSeq world
            for_ ["Kept SQLite", "Kept Postgres"] (decide world Routine)
            succeeds world ["void", tshow voided, "wrong", "store"]
            decidedLines world
                >>= ( `shouldBe`
                        [ "decided without the user (1):"
                        , "  " <> at 2 <> " by the lead: Kept Postgres"
                        ]
                    )

        it "keeps one with line breaks on one line, cut to 300 characters" $ \world -> do
            _ <- startedRun world
            at <- decisionsAt world
            decide world Routine ("Kept\nSQLite\n" <> Text.replicate 300 "x")
            let opening = "by the lead: Kept SQLite "
            decidedLines world
                >>= ( `shouldBe`
                        [ "decided without the user (1):"
                        , Text.concat
                            [ "  "
                            , at 1
                            , " "
                            , opening
                            , Text.replicate (300 - Text.length opening) "x"
                            , "..."
                            ]
                        ]
                    )

    it "lists what the user must do by hand in a run the user did not start" $ \world -> do
        tenX <- tenXAtFanOutBy world [] [plainTask "t1" []]
        _ <- childRun world tenX "/child" "t1"
        succeeds world ["record", "user_needed", "grant repo access"]
        out <- called world ["resume"]
        take 2 (dropWhile (/= "owed to the user:") out)
            `shouldSatisfy` \case
                ["owed to the user:", need] -> "\"grant repo access\"" `Text.isSuffixOf` need
                _ -> False

    it "prints the run's PR and the live state commands once it has a PR" $ \world -> do
        _ <- drive world (Record ["fuel.set", "balanced"] : toImplement)
        out <- called world ["resume"]
        out `shouldContain` ["  pr: " <> prUrl, "  notes dir: /notes"]
        out
            `shouldContain` [ "live state (not in the log): gh pr checks "
                                <> prUrl
                                <> "; gh pr view "
                                <> prUrl
                                <> " --json mergeable"
                            ]

    it "refuses a run with a line it cannot read, naming the line's seq and type" $ \world -> do
        run <- startedRun world
        editLog world appendUnread
        ran <- state world ["resume"]
        (ran.code, ran.out, ran.err)
            `shouldBe` ( 2
                       , []
                       ,
                           [ "state resume: run "
                                <> run
                                <> " has an event this state cannot read - seq 2, type "
                                <> unknownType
                                <> " (schema_version 1)"
                           , "fix: upgrade state"
                           ]
                       )

    it "refuses a run with a dropped version, giving the reason and its dump" $ \world -> do
        run <- startedRun world
        editLog world appendUnread
        modifyIORef' world (\w -> w {upcasts = dropping})

        ran <- state world ["resume", run]

        ran
            `shouldRefuseWith` [ "state resume: run "
                                    <> run
                                    <> " has an event this state cannot read - seq 2, type no_such_event"
                                    <> " (schema_version 1), dropped: its shape held no owner"
                               , "fix: state dump " <> run
                               ]

    describe "the run it reads" $ do
        it "reads the run named, wherever it runs" $ \world -> do
            parent <- tenXAtFanOutBy world [] [plainTask "t1" []]
            _ <- childRun world parent "/child" "t1"
            out <- called world ["resume", parent]
            runOfHeader out `shouldBe` ["resume run " <> parent <> " (10x)"]

        it "reads the run the session is bound to, before the worktree's" $ \world -> do
            parent <- tenXAtFanOutBy world [] [plainTask "t1" []]
            child <- childRun world parent "/child" "t1"
            putFile
                world
                "/home/.local/state/state/bindings/s9/main"
                ("run " <> parent <> "\n")
            worktree <- called world ["resume"]
            inSession world "s9"
            bound <- called world ["resume"]
            (runOfHeader worktree, runOfHeader bound)
                `shouldBe` ( ["resume run " <> child <> " (engineer)"]
                           , ["resume run " <> parent <> " (10x)"]
                           )

        it "reads the run placed in the worktree last, not the one started last" $ \world -> do
            addWorktree world "/other"
            atWorktree world "/other"
            moved <- startedIn world ["--notes", "/moved"]
            atWorktree world "/work"
            _ <- startedRun world
            succeeds world ["stop", "failed", "no", "access"]
            removeWorktree world "/other"
            succeeds world ["init", "--resume", moved]
            succeeds world ["stop", "failed", "no", "access"]

            out <- called world ["resume"]

            runOfHeader out `shouldBe` ["resume run " <> moved <> " (engineer)"]

        it "refuses with no run named, bound or in the worktree" $ \world -> do
            ran <- state world ["resume"]
            ran
                `shouldRefuseWith` [ "state resume: no run in this worktree - no state init ran here"
                                   , "fix: state init --notes \"/tmp/engineer-<owner>-<repo>-<slug>/\""
                                   ]

    describe "--page" $ do
        it
            "prints a long packet in pages that fit, each naming the next one's command, only the last saying it is the last"
            $ \world -> do
                run <- longRun world
                at <- length <$> logRows world

                printed <- pagesFrom world ["resume"]

                let total = length printed
                map (take 1) printed
                    `shouldBe` [["page " <> tshow n <> " of " <> tshow total] | n <- [1 .. total]]
                map lastLine printed
                    `shouldBe` [ ["state resume " <> run <> " --page " <> tshow n <> "@" <> tshow at]
                               | n <- [2 .. total]
                               ]
                        <> [["this is the last page"]]
                filter (> 25000) (map (utf8Bytes . Text.unlines) printed) `shouldBe` []

        it "names a core item of one line on a page that starts at its digest" $ \world -> do
            _ <- startedIn world ["--goal", "ship the packet"]
            -- The plan's line all but fills its page, so its digest starts the next one.
            putFile world "/work/plan.md" (Text.replicate 24870 "p")
            putFile world "/work/plan-digest.md" "a digest\n"
            plan <-
                registered world ["artifact", "plan.md", "--kind", "plan", "--tier", "core"]
            succeeds world (digest "plan-digest.md" plan Useful)

            printed <- pagesFrom world ["resume"]

            [ Text.unwords (take 3 (Text.words title))
              | _ : title : row : _ <- printed
              , "  digest" `Text.isPrefixOf` row
              ]
                `shouldBe` ["plan 00010203:" <> tshow plan <> " /work/plan.md"]

        it "changes no page for what is logged after its point" $ \world -> do
            _ <- longRun world
            before' <- pagesFrom world ["resume"]
            first <- called world ["resume"]
            succeeds world ["note", "--tier", "core", "--topic", "late", "a late note"]

            rest <- pagesFrom world (nextPage first)

            first : rest `shouldBe` before'

        it "logs nothing, also while a subagent of the lead runs it" $ \world -> do
            inSession world "s1"
            run <- longRun world
            hookSucceeds world "spawn" (spawnedAs "Explore" "a1")
            hookSucceeds world "begin" (agentStartedAs "Explore" "a1")
            rows <- logRows world

            hookSucceeds world "route" $
                stateCallFrom (subagentOf "Explore" "a1") ("state resume " <> run)
            _ <- pagesFrom world ["resume", run]

            after <- logRows world
            after `shouldBe` rows

        it "prints a packet that fits one page with no page line and no last line" $ \world -> do
            run <- startedRun world
            takeover <- called world ["init", "--resume", run]
            -- Its packet is the one at its own line, 2, but for how to take the run over.
            paged <- called world ["resume", "--page", "1@2"]
            filter (not . Text.isPrefixOf "take over: ") paged
                `shouldBe` dropWhileEnd (startsWithAny ["run ", "cd "]) (drop 2 takeover)
            filter (startsWithAny ["page ", "this is the last page"]) paged `shouldBe` []

        it "refuses a cursor that is none, naming its form and the run typed" $ \world -> do
            run <- startedRun world
            refused <-
                traverse
                    (state world)
                    [["resume", "--page", "1@0"], ["resume", run, "--page", "2"]]
            map (.err) refused
                `shouldBe` [
                               [ "state resume: --page 1@0 - " <> form
                               , "fix: state resume"
                               ]
                           ,
                               [ "state resume: --page 2 - " <> form
                               , "fix: state resume " <> run
                               ]
                           ]

        it "refuses a point past the log's last line" $ \world -> do
            run <- startedRun world
            ran <- state world ["resume", "--page", "1@1000"]
            ran
                `shouldRefuseWith` [ "state resume: run "
                                        <> run
                                        <> " has no line 1000 - its log ends at line 1"
                                   , "fix: state resume " <> run
                                   ]

        it "refuses a page past the last, however large its number" $ \world -> do
            run <- startedRun world
            for_ ["2", "18446744073709551617"] $ \page -> do
                ran <- state world ["resume", "--page", page <> "@1"]
                ran
                    `shouldRefuseWith` [ "state resume: state resume "
                                            <> run
                                            <> " has no page "
                                            <> page
                                            <> " - its last page is 1"
                                       , "fix: state resume " <> run <> " --page 1@1"
                                       ]

        it
            "refuses a point at which the log does not replay, though a later void lets the whole one"
            $ \world -> do
                run <- startedRun world
                editLog world $
                    appendEvent (OfEngine (Event.Voided 2 "in error"))
                        . appendEvent (OfEngine (Reopened "why"))
                whole <- state world ["resume"]
                cut <- state world ["resume", "--page", "1@2"]
                whole.code `shouldBe` 0
                take 1 cut.err
                    `shouldSatisfy` any
                        (("run " <> run <> " does not replay up to line 2 - ") `Text.isInfixOf`)
                drop 1 cut.err `shouldBe` ["fix: state init --resume " <> run]

        it "keeps the line a void after the cut names" $ \world -> do
            run <- startedRun world
            succeeds world ["note", "--tier", "useful", "--topic", "traps", "cold", "cache"]
            succeeds world ["void", "2", "wrong", "note"]
            voided <- called world ["resume"]
            cut <- called world ["resume", "--page", "1@2"]
            (noteLines voided, noteLines cut)
                `shouldBe` ( []
                           ,
                               [ "  note \"traps\"  ~3  state show "
                                    <> run
                                    <> ":2"
                               ]
                           )

        it
            "equals resume over a store of the log's first k lines, a line it cannot read after k refusing nothing"
            $ \_ -> hedgehog $ do
                ops <- forAll genOps
                (world, rows) <- evalIO (loggedRun ops)
                k <- forAll (Gen.int (Range.linear 1 (length rows)))
                evalIO (editLog world appendUnread)
                cut <- evalIO (state world ["resume", "--page", "1@" <> tshow k])
                alone <- evalIO (withRows world (take k rows))
                annotateShow cut.err
                (cut.code, cut.stdout) === (0, alone.stdout)

        it "refuses a cut that keeps a line it cannot read, naming its seq and type" $
            \_ -> hedgehog $ do
                ops <- forAll genOps
                (world, rows) <- evalIO (loggedRun ops)
                let unread = length rows + 1
                k <- forAll (Gen.int (Range.linear unread (unread + 5)))
                evalIO (editLog world appendUnread)
                cut <- evalIO (state world ["resume", "--page", "1@" <> tshow k])
                (cut.code, drop 1 . Text.splitOn " - " . Text.concat . take 1 $ cut.err)
                    === ( 2
                        ,
                            [ "seq "
                                <> tshow unread
                                <> ", type "
                                <> unknownType
                                <> " (schema_version 1)"
                            ]
                        )

    it
        "prints the same bytes for the same log, read back through the store's codec in another world"
        $ \_ -> hedgehog $ do
            ops <- forAll genOps
            (world, rows) <- evalIO (loggedRun ops)
            run <- evalIO (runOf world)
            first <- evalIO (state world ["resume", run])
            again <- evalIO $ do
                other <- elsewhere world
                editLog other (const [eventRow e | Known e <- map (decodeRow shipped) rows])
                state other ["resume", run]
            (first.code, again.stdout) === (0, first.stdout)

    it
        "lists or counts before a context handover every item that can move, by a number retier takes, files changed since among them"
        $ \_ -> hedgehog $ do
            flow <- forAll Gen.enumBounded
            ops <- forAll genOps
            changed <- forAll Gen.bool
            (world, kept) <- evalIO (keptRun flow ops)
            rows <- evalIO (logRows world)
            evalIO (when changed (putFile world "/work/plan.md" "changed"))

            listed <- evalIO (state world (unreviewedHandover "s"))

            unmoved <- evalIO (logRows world)
            (listed.code, length unmoved) === (0, length rows)
            let (archived, shown) = partition ((== Archive) . (.tier)) (movableOf flow kept)
            cover 5 "a fleet run with a past goal" (flow == FleetRun && Goal `elem` ops)
            cover 5 "a digest under a row" (any (not . null . (.digests)) shown)
            cover 5 "a digest in the archive" (any (not . null . (.digests)) archived)
            listedRows listed.out === shown
            linesFrom "... " listed.out === []
            [n | line <- listed.out, "archive:" : n : _ <- [Text.words line]]
                === [tshow (length archived + length (foldMap (.digests) archived))]
            for_ shown $ \item -> do
                let moves n tiers =
                        evalIO (or <$> traverse (retiers world n) tiers)
                assert =<< moves item.seq (filter (/= item.tier) [minBound ..])
                for_ item.digests $ \n -> assert =<< moves n [Core]
  where
    form = "a page is <n>@<seq>: its number and a line's number in the log, both from 1"
    lastLine = maybe [] (pure . snd) . unsnoc
    runOfHeader = map (Text.takeWhile (/= ',')) . take 1
    noteLines = filter ("note \"traps\"" `Text.isInfixOf`)
    handover = reviewedHandover "s"
    sinceLines =
        takeWhile (startsWithAny ["  ", "since"]) . linesFrom "since the handover"

{- | One write a generated log is made of: 'Later' notes after the clock
moved on, 'Voided' notes and voids the note at once.
-}
data Op
    = Note Tier Text
    | Link Tier
    | Ask
    | HandOver
    | Gap
    | Later
    | Voided
    | File Tier
    | -- | The plan registered at this tier, then a digest of it.
      Digested Tier
    | Rule
    | Goal
    deriving stock (Eq, Show)

genOps :: Gen [Op]
genOps =
    Gen.list (Range.constant 0 12) . Gen.choice $
        [ Note <$> Gen.element [Useful, Archive] <*> Gen.element ["traps", "live"]
        , Link <$> Gen.element [Useful, Archive]
        , File <$> Gen.element [Core, Archive]
        , Digested <$> Gen.element [Core, Archive]
        ]
            <> map pure [Ask, HandOver, Gap, Later, Voided, Rule, Goal]

data RunKind = EngineerRun | FleetRun
    deriving stock (Bounded, Enum, Eq, Show)

-- | A fresh world whose run logged these writes in one session, and its rows.
loggedRun :: [Op] -> IO (IORef World, [EventRow])
loggedRun ops = do
    (world, _) <- keptRun EngineerRun ops
    (world,) <$> logRows world

-- | A fresh world whose run of this kind logged these writes, and what each left in it.
keptRun :: RunKind -> [Op] -> IO (IORef World, [Kept])
keptRun flow ops = do
    world <- newWorld
    inSession world "s1"
    -- A handover needs the run's goal.
    _ <- startedIn world (["--goal", "ship the fix"] <> flowOption)
    goal <- length <$> logRows world
    kept <- traverse (uncurry (written world)) (zip [1 ..] ops)
    pure (world, Kept TheGoal Core goal : concat kept)
  where
    flowOption = case flow of
        EngineerRun -> []
        FleetRun -> ["--flow", "fleet"]

-- | An item a write logged: its tier and its line's number.
data Kept = Kept {what :: What, tier :: Tier, seq :: Int}

-- | What an item is to a later one like it.
data What
    = -- | It stays an item, whatever comes later.
      Lasting
    | -- | Only the newest snapshot of a file is an item: moving an older one changes nothing.
      ThePlan
    | TheDigest
    | TheGoal
    deriving stock (Eq)

{- | What can move of these, oldest first, written down apart from the kernel's
own rule: all but the goal an engineer run works towards.
-}
movableOf :: RunKind -> [Kept] -> [Listed]
movableOf flow kept =
    sortOn
        (.seq)
        ( [Listed item.seq item.tier [] | item <- of' Lasting <> goals]
            <> [ Listed plan.seq plan.tier (map (.seq) (newest TheDigest))
               | plan <- newest ThePlan
               ]
        )
  where
    of' what = [item | item <- kept, item.what == what]
    newest = take 1 . reverse . of'
    goals = case flow of
        EngineerRun -> drop 1 (reverse (of' TheGoal))
        FleetRun -> of' TheGoal

-- | Whether this line takes this tier, tried in a copy of the world.
retiers :: IORef World -> Int -> Tier -> IO Bool
retiers world n tier = do
    copy <- newIORef =<< readIORef world
    (== 0) . (.code) <$> state copy ["retier", tshow n, "--tier", tierText tier]

{- | This write, at its place among the run's writes, and the items it logged.
The place is a question's text, so each question is asked once.
-}
written :: IORef World -> Int -> Op -> IO [Kept]
written world place = \case
    Note tier topic ->
        keeping
            Lasting
            tier
            ["note", "--tier", tierText tier, "--topic", topic, "a", "note"]
    Link tier -> keeping Lasting tier (issue "ticket" tier)
    Ask -> [] <$ succeeds world ["ask", "--kind", "Design", "question", tshow place]
    HandOver -> [] <$ succeeds world (reviewedHandover "s")
    Gap -> [] <$ succeeds world ["record", "gap", "--source", "harness", "a", "gap"]
    Later -> do
        later world 61
        keeping Lasting Useful ["note", "--tier", "useful", "--topic", "live", "later"]
    Voided -> do
        noted <-
            registered world ["note", "--tier", "useful", "--topic", "traps", "wrong"]
        [] <$ succeeds world ["void", tshow noted, "noted", "in", "error"]
    File tier -> pure <$> planned tier
    Digested tier -> do
        plan <- planned tier
        putFile world "/work/plan-digest.md" ("digest " <> tshow place)
        (plan :) <$> keeping TheDigest Useful (digest "plan-digest.md" plan.seq Useful)
    Rule -> keeping Lasting Core ["record", "instructed", "rule", "ask", "first"]
    Goal -> keeping TheGoal Core ["record", "instructed", "goal", "goal", tshow place]
  where
    keeping what tier argv = pure . Kept what tier <$> registered world argv
    planned tier = do
        putFile world "/work/plan.md" (tshow place)
        Kept ThePlan tier
            <$> registered
                world
                ["artifact", "plan.md", "--kind", "plan", "--tier", tierText tier]

{- | A fresh world whose store holds this world's runs: another clock,
worktree, session and files, so a packet that reads any of them differs.
-}
elsewhere :: IORef World -> IO (IORef World)
elsewhere world = do
    other <- newWorld
    stored <- (.runs) <$> readIORef world
    modifyIORef'
        other
        (\w -> w {runs = stored, clock = UTCTime (fromGregorian 2030 1 2) 7})
    atWorktree other "/elsewhere"
    inSession other "s2"
    putFile other "/work/plan.md" "another plan\n"
    pure other

-- | @state resume@ in a copy of the world whose run's store holds these rows alone.
withRows :: IORef World -> [EventRow] -> IO Ran
withRows world rows = do
    copy <- newIORef =<< readIORef world
    editLog copy (const rows)
    state copy ["resume"]

{- | A run whose two workers, the first one bound, a restart lost, and a third
one spawned since. The run's id.
-}
restartedAtWork :: IORef World -> IO Text
restartedAtWork world = do
    run <- startedIn world ["--goal", "fix the build"]
    spawnedAndBound
        world
        "researcher"
        "a1"
        "Fuel: Max\n\nTopic: the store\nRead it."
    hookSucceeds
        world
        "spawn"
        (spawnedWith "Explore" "a2" "Fuel: Max\nFind the callers")
    _ <- hook world "resume" sessionStart
    hookSucceeds
        world
        "spawn"
        (spawnedWith "researcher" "a3" "Fuel: Max\nTopic: the cache")
    pure run

-- | The packet's lists of workers, each its title and its rows.
workerLines :: IORef World -> IO [Text]
workerLines world = do
    out <- called world ["resume"]
    pure (foldMap (`listed` out) ["open workers", "lost at a restart"])
  where
    listed title out = case linesFrom title out of
        [] -> []
        heading : rest -> heading : takeWhile (Text.isPrefixOf "  ") rest

{- | A 10x run with each fact of the packet: a goal, a session, a child that
handed back, two snapshots of one path, a URL, notes under two topics, an
open question, a ruling, a question forwarded to the user, a move, a
handover and a decision made without the user. The run's id.
-}
packedRun :: IORef World -> IO Text
packedRun world = do
    inSession world "s1"
    withOrigin world "git@github.com:o/r.git"
    tenX <-
        tenXAtFanOutBy
            world
            ["--goal", "Ship the resume packet"]
            [plainTask "t1" [], plainTask "t2" ["t1"]]
    _ <- hook world "resume" sessionStart
    packedTasks world tenX
    packedItems world
    packedQuestions world
    packedRecords world tenX
    addWorktree world "/work2"
    succeeds world ["move", "/work2"]
    atWorktree world "/work2"
    removeFile world "/work/plan.md"
    later world 90
    succeeds world $
        ["handover", "--reason", "context", "--summary", "half"]
            <> ["--next", "merge t1", "--next", "spawn t2", "--reviewed"]
    editLog world (appendSpan "Explore" . appendSpan "engineer")
    decide world Important "Kept SQLite, a server adds a service"
    pure tenX

-- | The 10x's tasks: one handed back by its child run, one based on an epic.
packedTasks :: IORef World -> Text -> IO ()
packedTasks world tenX = do
    child <- childRun world tenX "/child" "t1"
    atWorktree world "/work"
    later world 90
    handback <-
        stateIn
            world
            (encodeUtf8 ("READY https://github.com/o/r/pull/3\nRun: " <> child <> "\n"))
            ["handback", "engineer"]
    _ <- succeeded handback
    for_
        [ ["epic", "open", "limits", "--repo", "o/r", "--branch", "epic/limits"]
        , ["task", "change", "t2", "--base", "on_epic:limits"]
        , ["record", "task", "head", "t1", Text.replicate 4 "0123456789"]
        , ["epic", "ready", "limits", "--pr", "https://github.com/o/r/pull/40"]
        ]
        (called world)

-- | Two snapshots of one path, a URL and notes under two topics.
packedItems :: IORef World -> IO ()
packedItems world = do
    for_ ["v1\n", "v2\n"] $ \text -> do
        putFile world "/work/plan.md" text
        succeeds world ["artifact", "plan.md", "--kind", "plan", "--tier", "core"]
    succeeds world (issue "ticket" Useful)
    succeeds
        world
        ["note", "--tier", "useful", "--topic", "traps", "the", "cache", "is", "cold"]
    later world 90
    succeeds
        world
        ["note", "--tier", "useful", "--topic", "live", "CI", "is", "slow"]

-- | An open question, a ruling and a question forwarded to the user.
packedQuestions :: IORef World -> IO ()
packedQuestions world = do
    succeeds world ["ask", "--kind", "Design", "which", "store?"]
    picked <- askedQId world ["--kind", "Pick", "which", "lib?"]
    succeeds
        world
        ["rule", picked, "--answer", "zod", "--why", "already used", "--cost", "none"]
    forwarded <- askedQId world ["--kind", "Scope", "ship", "t2", "too?"]
    succeeds world ["forward", forwarded]

-- | Goals, one replaced, a rule, needs of the user, one met, and two stopgaps.
packedRecords :: IORef World -> Text -> IO ()
packedRecords world tenX = do
    first <- nextSeq world
    let line n = tshow (first + n)
    for_
        [ ["record", "instructed", "goal", "ship the packet"]
        , ["record", "instructed", "goal", "ship the packet today", "--replaces", line 0]
        , ["record", "instructed", "rule", "never push \"main\"\nask first"]
        , ["record", "user_needed", "rotate the deploy key"]
            <> ["--blocks", "t2", "--url", "https://github.com/o/r/settings/keys"]
        , ["record", "user_needed", "approve the budget"]
        , ["record", "user_needed", tenX <> ":" <> line 4, "--done"]
        , ["record", "stopgap", "deploy.region", "\"eu\"", "--reason", "no typed row"]
        ,
            [ "record"
            , "stopgap"
            , "cache.ttl"
            , "30"
            , "--task"
            , "t2"
            , "--reason"
            , "no typed row"
            ]
        ]
        (called world)

{- | An engineer run with an item of each tier: core notes and a plan, a
core download too large to store, BIG; a useful note
and a BIG research file; an archived note and URL; a span that ended before
the handover and one after it.
-}
tieredRun :: IORef World -> IO Text
tieredRun world = do
    run <- tieredUntilHandover world
    succeeds world (reviewedHandover "half")
    researched world
    pure run

-- | 'tieredRun' up to its handover; the run's id.
tieredUntilHandover :: IORef World -> IO Text
tieredUntilHandover world = do
    run <- startedIn world ["--goal", "ship the packet"]
    putFile world "/work/plan.md" "the plan\nstep two\n"
    putFile world "/work/dump.bin" (Text.replicate 1048577 "x")
    putFile world "/work/research-ci.md" (Text.replicate 48000 "r")
    for_
        [ ["note", "--tier", "core", "--topic", "design", "pick zod"]
        , ["note", "--tier", "useful", "--topic", "traps", "the cache is cold"]
        , ["note", "--tier", "archive", "--topic", "old", "an old guess"]
        , ["artifact", "plan.md", "--kind", "plan", "--tier", "core"]
        , ["artifact", "dump.bin", "--kind", "download", "--tier", "core"]
        , ["artifact", "research-ci.md", "--kind", "research", "--tier", "useful"]
        , issue "issue" Archive
        ]
        (called world)
    researched world
    pure run

-- | A researcher's span, started and ended with its hand-back.
researched :: IORef World -> IO ()
researched world = do
    started <- SpanId . fromIntegral <$> nextSeq world
    editLog world (appendEvent (ended started) . appendSpan "researcher")
  where
    ended started =
        OfEngine
            ( SpanEnded
                started
                (WithHandback (Told ReadyWord) "found the cause")
                unreported
                Nothing
            )

{- | A run with digests of a core plan, a useful log and an archived one:
one fresh, one re-snapshotted at the handover and still fresh, one stale, as
the log was snapshotted again at the handover, and one the archive counts.
-}
digestRun :: IORef World -> IO Text
digestRun world = do
    run <- startedIn world ["--goal", "digest the logs"]
    putFile world "/work/plan.md" "the plan\n"
    putFile world "/work/ci-logs.txt" (Text.replicate 48000 "l")
    putFile world "/work/old.log" "an old log\n"
    for_ ["plan-summary.md", "plan-digest.md", "ci-digest.md", "old-digest.md"] $ \path ->
        putFile world ("/work/" <> path) ("a digest of " <> Text.pack path <> "\n")
    plan <-
        registered world ["artifact", "plan.md", "--kind", "plan", "--tier", "core"]
    logs <-
        registered
            world
            ["artifact", "ci-logs.txt", "--kind", "research", "--tier", "useful"]
    old <-
        registered
            world
            ["artifact", "old.log", "--kind", "research", "--tier", "archive"]
    for_
        [ digest "plan-summary.md" plan Useful
        , digest "plan-digest.md" plan Archive
        , digest "ci-digest.md" logs Useful
        , digest "old-digest.md" old Useful
        ]
        (succeeds world)
    putFile world "/work/ci-logs.txt" (Text.replicate 48000 "m")
    putFile world "/work/plan-digest.md" "a newer digest of plan.md\n"
    succeeds world (reviewedHandover "half")
    pure run

-- | @state artifact@ of a digest: its path, the seq of its source, its tier.
digest :: Text -> Int -> Tier -> [Text]
digest path source tier =
    ["artifact", path, "--kind", "research", "--label", "digest"]
        <> ["--from", tshow source, "--tier", tierText tier]

-- | @state artifact@ of an issue, by its URL, under this kind and tier.
issue :: Text -> Tier -> [Text]
issue kind tier =
    ["artifact", "https://github.com/o/r/issues/7"]
        <> ["--kind", kind, "--tier", tierText tier]

-- | The run logs a decision its lead made without the user.
decide :: IORef World -> Weight -> Text -> IO ()
decide world weight =
    editLog world
        . appendEvent
        . decisionEvent
        . Decision Lead weight
        . knownVerbatim

-- | How the packet names the run's nth decision, when each line from here on is one.
decisionsAt :: IORef World -> IO (Int -> Text)
decisionsAt world = do
    run <- runOf world
    first <- nextSeq world
    pure (\n -> run <> ":" <> tshow (first + n - 1))

-- | The packet's section of the decisions made without the user.
decidedLines :: IORef World -> IO [Text]
decidedLines world =
    section . linesFrom "decided without" <$> called world ["resume"]
  where
    section out = take 1 out <> takeWhile (Text.isPrefixOf "  ") (drop 1 out)

-- | The seq the command logs at, once it succeeded.
registered :: IORef World -> [Text] -> IO Int
registered world argv = nextSeq world <* succeeds world argv

-- | The seq the run's next event is logged at.
nextSeq :: IORef World -> IO Int
nextSeq world = (+ 1) . length <$> logRows world

-- | What @state resume@ prints in this world, byte for byte.
packet :: IORef World -> IO Text
packet world = decodeUtf8Lenient . (.stdout) <$> state world ["resume"]

-- | A row of the list before a handover: its number, its tier and its digests' numbers.
data Listed = Listed {seq :: Int, tier :: Tier, digests :: [Int]}
    deriving stock (Eq, Show)

-- | The list's rows, of items with one digest at most.
listedRows :: [Text] -> [Listed]
listedRows printed =
    [ Listed (number n) tier (map number (drop 1 (Text.splitOn "(digest " line)))
    | line <- printed
    , "  " `Text.isPrefixOf` line
    , n : word : _ <- [Text.words line]
    , tier <- [minBound ..]
    , tierText tier == word
    ]
  where
    number = read . Text.unpack . Text.takeWhile isDigit

{- | The packet of a run whose packet takes several pages: the pages' bodies
joined, each without its page line, its last line and a title it repeats.
-}
wholePacket :: IORef World -> IO [Text]
wholePacket world = foldl' joined [] <$> pagesFrom world ["resume"]
  where
    joined before' page =
        before' <> case splitAt 1 (dropEnd1 (drop 1 page)) of
            (heading, body) | all (`elem` before') heading -> body
            (first, body) -> first <> body
    dropEnd1 = maybe [] fst . unsnoc

-- | The lines from the first one that starts so.
linesFrom :: Text -> [Text] -> [Text]
linesFrom prefix = dropWhile (not . Text.isPrefixOf prefix)

startsWithAny :: [Text] -> Text -> Bool
startsWithAny prefixes line = any (`Text.isPrefixOf` line) prefixes

-- | A tier's section of a packet: its title line, up to the next title.
tierOf :: Text -> [Text] -> [Text]
tierOf name out = case linesFrom (name <> " [") out of
    title : rest -> title : takeWhile (not . startsWithAny titles) rest
    [] -> []
  where
    titles = ["useful [", "archive [", "How to load:"]

{- | A packet's core, which has no title of its own: all before the useful
tier, the lines that open the packet included.
-}
coreOf :: [Text] -> [Text]
coreOf = takeWhile (not . Text.isPrefixOf "useful [")

-- | The line that says how large a packet's core is.
coreSizeOf :: [Text] -> [Text]
coreSizeOf = filter ("- Core is " `Text.isPrefixOf`)

{- | The first two words of each line that opens a part of a packet: no
indented line, none of a table and no blank one.
-}
titlesOf :: [Text] -> [Text]
titlesOf =
    map (Text.unwords . take 2 . Text.words)
        . filter (not . startsWithAny ["  ", "|"])
        . filter (not . Text.null)

-- | Every later call runs in the session @STATE_SESSION@ names.
inSession :: IORef World -> String -> IO ()
inSession world session =
    modifyIORef' world (\w -> w {env = Map.insert "STATE_SESSION" session w.env})
