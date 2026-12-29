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
    newWorld,
    nextPage,
    onGitHub,
    prUrl,
    putFile,
    removeFile,
    removeWorktree,
    reviewedHandover,
    runOf,
    saysAll,
    sessionStart,
    shouldRefuseWith,
    spawnResultOf,
    spawnedAs,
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
    withOrigin,
 )
import Control.Monad (when)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Data.Traversable (for)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Event (EngineEvent (Reopened, SpanEnded))
import Engine.Run.Stored.Event qualified as Event
import Engine.Run.Stored.Span (
    SpanEnding (..),
    TokenWord (..),
    Told (..),
    unreported,
 )
import Engine.Store.EventRow (EventRow)
import Engine.Store.Upcast (shipped)
import Hedgehog (Gen, annotateShow, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Api (
    Cost (..),
    Item (..),
    ItemRef (..),
    Span (..),
    itemLoad,
 )
import Processes.Handover.Api qualified as Load
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Processes.Hooks.Api (Called (..))
import Run.Codec (Decoded (..), decodeRow, eventRow)
import Run.Event (Event (OfEngine))
import Run.Testlib.Payload.Fixtures (dropping)
import Run.Testlib.RunGen (loadSteps)
import Shared.Show (utf8Bytes)
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileKind (..),
    FileRef (..),
    UrlKind (..),
    sha256Of,
    sizeOf,
 )
import Shared.Stored.Id (SpanId (..))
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
            (Gen.element [note, stored, unstored, url, spanned])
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
        "prints core in full, each useful item as a line with its cost and load command, the archive as a count, BIG items and the core over its budget"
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
        "runs the demote line as printed, and the next packet lists the item under useful"
        $ \world -> do
            _ <- tieredRun world
            out <- called world ["resume"]
            let demotes =
                    [ Text.words . snd . Text.breakOn "state retier" $ row
                    | row <- drop 1 (linesFrom "core is over" out)
                    , "state retier" `Text.isInfixOf` row
                    ]
            case demotes of
                ["state" : argv] -> do
                    succeeds world argv
                    after <- called world ["resume"]
                    ( filter (Text.isInfixOf "dump.bin") (tierOf "useful" after)
                        , filter (Text.isPrefixOf "core is over") after
                        )
                        `shouldSatisfy` (\(useful, over) -> length useful == 1 && null over)
                other -> fail ("one demote line, not " <> show other)

    it
        "refuses an unreviewed context handover, showing the index its successor loads: a changed file's new bytes, the span before it archived, and its own command with --reviewed"
        $ \world -> do
            _ <- tieredUntilHandover world
            putFile world "/work/plan.md" "the plan\nstep two, revised\n"
            ran <- state world (unreviewedHandover "it's half\ndone")
            pure (golden "handover/review.txt" (Text.unlines ran.err))

    it
        "says on an unreviewed context handover's first line that the run is not handed over until --reviewed"
        $ \world -> do
            _ <- tieredUntilHandover world

            ran <- state world (unreviewedHandover "half done")

            take 1 ran.err
                `shouldSatisfy` \case
                    [line] -> saysAll ["not handed over yet", "--reviewed"] line
                    _ -> False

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
                               , "research " <> run <> ":38"
                               , "core is"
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

    it
        "names a fleet run's open goals, each with its archive command, when it refuses a retier"
        $ \world -> do
            _ <- startedIn world ["--flow", "fleet", "--goal", "first"]
            for_
                [["goal", "second"], ["goal", "third"]]
                (\said -> called world (["record", "instructed"] <> said))
            succeeds world ["retier", "3", "--tier", "archive"]

            aGoal <- state world ["retier", "2", "--tier", "useful"]
            noItem <- state world ["retier", "99", "--tier", "archive"]

            (aGoal.code, take 1 aGoal.err, noItem.code, take 1 noItem.err)
                `shouldBe` ( 2
                           ,
                               [ "state retier: item 2 - it is a goal, and a fleet run's goal goes to archive first"
                               ]
                           , 2
                           ,
                               [ "state retier: item 99 - the run logged no live note, artifact or goal in force at this seq: none, or one voided or replaced. A goal goes to archive first"
                               ]
                           )
            filter ("--tier archive" `Text.isInfixOf`) aGoal.err
                `shouldBe` ["fix: state retier 2 --tier archive"]
            filter ("--tier archive" `Text.isInfixOf`) noItem.err
                `shouldBe` [ "fix: state retier 4 --tier archive  # a goal in force"
                           , "fix: state retier 2 --tier archive  # a goal in force"
                           ]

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

                printed <- pagesOf world ["resume"]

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

            printed <- pagesOf world ["resume"]

            [ Text.unwords (take 3 (Text.words title))
              | _ : title : row : _ <- printed
              , "  digest" `Text.isPrefixOf` row
              ]
                `shouldBe` ["plan 00010203:" <> tshow plan <> " /work/plan.md"]

        it "changes no page for what is logged after its point" $ \world -> do
            _ <- longRun world
            before' <- pagesOf world ["resume"]
            first <- called world ["resume"]
            succeeds world ["note", "--tier", "core", "--topic", "late", "a late note"]

            rest <- pagesOf world (nextPage first)

            first : rest `shouldBe` before'

        it "logs nothing, also while a subagent of the lead runs it" $ \world -> do
            inSession world "s1"
            run <- longRun world
            hookSucceeds world "spawn" (spawnedAs "Explore" "a1")
            hookSucceeds world "begin" (agentStartedAs "Explore" "a1")
            rows <- logRows world

            hookSucceeds world "route" $
                stateCallFrom (subagentOf "Explore" "a1") ("state resume " <> run)
            _ <- pagesOf world ["resume", run]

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
                    `shouldRefuseWith` [ "state resume: the packet has no page "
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
        "shows, refusing an unreviewed context handover, the index state resume prints once it is taken"
        $ \_ -> hedgehog $ do
            ops <- forAll genOps
            changed <- forAll Gen.bool
            (world, _) <- evalIO (loggedRun ops)
            -- A plan registered before is registered again by the handover.
            evalIO (when changed (putFile world "/work/plan.md" "changed"))
            refused <- evalIO (state world (unreviewedHandover "s"))
            _ <- evalIO (called world handover)
            resumed <- evalIO (called world ["resume"])
            (refused.code, indexOf refused.err) === (2, indexOf resumed)
  where
    form = "a page is <n>@<seq>: its number and a line's number in the log, both from 1"
    lastLine = maybe [] (pure . snd) . unsnoc
    indexOf =
        dropWhileEnd Text.null
            . takeWhile (not . startsWithAny ["fix: ", "How to load:"])
            . linesFrom "handover "
    runOfHeader = map (Text.takeWhile (/= ',')) . take 1
    noteLines = filter ("note \"traps\"" `Text.isInfixOf`)
    handover = reviewedHandover "s"
    sinceLines =
        takeWhile (startsWithAny ["  ", "since"]) . linesFrom "since the handover"

{- | One write a generated log is made of: 'Later' notes after the clock
moved on, 'Voided' notes and voids the note at once.
-}
data Op = Note Text | Link | Ask | HandOver | Gap | Later | Voided | File
    deriving stock (Show)

genOps :: Gen [Op]
genOps =
    Gen.list (Range.linear 0 12) . Gen.choice $
        (Note <$> Gen.element ["traps", "live"])
            : map pure [Link, Ask, HandOver, Gap, Later, Voided, File]

-- | A fresh world whose run logged these writes in one session, and its rows.
loggedRun :: [Op] -> IO (IORef World, [EventRow])
loggedRun ops = do
    world <- newWorld
    inSession world "s1"
    -- A handover needs the run's goal.
    _ <- startedIn world ["--goal", "ship the fix"]
    for_ (zip [1 ..] ops) (uncurry (written world))
    (world,) <$> logRows world

{- | This write, at its place among the run's writes. The place is a
question's text, so each question is asked once.
-}
written :: IORef World -> Int -> Op -> IO ()
written world place = \case
    Note topic -> succeeds world ["note", "--tier", "useful", "--topic", topic, "a", "note"]
    Link -> succeeds world (issue "ticket" Useful)
    Ask -> succeeds world ["ask", "--kind", "Design", "question", tshow place]
    HandOver -> succeeds world (reviewedHandover "s")
    Gap -> succeeds world ["record", "gap", "--source", "harness", "a", "gap"]
    Later -> do
        later world 61
        succeeds world ["note", "--tier", "useful", "--topic", "live", "later"]
    Voided -> do
        noted <-
            registered world ["note", "--tier", "useful", "--topic", "traps", "wrong"]
        succeeds world ["void", tshow noted, "noted", "in", "error"]
    File -> do
        putFile world "/work/plan.md" (tshow place)
        succeeds world ["artifact", "plan.md", "--kind", "plan", "--tier", "core"]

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

{- | A 10x run with each fact of the packet: a goal, a session, a child that
handed back, two snapshots of one path, a URL, notes under two topics, an
open question, a ruling, a question forwarded to the user, a move and a
handover. The run's id.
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
core download too large to store, BIG and over core's budget; a useful note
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

-- | The seq the command logs at, once it succeeded.
registered :: IORef World -> [Text] -> IO Int
registered world argv = nextSeq world <* succeeds world argv

-- | The seq the run's next event is logged at.
nextSeq :: IORef World -> IO Int
nextSeq world = (+ 1) . length <$> logRows world

-- | What @state resume@ prints in this world, byte for byte.
packet :: IORef World -> IO Text
packet world = decodeUtf8Lenient . (.stdout) <$> state world ["resume"]

{- | What this @state resume@ prints, then what each command under a page
prints, up to the last page.
-}
pagesOf :: IORef World -> [Text] -> IO [[Text]]
pagesOf world argv = do
    page <- called world argv
    (page :) <$> case nextPage page of
        [] -> pure []
        next -> pagesOf world next

{- | The packet of a run whose packet takes several pages: the pages' bodies
joined, each without its page line, its last line and a title it repeats.
-}
wholePacket :: IORef World -> IO [Text]
wholePacket world = foldl' joined [] <$> pagesOf world ["resume"]
  where
    joined before' page =
        before' <> case splitAt 1 (dropEnd1 (drop 1 page)) of
            (heading, body) | all (`elem` before') heading -> body
            (first, body) -> first <> body
    dropEnd1 = maybe [] fst . unsnoc

-- | A run whose packet takes several pages: its id.
longRun :: IORef World -> IO Text
longRun world = do
    run <- startedIn world ["--goal", "ship the packet"]
    succeeds
        world
        ["note", "--tier", "core", "--topic", "long", Text.replicate 60000 "n"]
    pure run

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
