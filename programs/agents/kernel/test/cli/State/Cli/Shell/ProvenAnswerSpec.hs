-- | @state answer --quote@ by chief over the doubles: its own answer, on proof.
module State.Cli.Shell.ProvenAnswerSpec (spec) where

import Control.Monad (void)
import Data.Entity.Event (EventRow (..))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.List.NonEmpty (nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Doubles.Log (Access (Writable), withAccess)
import Numeric.Natural (Natural)
import State.Cli.Shell.World
import State.Review.Finding (lineFrom)
import State.Review.Fixtures (path)
import State.Review.Verification (Quote (..))
import State.Run.Ask (Reply (Chose))
import State.Run.Event (
    Branch (..),
    Decider (..),
    Envelope (..),
    Event (Answered, Instructed, SpanEnded),
    Proof (..),
    ProofSource (..),
    parseRunId,
 )
import State.Step.Artifact (parseNonBlank, parseRepo)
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
spec = describe "chief's own answer on proof over the doubles" $ before newWorld $ do
    for_ ["Pick", "Design", "Scope"] $ \kind ->
        it ("records a " <> Text.unpack kind <> " answer on the user's own words") $ \world -> do
            qid <- launchedAsking world kind
            opined world qid ("READY " <> qid <> " A\nThe rule says so.\n")

            ran <- state world (onUsersWords qid)

            source <- InstructedLine <$> lastSeq world isInstructed
            proof <- proofOf world source "sqlite"
            (ran.code, ran.err) `shouldBe` (0, [])
            ran.out `shouldSatisfy` any (Text.isInfixOf userRule)
            answersIn world otherNotes `shouldReturn` [(Chose "A", ByProof proof)]

    it "records an answer on a line of a file at origin's main, wherever HEAD is" $ \world -> do
        qid <- launchedAsking world "Design"
        opined world qid ("READY " <> qid <> " A\n")

        ran <- state world (onFile qid)

        proof <-
            proofOf
                world
                ( RepoFile
                    (fromJust (parseRepo "acme/widget"))
                    (headOf 5)
                    (path "docs/rules.md")
                    (fromJust (lineFrom 2))
                )
                "use sqlite"
        (ran.code, ran.err) `shouldBe` (0, [])
        ran.out `shouldSatisfy` any (Text.isInfixOf "We use sqlite, always.")
        answersIn world otherNotes `shouldReturn` [(Chose "A", ByProof proof)]

    it
        "logs nothing for the same command again, though the proof is no longer there"
        $ \world -> do
            qid <- launchedAsking world "Design"
            opined world qid ("READY " <> qid <> " A\n")
            _ <- succeeded =<< state world (onFile qid)
            mainHolds world "All gone.\n"
            before' <- rowsOfBoth world

            again <- state world (onFile qid)

            after' <- rowsOfBoth world
            (again.code, after' == before') `shouldBe` (0, True)
            again.out `shouldSatisfy` any (Text.isPrefixOf "recorded already: ")

    it "gives the child that asked the same decider" $ \world -> do
        qid <- askedByChild world
        opined world qid ("READY " <> qid <> " A\n")

        ran <- state world (onUsersWords qid)

        root <- answersIn world otherNotes
        (ran.code, map fst root) `shouldBe` (0, [Chose "A"])
        answersIn world midNotes `shouldReturn` root

    it "finishes, by the same command, a walk down that a crash cut short" $ \world -> do
        qid <- askedByChild world
        opined world qid ("READY " <> qid <> " A\n")
        storeDownFor world midNotes
        cut <- state world (onUsersWords qid)
        cutShort <- (,) <$> answersIn world otherNotes <*> answersIn world midNotes
        modifyIORef' world (\w -> w {runs = withAccess Writable w.runs})

        again <- state world (onUsersWords qid)

        root <- answersIn world otherNotes
        (cut.code, again.code, length (fst cutShort), snd cutShort)
            `shouldBe` (0, 0, 1, [])
        root `shouldBe` fst cutShort
        answersIn world midNotes `shouldReturn` root

    for_ [("Confirm", "Confirm"), ("Security", "Security"), ("Stuck", "Stuck")] $
        \(kind, named) ->
            it ("refuses a question of kind " <> Text.unpack kind) $ \world -> do
                qid <- launchedAsking world kind
                opined world qid ("READY " <> qid <> " A\n")
                refusesAll
                    world
                    ("holds it as " <> named <> ", a kind only the user answers")
                    (drop 1 (onUsersWords qid))

    it "refuses a question its run raised to security" $ \world -> do
        _ <- launchedAsking world "Design"
        qid <- inChild world $ do
            fact <- askedQId world ["--kind", "Fact", "which", "store?"]
            fact <$ (succeeded =<< state world ["forward", fact, "--raise", "security"])
        byItsAgent world ["forward", qid]
        opined world qid ("READY " <> qid <> " A\n")
        refusesAll
            world
            "holds it as Security, a kind only the user answers"
            (drop 1 (onUsersWords qid))

    it "refuses a Fact, which only a child run holds" $ \world -> do
        _ <- launchedAsking world "Design"
        qid <- inChild world (askedQId world ["--kind", "Fact", "which", "store?"])
        opined world qid ("READY " <> qid <> " A\n")
        refusesAll world "it was not handed up to the user" (drop 1 (onUsersWords qid))

    it "refuses a question of a run chief did not start" $ \world -> do
        qid <- askingUnlaunched world "Design"
        opined world qid ("READY " <> qid <> " A\n")
        refusesAll
            world
            "its run was not started by an agent chief launched"
            (drop 1 (onUsersWords qid))

    for_ opinions $ \(name, why, opine) ->
        it ("refuses " <> name) $ \world -> do
            qid <- launchedAsking world "Design"
            opine world qid
            refusesAll world why (drop 1 (onUsersWords qid))

    for_ quotes $ \(name, why, given, claim) ->
        it ("refuses " <> name) $ \world -> do
            qid <- launchedAsking world "Design"
            opined world qid ("READY " <> qid <> " A\n")
            given world
            refusesAll world why ((qid <> " A") : claim)

    for_ closed $ \(name, why, given) ->
        it ("refuses a question " <> name) $ \world -> do
            qid <- launchedAsking world "Design"
            opined world qid ("READY " <> qid <> " A\n")
            given world qid
            refusesAll world why (drop 1 (onUsersWords qid))

    for_
        [
            ( "origin does not answer"
            , \w -> w {originBranches = []}
            )
        ,
            ( "main's tip does not fetch"
            , \w -> w {originTips = [(Branch "main", headOf 7)]}
            )
        ]
        $ \(name, down) ->
            it ("is an outage when " <> name <> ", and logs nothing") $ \world -> do
                qid <- launchedAsking world "Design"
                opined world qid ("READY " <> qid <> " A\n")
                modifyIORef' world down
                before' <- rowsOfBoth world

                ran <- state world (onFile qid)

                after' <- rowsOfBoth world
                (ran.code, ran.out, after' == before') `shouldBe` (1, [], True)
                ran.err `shouldSatisfy` any (Text.isInfixOf "origin's main could not be read")
  where
    opinions =
        [ ("with no opinion", noOpinion, \_ _ -> pure ())
        ,
            ( "an opinion that names another question's text"
            , noOpinion
            , \world qid ->
                opinedOn
                    world
                    ("Question " <> qid <> ": which cache?\n")
                    ("READY " <> qid <> " A\n")
            )
        ,
            ( "an UNSURE opinion"
            , disagrees
            , \world qid -> opined world qid ("UNSURE " <> qid <> "\n")
            )
        ,
            ( "an opinion for another option"
            , disagrees
            , \world qid -> opined world qid ("READY " <> qid <> " B\n")
            )
        ,
            ( "an opinion whose line 1 is malformed"
            , disagrees
            , \world qid -> opined world qid ("I would pick A.\nREADY " <> qid <> " A\n")
            )
        ]
    noOpinion = "no second-opinion agent has handed back on it"
    disagrees = "a second opinion does not agree, its line 1: "

    quotes =
        [
            ( "a quote the user never said"
            , "among the user's own words in chief's run"
            , \_ -> pure ()
            , ["--quote", "postgres"]
            )
        ,
            ( "a quote only in the launched run's goal"
            , "among the user's own words in chief's run"
            , \world -> do
                atWorktree world "/other"
                _ <-
                    succeeded =<< state world ["record", "instructed", "goal", "ship the parser"]
                atWorktree world "/work"
            , ["--quote", "ship the parser"]
            )
        ,
            ( "a quote only in the opinion's brief"
            , "among the user's own words in chief's run"
            , \_ -> pure ()
            , ["--quote", "Judge it alone"]
            )
        ,
            ( "a quote not in its file"
            , "in docs/rules.md on origin's main"
            , \_ -> pure ()
            , ["--quote", "postgres", "--file", "docs/rules.md"]
            )
        ,
            ( "a quote only in a local commit"
            , "in docs/rules.md on origin's main"
            , \_ -> pure ()
            , ["--quote", "local only", "--file", "docs/rules.md"]
            )
        ,
            ( "a quote of a file main lacks"
            , "in docs/none.md on origin's main"
            , \_ -> pure ()
            , ["--quote", "use sqlite", "--file", "docs/none.md"]
            )
        ,
            ( "a file in another repo's worktree"
            , "is not its run's repo, acme/widget"
            , \world -> withOrigin world "https://github.com/acme/gadget"
            , ["--quote", "use sqlite", "--file", "docs/rules.md"]
            )
        ,
            ( "a file when the run's worktree is gone"
            , "its run's worktree is gone: /other"
            , \world -> removeWorktree world "/other"
            , ["--quote", "use sqlite", "--file", "docs/rules.md"]
            )
        ]

    closed =
        [
            ( "its agent parked"
            , "it is parked: no answer yet, on purpose"
            , \world qid -> byItsAgent world ["answer", qid, "--park", "after the release"]
            )
        ,
            ( "the user answered"
            , "it waits for no answer: its run holds \"B\""
            , \world qid -> void (succeeded =<< state world ["answer", qid <> " B", "--said", "B"])
            )
        ]

userRule :: Text
userRule = "sqlite for every store, always"

onUsersWords, onFile :: Text -> [Text]
onUsersWords qid = ["answer", qid <> " A", "--quote", "sqlite"]
onFile qid =
    ["answer", qid <> " A", "--quote", "use sqlite", "--file", "docs/rules.md"]

{- | Chief leads @/work@ and logged the user's rule. The agent it launched, of
session @s2@, asks the user a question of this kind from @/other@. Its qid.
-}
launchedAsking :: IORef World -> Text -> IO Text
launchedAsking world kind = do
    qid <- askingUnlaunched world kind
    qid <$ launched world

-- | 'launchedAsking', but chief logged no launch of the session.
askingUnlaunched :: IORef World -> Text -> IO Text
askingUnlaunched world kind = do
    withOrigin world "https://github.com/acme/widget"
    mainHolds world "# Rules\nWe use sqlite, always.\n"
    chiefSaysRule world
    exported world "STATE_SESSION" "s2"
    qid <-
        inOtherRun world $
            askedQId world ["--kind", kind, "--to", "user", "which", "store?"]
    qid <$ sessionExported world

chiefSaysRule :: IORef World -> IO ()
chiefSaysRule world = do
    _ <- chiefOf world
    _ <- succeeded =<< state world ["record", "instructed", "rule", userRule]
    pure ()

launched :: IORef World -> IO ()
launched world =
    ()
        <$ (succeeded =<< state world (replacing "--session" "s2" (launchOf "the parser")))

-- | Origin's main holds this rules file. The repo's own HEAD, ahead of it, holds another.
mainHolds :: IORef World -> Text -> IO ()
mainHolds world text = modifyIORef' world $ \w ->
    w
        { originTips = [(Branch "main", headOf 5)]
        , committed =
            [ ((headOf 5, "docs/rules.md"), text)
            , ((headOf 0, "docs/rules.md"), "local only\n")
            ]
        }

-- | A Design question a child of the launched run asked, which that run forwarded to the user.
askedByChild :: IORef World -> IO Text
askedByChild world = do
    _ <- launchedAsking world "Design"
    qid <- inChild world (askedQId world ["--kind", "Design", "which", "store?"])
    qid <$ byItsAgent world ["forward", qid]

-- | These calls in a run the launched run starts as its child; later calls are chief's again.
inChild :: IORef World -> IO a -> IO a
inChild world calls = do
    root <-
        maybe (fail "no launched run") (pure . (.runId) . NonEmpty.head) . nonEmpty
            =<< logRowsIn world otherNotes
    exported world "STATE_SESSION" "s2"
    addWorktree world midWorktree
    atWorktree world midWorktree
    _ <- startedIn world ["--notes", Text.pack midNotes, "--parent", root]
    done <- calls
    sessionExported world
    done <$ atWorktree world "/work"

-- | The launched run's own agent runs this in its session.
byItsAgent :: IORef World -> [Text] -> IO ()
byItsAgent world argv = do
    atWorktree world "/other"
    exported world "STATE_SESSION" "s2"
    _ <- succeeded =<< state world argv
    sessionExported world
    atWorktree world "/work"

-- | A second opinion chief asked on the question, as asked, hands back this.
opined :: IORef World -> Text -> Text -> IO ()
opined world qid =
    opinedOn world ("Question " <> qid <> ": which store?\nJudge it alone.\n")

-- | A second opinion spawned with this prompt hands back this.
opinedOn :: IORef World -> Text -> Text -> IO ()
opinedOn world prompt report = do
    _ <- succeeded =<< hook world "spawn" (spawnedWith "second-opinion" "o1" prompt)
    _ <- succeeded =<< hook world "bind" (spawnResultOf "second-opinion" "o1")
    _ <-
        succeeded =<< hook world "handback" (handedBackBy "second-opinion" "o1" report)
    pure ()

-- | The proof of this quote from this source, by the opinion chief's run logged last.
proofOf :: IORef World -> ProofSource -> Text -> IO Proof
proofOf world foundIn quote = do
    chief <- fromJust . parseRunId <$> runOf world
    opinion <- lastSeq world isEnd
    pure (Proof chief foundIn (Quote (fromJust (parseNonBlank quote))) opinion)
  where
    isEnd = \case
        SpanEnded {} -> True
        _ -> False

isInstructed :: Event -> Bool
isInstructed = \case
    Instructed {} -> True
    _ -> False

-- | The seq of the last line of chief's run that holds such an event.
lastSeq :: IORef World -> (Event -> Bool) -> IO Natural
lastSeq world holds =
    logged world >>= \run -> case [line.seq | line <- run, holds line.event] of
        [] -> fail "no such line in chief's run"
        seqs -> pure (last seqs)

-- | The answers the run of these notes logged, and who decided each.
answersIn :: IORef World -> FilePath -> IO [(Reply, Decider)]
answersIn world dir =
    ( \run -> [(reply, decider) | Envelope {event = Answered _ reply _ decider} <- run]
    )
        <$> loggedIn world dir
