-- | @state chief merge@ over the doubles: what is merged, what is not, and what chief is told.
module State.Cli.Shell.ChiefMergeSpec (spec) where

import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Doubles.Git (Trees (..))
import Doubles.GitHubPulls (GitHub (..))
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effects.Clock (Clock, sleep)
import Effects.Gh (Gh (..))
import Effects.Git (DiffShape (..), Reapply (..))
import Effects.Sessions (SessionState (..))
import Hedgehog (PropertyT, cover, evalIO, forAll, forAllWith, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import State.MergedTree (Merged (Clean), TreeId (..))
import State.MergedTree qualified as Tree
import State.Protocol.Pull hiding (PullState (..))
import State.Protocol.PullGen (
    approval,
    approvedSha,
    approver,
    at,
    check,
    genApprovable,
    mainSha,
    repo,
    says,
 )
import State.Run.Event (Envelope (event), Event (Noted), SessionId (..))
import State.Run.RunGen (plainTask)
import State.Step.Artifact (Branch (..), Sha (..), shaText)
import System.Exit (ExitCode (..))
import Test.Hspec (
    Spec,
    before,
    beforeWith,
    describe,
    it,
    shouldBe,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "state chief merge over the doubles" $ before newWorld $ do
    it
        "merges an approved PR whose head is the approved commit, and prints the snapshot"
        $ \world -> do
            approvedAsIs world

            ran <- merge world []

            (ran.code, take 1 ran.out, kinds (drop 1 ran.out))
                `shouldBe` (0, ["merged " <> prUrl <> " " <> shaText approvedSha], ["merged", "snapshot"])
            isMerged world >>= (`shouldBe` True)

    it "prints what the approver wrote at the approval or later" $ \world -> do
        approvedAsIs world
        change
            world
            ( onOpen
                ( \o ->
                    o
                        { said =
                            [ Said (Just approver) (at 200) Nothing ["Ship it"]
                            , Said (Just repo.viewer) (at 201) Nothing ["Yes"]
                            ]
                        }
                )
            )

        ran <- merge world []

        (ran.code, ran.out) `shouldSatisfy` \(code, out) -> code == 0 && "> Ship it" `elem` out

    it "is harmless the second time" $ \world -> do
        approvedAsIs world
        first' <- merge world []
        second' <- merge world []
        (first'.code, second'.code, second'.out) `shouldBe` (0, 0, first'.out)

    it "says a PR is merged once a run logged so, whatever GitHub shows" $ \world -> do
        approvedAsIs world
        atWorktree world "/ten"
        _ <- tenXAtFanOutBy world ["--notes", "/ten-notes"] [plainTask "t1" []]
        _ <- succeeded =<< state world ["record", "task", "t1", "merged", prUrl]
        change world (\hub -> hub {pulls = Map.empty})

        ran <- merge world []

        (ran.code, take 1 ran.out, kinds (drop 1 ran.out))
            `shouldBe` (0, ["merged " <> prUrl <> ", as a run logged"], ["snapshot"])

    -- The world is shared by the property's cases: each runs in copies of it.
    beforeWith approvedHere $ it "merges exactly what watch prints as approved, a changed head once judged" $ \world ->
        hedgehog (evalIO (readIORef world) >>= mergesAsWatched)

    describe "merges nothing" $ do
        for_
            [ ("with a red check", onOpen (\o -> o {checks = [check "ci-ok" Failed]}))
            , ("in conflict", onOpen (\o -> o {mergeability = Conflicted}))
            , ("not approved", onOpen (\o -> o {opinions = []}))
            ,
                ( "with changes requested"
                , onOpen (\o -> o {opinions = [approval {verdict = WantsChanges}]})
                )
            , ("in draft", onPull InDraft)
            , ("closed", onPull ClosedUnmerged)
            , ("into another branch", onPull (BasedOn (Branch "epic/x")))
            , ("GitHub does not show", \hub -> hub {pulls = Map.empty})
            ]
            $ \(name, changed') -> it ("of a PR " <> name) $ \world -> do
                approvedAsIs world
                change world changed'
                ran <- merge world []
                merged' <- isMerged world
                (ran.code, merged') `shouldBe` (2, False)

        it "when GitHub does not answer" $ \world -> do
            approvedAsIs world
            change world (\hub -> hub {down = Just "HTTP 502"})
            ran <- merge world []
            merged' <- isMerged world
            (ran.code, merged') `shouldBe` (1, False)

        it "of a PR no run handed over" $ \world -> do
            approvedAsIs world
            ran <- state world ["chief", "merge", "https://github.com/o/r/pull/9"]
            ran.code `shouldBe` 2

        it "for a session that is not chief" $ \world -> do
            approvedAsIs world
            exported world "STATE_SESSION" "s2"
            ran <- merge world []
            merged' <- isMerged world
            (ran.code, merged') `shouldBe` (2, False)

        it "when the change cannot be read" $ \world -> do
            approvedAsIs world
            pushed world
            ran <- merge world []
            merged' <- isMerged world
            (ran.code, merged') `shouldBe` (1, False)

    describe "a head pushed since the approval" $ do
        it "merges at once when it only took main in" $ \world -> do
            pushedAs world (Clean headTree)
            ran <- merge world []
            merged' <- isMerged world
            (ran.code, merged', ran.err) `shouldBe` (0, True, [])

        for_
            [ ("changed", Clean (TreeId "a1"))
            , ("in conflict with main", Tree.Conflicted (TreeId "a1"))
            ]
            $ \(name, tree) -> it ("is asked about when " <> name <> ", then merges once judged") $ \world -> do
                pushedAs world tree
                asked <- merge world []
                unmerged <- isMerged world
                (asked.code, unmerged) `shouldBe` (2, False)
                Text.unlines asked.err `shouldSatisfy` Text.isInfixOf " f | 1 +"

                judged <- merge world judgement
                again <- merge world judgement

                (judged.code, again.code) `shouldBe` (0, 0)
                notesOf world >>= (`shouldBe` [judgedText])

        it "is refused when another head was judged" $ \world -> do
            pushedAs world (Clean (TreeId "a1"))
            ran <- merge world ["--judged", shaText (Sha (Text.replicate 40 "e")), "fine"]
            merged' <- isMerged world
            (ran.code, merged') `shouldBe` (2, False)

    describe "a merge GitHub does not confirm" $ do
        for_
            [ ("whose head moved after the read", id)
            , ("that merged at another head", onPull (MergedAt (at 300)))
            ]
            $ \(name, meanwhile) -> it ("fails, one " <> name) $ \world -> do
                approvedAsIs world
                plan world [(1, meanwhile . onHead newHead)]
                code <- inWorld world (slowMerge (Shell.main ["chief", "merge", prUrl]))
                code `shouldBe` ExitFailure 1

        it "fails when gh says it is done and the PR is open" $ \world -> do
            approvedAsIs world
            code <- inWorld world (idleMerge (Shell.main ["chief", "merge", prUrl]))
            code `shouldBe` ExitFailure 1

-- | 'approvedAsIs', in a worktree of the PR's repository.
approvedHere :: IORef World -> IO (IORef World)
approvedHere world =
    world <$ (withOrigin world "https://github.com/o/r.git" *> approvedAsIs world)

-- | Whatever GitHub, the sessions and git tell, in this world of an approved PR.
mergesAsWatched :: World -> PropertyT IO ()
mergesAsWatched approvedWorld = do
    (facts, open) <- forAll genApprovable
    inTheWay <-
        forAllWith
            (show . map fst)
            (Gen.list (Range.linear 0 2) (Gen.element obstacles))
    (_, changed, headed) <-
        forAllWith (\(name, _, _) -> show name) (Gen.element heads)
    judged <- forAll Gen.bool
    let github = onPull (UpForMerge open) approvedWorld.github {facts}
        given = foldr snd (headed approvedWorld {github}) inTheWay
        head' = foldMap (shaText . (.head)) (Map.lookup 1 given.github.pulls)
        judgement' = if judged then ["--judged", head', "fine"] else []

    watched <- evalIO (newIORef given >>= (`state` ["chief", "watch"]))
    merged <- evalIO $ do
        world <- newIORef given
        merge world judgement' *> isMerged world

    let approved = "approved" `elem` kinds watched.out
    cover 15 "merged" merged
    cover 5 "approved, not judged" (approved && not merged)
    cover 30 "not approved" (not approved)
    merged === (approved && (judged || not changed))

-- | 'handedOver', the PR's head being the very commit approved.
approvedAsIs :: IORef World -> IO ()
approvedAsIs world = handedOver world *> change world (onHead approvedSha)

merge :: IORef World -> [Text] -> IO Ran
merge world more = state world (["chief", "merge", prUrl] <> more)

change :: IORef World -> (GitHub -> GitHub) -> IO ()
change world f = modifyIORef' world $ \w -> w {github = f w.github}

onHead :: Sha -> GitHub -> GitHub
onHead sha hub = hub {pulls = Map.map (\pr -> PullFacts sha pr.stage) hub.pulls}

isMerged :: IORef World -> IO Bool
isMerged world =
    any ((\case MergedAt _ -> True; _ -> False) . (.stage)) . (.github.pulls)
        <$> readIORef world

-- | The approved PR with a new head, which git here tells nothing of.
pushed :: IORef World -> IO ()
pushed world = change world (onHead newHead)

-- | 'pushed', in a worktree whose git merges main into the approved commit so.
pushedAs :: IORef World -> Merged -> IO ()
pushedAs world tree = do
    _ <- approvedHere world
    modifyIORef' world (pushedOnto tree)

-- | A new head, and what git makes of main merged into the approved commit.
pushedOnto :: Merged -> World -> World
pushedOnto tree w =
    w
        { github = onHead newHead w.github
        , originShas = [approvedSha, newHead, mainSha]
        , trees =
            Trees
                { merged =
                    [(Reapply {approved = approvedSha, head = newHead, main = mainSha}, tree)]
                , ofCommits = [(newHead, headTree)]
                , diffs =
                    [ ((shape, TreeId "a1", newHead), text)
                    | (shape, text) <- [(Patch, "+new\n"), (Stat, " f | 1 +\n")]
                    ]
                }
        }

-- | What may stand in the way of a merge, each on its own.
obstacles :: [(Text, World -> World)]
obstacles =
    [ ("draft", hub (onPull InDraft))
    , ("closed", hub (onPull ClosedUnmerged))
    , ("other base", hub (onPull (BasedOn (Branch "epic/x"))))
    , ("not shown", hub (\g -> g {pulls = Map.empty}))
    , ("GitHub down", hub (\g -> g {down = Just "HTTP 502"}))
    , ("red", open (\o -> o {checks = check "ci-ok" Failed : o.checks}))
    , ("running", open (\o -> o {checks = [check "ci-ok" Unfinished]}))
    , ("check missing", open (\o -> o {checks = []}))
    , ("conflict", open (\o -> o {mergeability = Conflicted}))
    , ("comment", open (\o -> o {said = says approver 400 : o.said}))
    ,
        ( "changes requested"
        , open (\o -> o {opinions = [approval {verdict = WantsChanges}]})
        )
    , ("no approval", open (\o -> o {opinions = []}))
    , ("base changed", open (\o -> o {baseChanged = Just (at 400)}))
    , ("no required check", facts' (\f -> f {required = []}))
    , ("red main", facts' (\f -> f {mainChecks = [check "ci-ok" Failed]}))
    ,
        ( "another approver"
        , \w -> w {env = Map.insert "STATE_APPROVER_FILE" "/etc/steps.json" w.env}
        )
    , ("busy session", session (AtWork "busy"))
    , ("unreadable session", session (CannotTell "gone"))
    ]
  where
    hub f w = w {github = f w.github}
    facts' f = hub (\g -> g {facts = f g.facts})
    open f =
        hub (\g -> g {pulls = Map.map (\pr -> pr {stage = opened f pr.stage}) g.pulls})
    opened f = \case
        UpForMerge facts -> UpForMerge (f facts)
        other -> other
    session is w = w {sessions = [(SessionId "s2", is)]}

-- | The head since the approval: whether it needs a judgement, and the world that has it.
heads :: [(Text, Bool, World -> World)]
heads =
    [ ("as approved", False, id)
    , ("took main in", False, pushedOnto (Clean headTree))
    , ("changed", True, pushedOnto (Clean (TreeId "a1")))
    , ("in conflict", True, pushedOnto (Tree.Conflicted (TreeId "a1")))
    ]

newHead :: Sha
newHead = Sha (Text.replicate 40 "d")

headTree :: TreeId
headTree = TreeId "b2"

judgement :: [Text]
judgement = ["--judged", shaText newHead, "only a typo"]

notesOf :: IORef World -> IO [Text]
notesOf world =
    (\events -> [text | Noted "chief-merge" text _ _ <- map (.event) events])
        <$> logged world

judgedText :: Text
judgedText =
    Text.unwords
        [ prUrl
        , "approved at " <> shaText approvedSha
        , "judged at " <> shaText newHead <> ":"
        , "only a typo"
        ]

-- | The merge comes a second after the read before it.
slowMerge :: (Clock :> es, Gh :> es) => Eff es a -> Eff es a
slowMerge = interpose $ \env -> \case
    PrMerge url sha -> sleep 1 *> passthrough env (PrMerge url sha)
    other -> passthrough env other

-- | gh does nothing and says it is done.
idleMerge :: (Gh :> es) => Eff es a -> Eff es a
idleMerge = interpose $ \env -> \case
    PrMerge _ _ -> pure "gh pr merge said nothing: ExitSuccess"
    other -> passthrough env other
