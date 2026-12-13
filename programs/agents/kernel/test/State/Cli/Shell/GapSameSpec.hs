{- | @state gap same@ over the doubles: a gap linked to the gap it
duplicates, across runs, the link logged in the dup's run only; a link that
holds already writes nothing; each refusal logs no link.
-}
module State.Cli.Shell.GapSameSpec (spec) where

import Data.Aeson (Value (..), decodeStrictText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Entity.Event (EventRow (..))
import Data.Foldable (asum, for_)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell.World
import State.Run.Event (Envelope (..), Event (GapSame))
import State.Run.Id (EventRef (..), eventRefText)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state gap same over the doubles" $ before newWorld $ do
    it
        "links a gap to an open gap of another run, logging gap_same in the dup's run only"
        $ \world -> do
            [dup] <- gapsHere world ["a"]
            [root] <- gapsOther world ["b"]
            rootRun <- loggedIn world otherNotes
            linked <- succeeded =<< state world ["gap", "same", dup, root]
            here <- loggedIn world notes
            there <- loggedIn world otherNotes
            (recorded linked, linksOf here, length there)
                `shouldBe` (["gap_same -> fuel"], [(dup, root)], length rootRun)

    it "takes the link it has again, writing nothing" $ \world -> do
        [dup] <- gapsHere world ["a"]
        [root] <- gapsOther world ["b"]
        _ <- succeeded =<< state world ["gap", "same", dup, root]
        again <- succeeded =<< state world ["gap", "same", dup, root]
        links <- allLinks world
        (any ("already: nothing written" `Text.isInfixOf`) again, length links)
            `shouldBe` (True, 1)

    it "takes a link to a member of the cluster it is in already, writing nothing" $ \world -> do
        [dup, member] <- gapsHere world ["a", "c"]
        [root] <- gapsOther world ["b"]
        _ <- succeeded =<< state world ["gap", "same", dup, root]
        _ <- succeeded =<< state world ["gap", "same", member, root]
        _ <- succeeded =<< state world ["gap", "same", dup, member]
        links <- allLinks world
        length links `shouldBe` 2

    for_ refusals $ \(name, code, setup) ->
        it ("refuses " <> name <> " " <> Text.unpack code <> ", logging no link") $ \world -> do
            [a, c] <- gapsHere world ["a", "c"]
            [b] <- gapsOther world ["b"]
            argv <- setup world a b c
            before' <- allLinks world
            (_, fixes) <- refusal world "" argv
            after' <- allLinks world
            logged' <- traverse (fmap refusedCode . logRowsIn world) [notes, otherNotes]
            (asum logged', null fixes, after') `shouldBe` (Just code, False, before')

    it "refuses a link to a closed root with the fix closing the dup alike" $ \world -> do
        [dup] <- gapsHere world ["a"]
        [root] <- gapsOther world ["b"]
        _ <- succeeded =<< state world ["gap", "fixed", root, "--pr", pr]
        (_, fixes) <- refusal world "" ["gap", "same", dup, root]
        fixes
            `shouldBe` [ "state gap fixed "
                            <> dup
                            <> " --pr '"
                            <> pr
                            <> "'  # if that close holds for it too"
                       ]
  where
    pr = "https://github.com/o/r/pull/7"

{- | Each refusal: its name, its code, and the @gap same@ it refuses after
any setup, given gaps a and c of this run and b of another. The dup's run
logs the refusal.
-}
refusals :: [(String, Text, IORef World -> Text -> Text -> Text -> IO [Text])]
refusals =
    [ ("a self link", "link_cycle", \_ a _ _ -> pure (same a a))
    ,
        ( "a link closing a cycle"
        , "link_cycle"
        , \world a b _ -> same b a <$ (succeeded =<< state world (same a b))
        )
    ,
        ( "a link to a gap no run holds"
        , "unknown_root"
        , \_ a b _ -> pure (same a (runOf' b <> ":99"))
        )
    ,
        ( "a link to a run the store lacks"
        , "unknown_root"
        , \_ a _ _ -> pure (same a "nope:1")
        )
    ,
        ( "a link to a closed root"
        , "root_closed"
        , \world a b _ ->
            same a b
                <$ (succeeded =<< state world ["gap", "wontfix", b, "out", "of", "scope"])
        )
    ,
        ( "a link of a closed gap"
        , "gap_closed"
        , \world a b _ ->
            same a b <$ (succeeded =<< state world ["gap", "fixed", a, "--pr", pr])
        )
    ,
        ( "a link of a gap with a fix proposed"
        , "gap_pending"
        , \world a b _ ->
            same a b <$ (succeeded =<< state world ["gap", "proposed", a, "--pr", pr])
        )
    ,
        ( "a link of a gap linked elsewhere"
        , "gap_linked"
        , \world a b c -> same a c <$ (succeeded =<< state world (same a b))
        )
    ]
  where
    same dup root = ["gap", "same", dup, root]
    runOf' = Text.takeWhile (/= ':')
    pr = "https://github.com/o/r/pull/7"

-- | The gaps with these texts, each as run:seq, in a run started here.
gapsHere :: IORef World -> [Text] -> IO [Text]
gapsHere world texts = startedRun world >> traverse (filed world notes) texts

{- | The gaps with these texts, each as run:seq, in a run started in a
worktree of its own; later calls run here again.
-}
gapsOther :: IORef World -> [Text] -> IO [Text]
gapsOther world texts = do
    addWorktree world "/other"
    atWorktree world "/other"
    _ <- startedIn world ["--notes", Text.pack otherNotes]
    gaps <- traverse (filed world otherNotes) texts
    gaps <$ atWorktree world "/work"

-- | A gap with this text recorded in the run of these notes, as run:seq.
filed :: IORef World -> FilePath -> Text -> IO Text
filed world dir text = do
    _ <-
        succeeded
            =<< state
                world
                [ "record"
                , "gap"
                , "--source"
                , "harness"
                , "--kind"
                , "kernel"
                , "--severity"
                , "papercut"
                , text
                ]
    rows <- logRowsIn world dir
    pure $ case reverse rows of
        row : _ -> row.runId <> ":" <> Text.pack (show row.seq)
        [] -> ""

otherNotes :: FilePath
otherNotes = "/other-notes"

-- | Each link of the gaps of both runs.
allLinks :: IORef World -> IO [(Text, Text)]
allLinks world = concatMap linksOf <$> traverse (loggedIn world) [notes, otherNotes]

-- | Each link in this log: the dup's run:seq and its root's.
linksOf :: [Envelope] -> [(Text, Text)]
linksOf events =
    [ (eventRefText (EventRef envelope.run n), eventRefText root)
    | envelope@Envelope {event = GapSame n root} <- events
    ]

-- | The code of the refusal these rows end in, if they end in one.
refusedCode :: [EventRow] -> Maybe Text
refusedCode rows = case reverse rows of
    row : _
        | row.eventType == "refused"
        , Just (Object note) <- decodeStrictText row.payload
        , Just (String code) <- KeyMap.lookup "code" note ->
            Just code
    _ -> Nothing
