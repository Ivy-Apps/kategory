{- | @state gap same@ over the doubles: a gap linked to the gap it
duplicates, across runs, the link logged in the dup's run only; a link that
holds already writes nothing; each refusal logs no link. A member of a
voided root is open again: it moves and links elsewhere.
-}
module State.Cli.Shell.GapSameSpec (spec) where

import Control.Monad (void)
import Data.Foldable (asum, for_)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell.World
import State.Run.Event (
    Envelope (..),
    Event (GapMoved, GapSame, Refused),
    Note (..),
    RefusalCode (..),
 )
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
            logged' <- traverse (fmap refusedCode . loggedIn world) [notes, otherNotes]
            (asum logged', null fixes, after') `shouldBe` (Just code, False, before')

    it "takes a move of a gap whose root was voided, as it is open again" $ \world -> do
        [dup] <- gapsHere world ["a"]
        voidedRoot world dup
        _ <- succeeded =<< state world ["gap", "fixed", dup, "--pr", pr]
        here <- loggedIn world notes
        lastMoved here `shouldBe` True

    it "takes a link elsewhere of a gap whose root was voided" $ \world -> do
        [dup, other] <- gapsHere world ["a", "c"]
        voidedRoot world dup
        _ <- succeeded =<< state world ["gap", "same", dup, other]
        links <- allLinks world
        (dup, other) `elem` links `shouldBe` True

    for_ chainRefusals $ \(name, argv) ->
        it ("refuses " <> name <> " in a chain with a fix naming the chain's root") $ \world -> do
            [dup, middle, other] <- gapsHere world ["a", "c", "d"]
            [root] <- gapsOther world ["b"]
            _ <- succeeded =<< state world ["gap", "same", dup, middle]
            _ <- succeeded =<< state world ["gap", "same", middle, root]
            (_, fixes) <- refusal world "" (argv dup other)
            (any (root `Text.isInfixOf`) fixes, any (middle `Text.isInfixOf`) fixes)
                `shouldBe` (True, False)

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

{- | Each change of a gap two links from its root, given that gap and an
open gap outside its cluster: refused, as its root moves for it.
-}
chainRefusals :: [(String, Text -> Text -> [Text])]
chainRefusals =
    [
        ( "a move"
        , \dup _ -> ["gap", "fixed", dup, "--pr", "https://github.com/o/r/pull/7"]
        )
    , ("a link elsewhere", \dup other -> ["gap", "same", dup, other])
    ]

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
    ,
        ( "a move of a linked gap"
        , "gap_linked"
        , \world a b _ ->
            ["gap", "fixed", a, "--pr", pr] <$ (succeeded =<< state world (same a b))
        )
    ]
  where
    same dup root = ["gap", "same", dup, root]
    runOf' = Text.takeWhile (/= ':')
    pr = "https://github.com/o/r/pull/7"

-- | The gaps with these texts, each as run:seq, in a run started here.
gapsHere :: IORef World -> [Text] -> IO [Text]
gapsHere world texts = startedRun world >> traverse (harnessGap world notes) texts

-- | The gaps with these texts, each as run:seq, in 'inOtherRun'.
gapsOther :: IORef World -> [Text] -> IO [Text]
gapsOther world texts = inOtherRun world (traverse (harnessGap world otherNotes) texts)

{- | The gap @dup@ linked to a gap of 'inOtherRun', which that run then
voids.
-}
voidedRoot :: IORef World -> Text -> IO ()
voidedRoot world dup =
    inOtherRun world $ do
        root <- harnessGap world otherNotes "b"
        _ <- succeeded =<< state world ["gap", "same", dup, root]
        void (succeeded =<< state world ["void", seqOf root, "logged", "in", "error"])
  where
    seqOf = Text.drop 1 . Text.dropWhile (/= ':')

-- | Whether this log ends in a gap move.
lastMoved :: [Envelope] -> Bool
lastMoved events = case reverse events of
    Envelope {event = GapMoved _ _} : _ -> True
    _ -> False

-- | Each link of the gaps of both runs.
allLinks :: IORef World -> IO [(Text, Text)]
allLinks world = concatMap linksOf <$> traverse (loggedIn world) [notes, otherNotes]

-- | Each link in this log: the dup's run:seq and its root's.
linksOf :: [Envelope] -> [(Text, Text)]
linksOf events =
    [ (eventRefText (EventRef envelope.run n), eventRefText root)
    | envelope@Envelope {event = GapSame n root} <- events
    ]

-- | The code of the refusal this log ends in, if it ends in one.
refusedCode :: [Envelope] -> Maybe Text
refusedCode events = case reverse events of
    Envelope {event = Refused note} : _ -> Just note.code.codeText
    _ -> Nothing
