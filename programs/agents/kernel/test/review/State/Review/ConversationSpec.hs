module State.Review.ConversationSpec (spec) where

import Data.Char (isSpace)
import Data.List (isSubsequenceOf)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, annotate, cover, forAll, (===))
import Hedgehog qualified
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Golden (golden)
import State.Review.Conversation (
    Author (..),
    Comment (..),
    Conversation (..),
    Entry (..),
    ReviewThread (..),
    ThreadFile (..),
    VerifierView (..),
    capped,
    forVerifier,
    render,
    renderView,
    trustedValue,
 )
import State.Review.ConversationGen (
    conversationBodies,
    genConversation,
    genJunkBody,
    limiterConversation,
 )
import State.Review.Finding (Path)
import State.Review.FindingGen (genPath)
import State.Review.Packet (fenced)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "State.Review.Conversation" $ do
    it
        "renders any conversation whole: each trusted body cut to the cap, the fence closing once"
        . hedgehog
        $ do
            c <- forAll (genConversation genJunkBody)
            let text = render c
            annotate (Text.unpack text)
            [b | b <- conversationBodies c, not (capped b `Text.isInfixOf` text)] === []
            closingTags (fenced "earlier_threads" text) === 1

    it
        "renders the timeline, then each thread with its marks and replies, then what it left out"
        $ golden "review/conversation.md" (render limiterConversation)

    describe "forVerifier" $ do
        it "keeps no comment of ours, and every other comment" . hedgehog $ do
            (own, c) <- forAll genOwn
            let viewed = whole (forVerifier own c)
                humans = filter ((/= Viewer) . (.author))
            cover
                30
                "the conversation holds a comment of ours"
                (any ((== Viewer) . (.author)) (allComments c))
            [x | x <- allComments viewed, x.author == Viewer] === []
            length (allComments viewed) === length (humans (allComments c))
            [x | x <- humans (allComments c), x `notElem` allComments viewed] === []

        modifyMaxSuccess (const 500)
            . it "holds the threads on the files given apart, each part in its order"
            . hedgehog
            $ do
                (own, c) <- forAll genOwn
                let viewed = forVerifier own c
                    onOwn t = case t.file of
                        AtPath p -> Set.member p own
                        AtOddPath _ -> False
                    places = map (\t -> (t.file, t.anchor, t.resolved, t.outdated, t.owner))
                cover
                    2
                    "a thread on the files given follows another"
                    (or (zipWith (<) (map onOwn c.threads) (drop 1 (map onOwn c.threads))))
                places viewed.ownThreads === places (filter onOwn c.threads)
                places viewed.rest.threads === places (filter (not . onOwn) c.threads)

        it
            "renders a view whole: each body it keeps cut to the cap, the fence closing once"
            . hedgehog
            $ do
                (own, c) <- forAll genOwn
                let viewed = forVerifier own c
                    text = renderView viewed
                cover 10 "a thread on the files given" (not (null viewed.ownThreads))
                annotate (Text.unpack text)
                [ b | b <- conversationBodies (whole viewed), not (capped b `Text.isInfixOf` text)
                  ]
                    === []
                closingTags (fenced "earlier_threads" text) === 1

        it
            "only drops: each entry and each thread's comments come from the input, in order"
            . hedgehog
            $ do
                (own, c) <- forAll genOwn
                let viewed = forVerifier own c
                    threads' = (whole viewed).threads
                Hedgehog.assert (viewed.rest.entries `isSubsequenceOf` c.entries)
                length threads' === length c.threads
                Hedgehog.assert
                    ( and
                        [ any
                            ( \t ->
                                t {comments = []} == v {comments = []}
                                    && v.comments `isSubsequenceOf` t.comments
                            )
                            c.threads
                        | v <- threads'
                        ]
                    )

        it "is idempotent" . hedgehog $ do
            (own, c) <- forAll genOwn
            let viewed = forVerifier own c
            forVerifier own (whole viewed) === viewed

{- | A conversation and the files of a verifier's group: some of its
threads' paths, and maybe one no thread is on.
-}
genOwn :: Gen (Set Path, Conversation)
genOwn = do
    c <- genConversation genJunkBody
    picked <- Gen.subsequence [p | AtPath p <- map (.file) c.threads]
    other <- Gen.list (Range.linear 0 1) genPath
    pure (Set.fromList (picked <> other), c)

-- | A view as one conversation, its threads on the files given first.
whole :: VerifierView -> Conversation
whole v = v.rest {threads = v.ownThreads <> v.rest.threads}

-- | Every comment of a conversation, top-level and in threads.
allComments :: Conversation -> [Comment]
allComments c =
    map (trustedValue . (.comment)) c.entries
        <> concatMap (map trustedValue . (.comments)) c.threads

-- | The fence's closing tags, in any case and spacing.
closingTags :: Text -> Int
closingTags = Text.count "</untrusted-data" . Text.toLower . Text.filter (not . isSpace)
