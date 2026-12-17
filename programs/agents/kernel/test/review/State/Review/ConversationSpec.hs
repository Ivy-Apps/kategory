module State.Review.ConversationSpec (spec) where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (annotate, forAll, (===))
import State.Golden (golden)
import State.Review.Conversation (
    Comment (..),
    Conversation (..),
    Entry (..),
    ReviewThread (..),
    capped,
    render,
    trustedValue,
 )
import State.Review.ConversationGen (
    genConversation,
    genJunkBody,
    limiterConversation,
 )
import State.Review.Packet (fenced)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Conversation" $ do
    it
        "renders any conversation whole: each trusted body cut to the cap, the fence closing once"
        . hedgehog
        $ do
            c <- forAll (genConversation genJunkBody)
            let text = render c
            annotate (Text.unpack text)
            [b | b <- bodies c, not (capped b `Text.isInfixOf` text)] === []
            closingTags (fenced "earlier_threads" text) === 1

    it
        "renders the timeline, then each thread with its marks and replies, then what it left out"
        $ golden "review/conversation.md" (render limiterConversation)

bodies :: Conversation -> [Text]
bodies c =
    map (\e -> (trustedValue e.comment).body) c.entries
        <> concatMap (\t -> map (\x -> (trustedValue x).body) t.comments) c.threads

-- | The fence's closing tags, in any case and spacing.
closingTags :: Text -> Int
closingTags = Text.count "</untrusted-data" . Text.toLower . Text.filter (not . isSpace)
