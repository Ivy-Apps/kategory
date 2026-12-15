{- | The poster against @programs/pr-review/post.py@, which it replaces: the
first create-review payload each makes for the same review.

@test/golden/poster/post-py-first-payload.json@ is post.py's
@review_payload(read_report(...))@ of the v2 golden report, frozen once with
@python3 -I -B@; post.py's post path and that report are gone since. @test/golden/poster/review-report.v3.json@
is that report as a v3 plan: its summary without post.py's summary marker,
its one line comment as is.

The intended differences a first payload cannot show:

* file-level comments post before the review, each on its own; post.py had none;
* a 422 "could not be resolved" bisects the line comments, where post.py
  retried with @start_line@ stripped, then posted the fallback body alone;
* no comment is dropped up front for missing from GitHub's patch;
* a large review posts in parts, each its own review with its own marker.
-}
module State.Cli.Poster.PostPySpec (spec) where

import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as ByteString
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Poster.Fixtures (deadline, midnight, number, repo)
import State.Cli.Poster.GitHub (request, reviewsPath)
import State.Cli.Poster.Ledger (Observed (..), checkCaps)
import State.Cli.Poster.Step (Action (..), post)
import State.Cli.Rest (ApiPath)
import State.Review.Finding (Marker, renderMarker)
import State.Review.Post (PostPlan (..), decodePostPlan, partMarkers)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "the first create-review payload" $
    it "is post.py's but for the differences named here" $ do
        plan <- either fail pure . decodePostPlan =<< ByteString.readFile planFile
        golden <- either fail pure =<< Aeson.eitherDecodeFileStrict goldenFile
        case firstWrite plan of
            Right (endpoint, payload) -> do
                endpoint `shouldBe` reviewsPath repo number
                payload `shouldBe` foldl' (flip snd) golden (differences (firstMarker plan))
            Left unexpected -> expectationFailure unexpected
  where
    firstMarker plan = case partMarkers plan of
        (marker, _) :| _ -> marker

-- | The poster's first write on a pull request with nothing posted yet.
firstWrite :: PostPlan -> Either String (ApiPath, Value)
firstWrite plan = case checkCaps plan.headSha plan of
    Right capped -> case post deadline capped of
        List continue -> case continue midnight (Observed [] []) of
            Write write _ -> Right (request repo number plan.headSha write)
            _ -> Left "a write after the list"
        _ -> Left "a list first"
    Left capError -> Left (show capError)

{- | What the poster changes on purpose in post.py's first payload, each
named, applied in order.
-}
differences :: Marker -> [(Text, Value -> Value)]
differences marker =
    [
        ( "the summary ends with the part's marker, not post.py's summary marker"
        , onBody (\body -> Text.dropWhileEnd (/= '\n') body <> renderMarker marker)
        )
    ]

-- | The payload with its body changed; a payload with no text body is left as is, for the comparison to show.
onBody :: (Text -> Text) -> Value -> Value
onBody change = \case
    Object fields
        | Just (String body) <- KeyMap.lookup "body" fields ->
            Object (KeyMap.insert "body" (String (change body)) fields)
    other -> other

planFile :: FilePath
planFile = "test/golden/poster/review-report.v3.json"

goldenFile :: FilePath
goldenFile = "test/golden/poster/post-py-first-payload.json"
