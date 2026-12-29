-- | Plans for the poster's specs, the pull request they post on and what it shows after.
module Processes.Poster.Testlib.Fixtures (
    Place (..),
    placed,
    placements,
    markerCounts,
    stoppedNotes,
    notPostedCounts,
    planOf,
    onePart,
    partComments,
    partReviews,
    partMarker,
    genPlan,
    genCrowdedPlan,
    onLine,
    inlineAt,
    fileAt,
    findingBody,
    body,
    start,
    repo,
    number,
    aSha,
    bot,
    midnight,
    deadline,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Data.Traversable (mapAccumL)
import Facts.Review.Api (spanning)
import Facts.Review.Data.Stored.Finding (
    Lines,
    Marker (..),
    Progress (..),
    Stated (..),
    linesEnd,
    parseMarker,
    renderMarker,
 )
import Facts.Review.Logic.Post (
    Body,
    PartFile (..),
    PartInline (..),
    PostPart,
    PostPlan (..),
    bodyText,
    commentsPerReview,
    parseBody,
    partFileLevel,
    partInline,
    partMarkers,
    partSummary,
    postPart,
 )
import Facts.Review.Testlib.Fixtures (findingId, known, line, path, round')
import Hedgehog (Gen, PropertyT, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Poster.Logic.Ledger (
    Posted (..),
    PrNumber,
    botLogin,
    parsePrNumber,
    partsCap,
 )
import Processes.Poster.Logic.Wait (Deadline (..))
import Processes.Poster.Testlib.GithubFake (
    Anchor (..),
    Comment (anchor, body),
    Hunk (..),
    PullRequest (..),
    Review (body),
    pullRequest,
 )
import Shared.Stored.FilePath (lineNumber)
import Shared.Stored.StepArtifact (Repo (..), Sha, parseSha)
import Shared.Stored.Words (tshow)

-- * What the pull request shows

data Place = Inline | File | OwnReview
    deriving stock (Eq, Show)

-- | Where the comment with this body landed.
placed :: PullRequest -> Text -> Maybe Place
placed pr text = case [c.anchor | c <- pr.comments, c.body == text] of
    OnFile : _ -> Just File
    _ : _ -> Just Inline
    [] | any (\r -> r.body == text) pr.reviews -> Just OwnReview
    [] -> Nothing

-- | Each comment sits as close to its lines as the fake's diff lets it.
placements :: PostPlan -> PullRequest -> PropertyT IO ()
placements plan pr = do
    map (placed pr . fst) expected === map (Just . snd) expected
    markerCounts plan pr === map (const 1) (planMarkers plan)
  where
    expected =
        [ (bodyText c.body, if resolves c then Inline else fileOr c.path)
        | c <- foldMap partInline plan.parts
        ]
            <> [ (bodyText c.body, fileOr c.path)
               | c <- foldMap partFileLevel plan.parts
               ]
    fileOr p = if p == path "gone.hs" then OwnReview else File
    resolves c = c.path /= path "gone.hs" && lineNumber (linesEnd c.lines) <= 10

-- | How often each of the plan's markers ends a body on the pull request.
markerCounts :: PostPlan -> PullRequest -> [Int]
markerCounts plan pr =
    [length (filter (== marker) onPr) | marker <- planMarkers plan]
  where
    onPr = mapMaybe parseMarker $ map (.body) pr.reviews <> map (.body) pr.comments

-- | The comments and later parts each review's "Posting stopped early" line names.
stoppedNotes :: PullRequest -> [(Int, Int)]
stoppedNotes = countsOn "**Posting stopped early:** " (3, 9)

-- | The parts and comments each review's "Not posted" line names.
notPostedCounts :: PullRequest -> [(Int, Int)]
notPostedCounts = countsOn "**Not posted:** " (2, 6)

-- | The numbers at these word positions of each review line with this prefix.
countsOn :: Text -> (Int, Int) -> PullRequest -> [(Int, Int)]
countsOn prefix (first, second) pr =
    [ (numberAt first, numberAt second)
    | r <- pr.reviews
    , l <- Text.lines r.body
    , prefix `Text.isPrefixOf` l
    , let numberAt i = read (Text.unpack (Text.words l !! i))
    ]

planMarkers :: PostPlan -> [Marker]
planMarkers plan =
    map fst (toList (partMarkers plan))
        <> mapMaybe parseMarker (foldMap partComments plan.parts)

-- | The part's comment bodies: its line comments, then its file-level ones.
partComments :: PostPart -> [Text]
partComments part =
    map (bodyText . (.body)) (partInline part)
        <> map (bodyText . (.body)) (partFileLevel part)

-- * Plans

-- | Parts of (line comments as path and lines, file-level comments as paths), numbered from 1.
type Shape = ([(Text, Lines)], [Text])

planOf :: Shape -> [Shape] -> PostPlan
planOf firstPart later =
    PostPlan
        { headSha = aSha
        , round = round' 2
        , progress = Complete
        , parts = snd (mapAccumL part (1, 1) (firstPart :| later))
        }
  where
    part (n, k) (anchors, files) =
        let inline = zipWith (\i (p, ls) -> inlineAt i p ls) [k ..] anchors
            next = k + fromIntegral (length anchors)
            fileLevel = zipWith fileAt [next ..] files
         in ( (n + 1, next + fromIntegral (length files))
            , known (postPart (body ("Summary " <> tshow (n :: Natural))) inline fileLevel)
            )

-- | A plan of one part whose one comment is on a.hs's line 2.
onePart :: PostPlan
onePart = planOf ([("a.hs", onLine 2)], []) []

-- | Each part's summary with its marker, as the poster posts it.
partReviews :: PostPlan -> [Text]
partReviews plan =
    [ bodyText (partSummary part) <> "\n\n" <> renderMarker marker
    | (marker, part) <- toList (partMarkers plan)
    ]

-- | Part n's marker, from 1.
partMarker :: PostPlan -> Int -> Marker
partMarker plan n = case drop (n - 1) (toList (partMarkers plan)) of
    (marker, _) : _ -> marker
    [] -> error ("no part " <> show n)

-- | The line with this number alone.
onLine :: Natural -> Lines
onLine n = spanning (line n) (line n)

inlineAt :: Natural -> Text -> Lines -> PartInline
inlineAt k p ls = PartInline (path p) ls (body (findingBody k))

fileAt :: Natural -> Text -> PartFile
fileAt k p = PartFile (path p) (body (findingBody k))

-- | Finding k's comment, ending with its marker.
findingBody :: Natural -> Text
findingBody k =
    "Finding "
        <> tshow k
        <> ".\n\n"
        <> renderMarker
            (FindingMarker (findingId ("2.blockers." <> tshow k)) (round' 2) Unstated)

-- | A plan within the poster's caps.
genPlan :: Gen PostPlan
genPlan = planOf <$> shape <*> Gen.list (Range.linear 0 2) shape
  where
    shape = genShape (Range.linear 0 8) (Gen.list (Range.linear 0 3) genFilePath)

{- | A plan up to two parts past 'partsCap', a part at times up to two
file-level comments past 'commentsPerReview', or near that many line
comments, so a cut part's line comments at times find no room.
-}
genCrowdedPlan :: Gen PostPlan
genCrowdedPlan =
    planOf
        <$> shape
        <*> Gen.frequency
            [ (3, Gen.list (Range.linear 0 2) shape)
            , (1, Gen.list (Range.constant (partsCap - 1) (partsCap + 1)) shape)
            ]
  where
    shape = do
        anchors <-
            Gen.frequency
                [ (8, pure (Range.linear 0 3))
                , (1, pure (Range.constant (commentsPerReview - 2) commentsPerReview))
                ]
        genShape anchors $
            Gen.frequency
                [ (8, Gen.list (Range.linear 0 2) genFilePath)
                , (1, Gen.list pastReview (pure "a.hs"))
                ]
    pastReview = Range.linear (commentsPerReview + 1) (commentsPerReview + 2)

-- | A part of this many line comments and these file-level comments.
genShape :: Range.Range Int -> Gen [Text] -> Gen Shape
genShape anchors files = (,) <$> Gen.list anchors genAnchor <*> files
  where
    genAnchor = do
        p <- genFilePath
        from <- Gen.integral (Range.linear 1 12)
        extra <- Gen.frequency [(3, pure 0), (1, Gen.integral (Range.linear 1 3))]
        pure
            ( p
            , if extra == 0
                then onLine from
                else spanning (line from) (line (from + extra))
            )

genFilePath :: Gen Text
genFilePath = Gen.frequency [(4, pure "a.hs"), (4, pure "b.hs"), (1, pure "gone.hs")]

body :: Text -> Body
body = known . parseBody

-- * The pull request

-- | PR 65, whose diff touches lines 1-10 of a.hs and b.hs.
start :: PullRequest
start =
    pullRequest number (Map.fromList [("a.hs", [Hunk 1 10]), ("b.hs", [Hunk 1 10])])

repo :: Repo
repo = Repo {owner = "o", name = "r"}

number :: PrNumber
number = known (parsePrNumber "65")

aSha :: Sha
aSha = known (parseSha (Text.replicate 40 "a"))

-- | A post with this body, as the bot made it on 'aSha'.
bot :: Text -> Posted
bot = Posted botLogin aSha

midnight :: UTCTime
midnight = UTCTime (fromGregorian 2026 12 15) 0

deadline :: Deadline
deadline = Deadline (addUTCTime (10 * 3600) midnight)
