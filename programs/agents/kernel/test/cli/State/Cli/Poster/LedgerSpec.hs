module State.Cli.Poster.LedgerSpec (spec) where

import Data.Foldable (toList)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, forAll, (===))
import Hedgehog qualified
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Cli.Poster.Fixtures (
    aSha,
    body,
    bot,
    genCrowdedPlan,
    partComments,
    partMarker,
    partReviews,
 )
import State.Cli.Poster.Ledger (
    Login (..),
    NotPosted (..),
    Observed (..),
    PartWork (..),
    Posted (..),
    Review (..),
    botLogin,
    capPlan,
    cappedNotPosted,
    cappedPlan,
    missing,
    notPostedLine,
    parsePrNumber,
    partsCap,
    posted,
    prNumberText,
 )
import State.Review.Finding (
    FindingId,
    Marker (..),
    PartComments (..),
    Progress (..),
    Round,
    Stage (..),
    Stated (..),
    oneLine,
    parseMarker,
    renderMarker,
 )
import State.Review.FindingGen (
    genFindingId,
    genLines,
    genPath,
    genProgress,
    genReviewText,
    genRound,
    genStated,
 )
import State.Review.Fixtures (findingId, known, line, path, round')
import State.Review.Post (
    Body,
    PartFile (..),
    PartInline (..),
    PostPart,
    PostPlan (..),
    bodyText,
    commentsPerReview,
    partFileLevel,
    partMarkers,
    partSummary,
    postPart,
 )
import State.Step.Artifact (Sha, nonBlankText, parseSha)
import State.Step.ArtifactGen (genSha)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "parsePrNumber" $ do
        it "reads a number from 1 and prints it back" $
            prNumberText <$> parsePrNumber "65" `shouldBe` Just "65"
        it "refuses 0" $
            prNumberText <$> parsePrNumber "0" `shouldBe` Nothing

    describe "capPlan" $ do
        it "keeps a plan within every cap as it is" $
            capping twoParts `shouldBe` within' twoParts 0 0
        it "keeps partsCap parts and moves a cut part's comments into a part with room" $
            capping (withParts partsCap `with` [NonEmpty.head twoParts.parts])
                `shouldBe` within'
                    (withParts partsCap)
                        { parts =
                            known (postPart (body "only") [anInline] [aFile])
                                :| replicate (partsCap - 1) (summaryOnly "more")
                        }
                    1
                    0
        it "moves file-level comments past a part's cap into a part with room" $
            capping (crowded (commentsPerReview + 1))
                `shouldBe` within'
                    twoParts
                        { parts =
                            known (postPart (body "first") [] [aFile])
                                :| [known (postPart (body "crowded") [] (replicate commentsPerReview aFile))]
                        }
                    0
                    0
        it "counts the comments no part has room for" $
            cappedNotPosted (capPlan (onePart (crowdedPart (commentsPerReview + 2))))
                `shouldBe` NotPosted {droppedParts = 0, droppedComments = 2}
        it "keeps every comment within the caps or counts it" $ hedgehog $ do
            plan <- forAll genCrowdedPlan
            let capped' = capPlan plan
                kept = (cappedPlan capped').parts
            Hedgehog.cover 5 "parts past the cap" (length plan.parts > partsCap)
            Hedgehog.cover
                5
                "file-level comments past a part's cap"
                (any (\part -> length (partFileLevel part) > commentsPerReview) plan.parts)
            Hedgehog.assert (length kept <= partsCap)
            Hedgehog.assert
                (all (\part -> length (partFileLevel part) <= commentsPerReview) kept)
            sum (map (length . partComments) (toList kept))
                + (cappedNotPosted capped').droppedComments
                === sum (map (length . partComments) (toList plan.parts))

    describe "missing" $ do
        it "is every part and every comment when nothing is posted" $
            map counts (missing (capPlan twoParts) nothing) `shouldBe` [(1, 1), (0, 1)]
        it "keeps a part whose review is listed while a comment of it is not" $
            map
                (\work -> (work.marker, work.review, counts work))
                ( missing
                    (capPlan twoParts)
                    (reviewsOnly [bot (partReview 1)]) {comments = [bot inlineBody]}
                )
                `shouldBe` [ (partMarker twoParts 1, Reviewed, (1, 0))
                           , (partMarker twoParts 2, Unreviewed (body "Part 2 of 2."), (0, 1))
                           ]
        it "drops a comment the bot posted on the head" $
            map counts (missing (capPlan twoParts) nothing {comments = [bot inlineBody]})
                `shouldBe` [(1, 0), (0, 1)]
        it "drops a file-level comment the bot posted as a review of its own" $
            map counts (missing (capPlan twoParts) (reviewsOnly [bot fileBody]))
                `shouldBe` [(0, 1), (0, 1)]
        it "keeps a comment with no marker until its part's review is listed" $ do
            map
                counts
                (missing (capPlan twoParts) nothing {comments = [bot "An unused import."]})
                `shouldBe` [(1, 1), (0, 1)]
            map (.marker) (missing (capPlan twoParts) (reviewsOnly [bot (partReview 2)]))
                `shouldBe` [partMarker twoParts 1]
        it "is nothing once every review and every comment is listed" $
            missing (capPlan twoParts) (allPosts twoParts) `shouldBe` []
        it "ends part 1's summary alone with what the caps did not post" $ do
            let cut = capPlan (withParts (partsCap + 1))
            map (.review) (take 2 (missing cut nothing))
                `shouldBe` [ Unreviewed (body ("only\n\n" <> known (notPostedLine (cappedNotPosted cut))))
                           , Unreviewed (body "more")
                           ]

    describe "posted" $ do
        it "is true when every part of a complete round and its comments are posted" $
            posted aSha (allPosts twoParts) `shouldBe` True
        it "counts a part marker with no comment count whole with its review alone" $
            -- As the poster posted parts before their markers counted comments.
            posted aSha (reviewsOnly (map bot (uncountedReviews twoParts)))
                `shouldBe` True
        it "is true when one finding's comments span a part and the next" $ do
            let again =
                    PartInline
                        { path = path "src/Parser.hs"
                        , lines = oneLine (line 11)
                        , body = body inlineBody
                        }
                spread =
                    with
                        (onePart (known (postPart (body "s") [anInline, again] [aFile])))
                        [known (postPart (body "t") [anInline] [])]
            posted aSha (allPosts spread) `shouldBe` True
        it "is false with a part missing" $
            posted aSha (reviewsOnly [bot (partReview 2)]) `shouldBe` False
        it "is false while a comment of a listed part is not listed" $
            -- The post stopped after the parts' reviews, before part 1's file-level comment.
            posted aSha (allPosts twoParts) {comments = [bot inlineBody]} `shouldBe` False
        it "is false for a round still in progress" $ do
            let triaged = twoParts {progress = InProgress Triaged}
            posted aSha (reviewsOnly (map bot (partReviews triaged))) `shouldBe` False
        it "does not join parts of two rounds" $ do
            let later = twoParts {round = round' 3}
            posted aSha (reviewsOnly [bot (partReview 1), bot (partReviews later !! 1)])
                `shouldBe` False
        it "does not count a marker of another head on this commit" $ do
            let other = twoParts {headSha = otherSha}
            posted aSha (reviewsOnly (map bot (partReviews other))) `shouldBe` False
        it "does not count a part marker on a review comment" $
            posted aSha nothing {comments = map bot (partReviews twoParts)} `shouldBe` False

    describe "properties" $ do
        it
            "missing is nothing and a complete plan is posted once all it posts is listed"
            $ hedgehog
            $ do
                plan <- forAll genPlan
                let observed = allPosts plan
                Hedgehog.cover 10 "a finding on several comments" (repeatsAFinding plan)
                Hedgehog.cover 10 "one comment a finding" (not (repeatsAFinding plan))
                missing (capPlan plan) observed === []
                posted plan.headSha observed === (plan.progress == Complete)
        it "posted stays true as more is listed" $ hedgehog $ do
            plan <- forAll genPlan
            seen <- forAll (genObserved plan)
            more <- forAll (genObserved plan)
            Hedgehog.cover 10 "posted" (posted plan.headSha seen)
            Hedgehog.assert
                (not (posted plan.headSha seen) || posted plan.headSha (seen <+> more))
        it "missing only shrinks as more is listed" $ hedgehog $ do
            plan <- forAll genPlan
            seen <- forAll (genObserved plan)
            more <- forAll (genObserved plan)
            let before = missing (capPlan plan) seen
                after = missing (capPlan plan) (seen <+> more)
            Hedgehog.cover 10 "shrinks" (after /= before)
            Hedgehog.assert (all (`within` before) after)
        it "a marker another author or another commit posts never counts" $ hedgehog $ do
            plan <- forAll genPlan
            seen <- forAll (genObserved plan)
            forged <- forAll (genObserved plan >>= forge plan.headSha)
            let both = seen <+> forged
            missing (capPlan plan) both === missing (capPlan plan) seen
            posted plan.headSha both === posted plan.headSha seen

-- | The part's work is a part of the same part's earlier work.
within :: PartWork -> [PartWork] -> Bool
within work =
    any
        ( \earlier ->
            earlier.marker == work.marker
                && all (`elem` earlier.fileLevel) work.fileLevel
                && all (`elem` earlier.inline) work.inline
        )

counts :: PartWork -> (Int, Int)
counts work = (length work.fileLevel, length work.inline)

(<+>) :: Observed -> Observed -> Observed
a <+> b =
    Observed {reviews = a.reviews <> b.reviews, comments = a.comments <> b.comments}

nothing :: Observed
nothing = Observed {reviews = [], comments = []}

reviewsOnly :: [Posted] -> Observed
reviewsOnly reviews = nothing {reviews}

partReview :: Int -> Text
partReview number = partReviews twoParts !! (number - 1)

-- | Each part's review as the poster posted it before part markers counted comments.
uncountedReviews :: PostPlan -> [Text]
uncountedReviews plan =
    [ bodyText (partSummary part) <> "\n\n" <> renderMarker (uncount marker)
    | (marker, part) <- toList (partMarkers plan)
    ]
  where
    uncount = \case
        PartMarker sha posted' progress index _ -> PartMarker sha posted' progress index Uncounted
        finding@(FindingMarker {}) -> finding
        summary@(SummaryMarker _) -> summary

-- | Everything the plan posts, as the bot on its head, all parts last.
allPosts :: PostPlan -> Observed
allPosts plan =
    Observed
        { reviews = map ours (partReviews plan)
        , comments =
            map ours (concatMap partComments plan.parts)
        }
  where
    ours = Posted botLogin plan.headSha

{- | Some of what the plan posts, file-level comments posted as their own
reviews among it, and bot posts of other markers.
-}
genObserved :: PostPlan -> Gen Observed
genObserved plan = do
    let everything = allPosts plan
    reviews <- Gen.subsequence everything.reviews
    comments' <- Gen.subsequence everything.comments
    asReviews <- Gen.subsequence everything.comments
    others <-
        Gen.list (Range.linear 0 3) (Posted botLogin plan.headSha <$> genMarked)
    pure Observed {reviews = reviews <> asReviews <> others, comments = comments'}

-- | The same posts by another author, or on another commit.
forge :: Sha -> Observed -> Gen Observed
forge sha observed = do
    reviews <- traverse forged observed.reviews
    comments' <- traverse forged observed.comments
    pure Observed {reviews, comments = comments'}
  where
    forged post =
        Gen.choice
            [ (\author -> post {author}) <$> Gen.element strangers
            , (\commitId -> post {commitId}) <$> Gen.filter (/= sha) genSha
            ]
    strangers =
        map
            Login
            ["github-actions", "octocat", "github-actions[bot] ", "GitHub-Actions[bot]"]

{- | A plan whose comments end with their findings' markers, as rendered.
Comments draw their findings from a small pool, so a finding often sits on
several comments, in one part or across parts.
-}
genPlan :: Gen PostPlan
genPlan = do
    round'' <- genRound
    findings <- Gen.nonEmpty (Range.linear 1 6) genFindingId
    PostPlan
        <$> genSha
        <*> pure round''
        <*> genProgress
        <*> Gen.nonEmpty (Range.linear 1 4) (genPart findings round'')

-- | Some finding sits on more than one of the plan's comments.
repeatsAFinding :: PostPlan -> Bool
repeatsAFinding plan =
    let markers = concatMap (mapMaybe parseMarker . partComments) plan.parts
     in length (nub markers) /= length markers

genPart :: NonEmpty FindingId -> Round -> Gen PostPart
genPart findings posted' =
    known
        <$> ( postPart . body
                <$> genProse
                <*> Gen.list
                    (Range.linear 0 4)
                    (PartInline <$> genPath <*> genLines <*> comment)
                <*> Gen.list (Range.linear 0 3) (PartFile <$> genPath <*> comment)
            )
  where
    comment = genComment findings posted'

genComment :: NonEmpty FindingId -> Round -> Gen Body
genComment findings posted' = do
    prose <- genProse
    fid <- Gen.element (toList findings)
    exposure <- genStated
    pure
        (body (prose <> "\n\n" <> renderMarker (FindingMarker fid posted' exposure)))

genMarked :: Gen Text
genMarked = do
    prose <- genProse
    fid <- genFindingId
    posted' <- genRound
    exposure <- genStated
    pure (prose <> "\n\n" <> renderMarker (FindingMarker fid posted' exposure))

genProse :: Gen Text
genProse = nonBlankText <$> genReviewText

twoParts :: PostPlan
twoParts =
    PostPlan
        { headSha = aSha
        , round = round' 2
        , progress = Complete
        , parts =
            known
                ( postPart
                    (body "**Changes requested.**")
                    [ PartInline
                        { path = path "src/Parser.hs"
                        , lines = oneLine (line 10)
                        , body = body inlineBody
                        }
                    ]
                    [aFile]
                )
                :| [ known
                        ( postPart
                            (body "Part 2 of 2.")
                            [ PartInline
                                { path = path "src/Lexer.hs"
                                , lines = oneLine (line 7)
                                , body = body "An unused import."
                                }
                            ]
                            []
                        )
                   ]
        }

withParts :: Int -> PostPlan
withParts count =
    twoParts
        { parts = summaryOnly "only" :| replicate (count - 1) (summaryOnly "more")
        }

summaryOnly :: Text -> PostPart
summaryOnly summary = known (postPart (body summary) [] [])

-- | A capping 'capping' should give: this plan, this many parts and comments cut.
within' :: PostPlan -> Int -> Int -> (PostPlan, NotPosted)
within' plan droppedParts droppedComments = (plan, NotPosted {droppedParts, droppedComments})

-- | The plan as capped, with what the caps cut.
capping :: PostPlan -> (PostPlan, NotPosted)
capping plan = let capped' = capPlan plan in (cappedPlan capped', cappedNotPosted capped')

-- | The plan with these parts after its own.
with :: PostPlan -> [PostPart] -> PostPlan
with plan more = plan {parts = NonEmpty.appendList plan.parts more}

onePart :: PostPart -> PostPlan
onePart part = twoParts {parts = part :| []}

-- | Two parts: a summary, then a part of this many file-level comments.
crowded :: Int -> PostPlan
crowded count = twoParts {parts = summaryOnly "first" :| [crowdedPart count]}

crowdedPart :: Int -> PostPart
crowdedPart count = known (postPart (body "crowded") [] (replicate count aFile))

anInline :: PartInline
anInline =
    PartInline
        { path = path "src/Parser.hs"
        , lines = oneLine (line 10)
        , body = body inlineBody
        }

aFile :: PartFile
aFile = PartFile {path = path "flake.nix", body = body fileBody}

inlineBody :: Text
inlineBody =
    "The parser drops the last token.\n\n"
        <> renderMarker (FindingMarker (findingId "2.blockers.1") (round' 2) Unstated)

fileBody :: Text
fileBody =
    "Pin the input.\n\n"
        <> renderMarker (FindingMarker (findingId "2.blockers.2") (round' 2) Unstated)

otherSha :: Sha
otherSha = known (parseSha (Text.replicate 40 "b"))
