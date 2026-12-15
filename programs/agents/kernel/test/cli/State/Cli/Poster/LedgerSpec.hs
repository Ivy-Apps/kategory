module State.Cli.Poster.LedgerSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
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
    capped,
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
    Marker (..),
    Progress (..),
    Round,
    Stage (..),
    oneLine,
    renderMarker,
 )
import State.Review.FindingGen (
    genFindingId,
    genLines,
    genPath,
    genProgress,
    genReviewText,
    genRound,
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
    partInline,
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
            Hedgehog.assert (length kept <= partsCap)
            Hedgehog.assert
                (all (\part -> length (partFileLevel part) <= commentsPerReview) kept)
            sum (map (length . comments) (toList kept))
                + (cappedNotPosted capped').droppedComments
                === sum (map (length . comments) (toList plan.parts))

    describe "missing" $ do
        it "is every part and every comment when nothing is posted" $
            map counts (missing (capped twoParts) nothing) `shouldBe` [(1, 1), (0, 1)]
        it "keeps a part whose review is listed while a comment of it is not" $
            map
                (\work -> (work.marker, work.review, counts work))
                ( missing
                    (capped twoParts)
                    (reviewsOnly [bot (partReview 1)]) {comments = [bot inlineBody]}
                )
                `shouldBe` [ (partMarker twoParts 1, Reviewed, (1, 0))
                           , (partMarker twoParts 2, Unreviewed "Part 2 of 2.", (0, 1))
                           ]
        it "drops a comment the bot posted on the head" $
            map counts (missing (capped twoParts) nothing {comments = [bot inlineBody]})
                `shouldBe` [(1, 0), (0, 1)]
        it "drops a file-level comment the bot posted as a review of its own" $
            map counts (missing (capped twoParts) (reviewsOnly [bot fileBody]))
                `shouldBe` [(0, 1), (0, 1)]
        it "keeps a comment with no marker until its part's review is listed" $ do
            map
                counts
                (missing (capped twoParts) nothing {comments = [bot "An unused import."]})
                `shouldBe` [(1, 1), (0, 1)]
            map (.marker) (missing (capped twoParts) (reviewsOnly [bot (partReview 2)]))
                `shouldBe` [partMarker twoParts 1]
        it "is nothing once every review and every comment is listed" $
            missing (capped twoParts) (allPosts twoParts) `shouldBe` []
        it "ends part 1's summary alone with what the caps did not post" $ do
            let cut = capPlan (withParts (partsCap + 1))
            map (.review) (take 2 (missing cut nothing))
                `shouldBe` [ Unreviewed ("only\n\n" <> known (notPostedLine (cappedNotPosted cut)))
                           , Unreviewed "more"
                           ]

    describe "posted" $ do
        it "is true when every part of a complete round is posted" $
            posted aSha (reviewsOnly [bot (partReview 2), bot (partReview 1)])
                `shouldBe` True
        it "is false with a part missing" $
            posted aSha (reviewsOnly [bot (partReview 2)]) `shouldBe` False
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
                missing (capped plan) observed === []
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
            let before = missing (capped plan) seen
                after = missing (capped plan) (seen <+> more)
            Hedgehog.cover 10 "shrinks" (after /= before)
            Hedgehog.assert (all (`within` before) after)
        it "a marker another author or another commit posts never counts" $ hedgehog $ do
            plan <- forAll genPlan
            seen <- forAll (genObserved plan)
            forged <- forAll (genObserved plan >>= forge plan.headSha)
            let both = seen <+> forged
            missing (capped plan) both === missing (capped plan) seen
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

-- | Everything the plan posts, as the bot on its head, all parts last.
allPosts :: PostPlan -> Observed
allPosts plan =
    Observed
        { reviews = map ours (partReviews plan)
        , comments =
            map ours (concatMap comments plan.parts)
        }
  where
    ours = Posted botLogin plan.headSha

comments :: PostPart -> [Text]
comments part =
    map (\file -> bodyText file.body) (partFileLevel part)
        <> map (\comment -> bodyText comment.body) (partInline part)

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

-- | A plan whose comments end with their findings' markers, as rendered.
genPlan :: Gen PostPlan
genPlan = do
    round'' <- genRound
    PostPlan
        <$> genSha
        <*> pure round''
        <*> genProgress
        <*> Gen.nonEmpty (Range.linear 1 4) (genPart round'')

genPart :: Round -> Gen PostPart
genPart posted' =
    known
        <$> ( postPart . body
                <$> genProse
                <*> Gen.list
                    (Range.linear 0 4)
                    (PartInline <$> genPath <*> genLines <*> genComment posted')
                <*> Gen.list (Range.linear 0 3) (PartFile <$> genPath <*> genComment posted')
            )

genComment :: Round -> Gen Body
genComment posted' = do
    prose <- genProse
    fid <- genFindingId
    pure (body (prose <> "\n\n" <> renderMarker (FindingMarker fid posted')))

genMarked :: Gen Text
genMarked = do
    prose <- genProse
    fid <- genFindingId
    posted' <- genRound
    pure (prose <> "\n\n" <> renderMarker (FindingMarker fid posted'))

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

-- | The plan as capped, with what the caps cut.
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

-- | A plan of up to two parts past 'partsCap', each with up to two file-level comments past the cap.
genCrowdedPlan :: Gen PostPlan
genCrowdedPlan =
    PostPlan aSha (round' 2) Complete
        <$> Gen.nonEmpty
            (Range.linear 1 (partsCap + 2))
            ( known
                <$> ( postPart . body
                        <$> genProse
                        <*> Gen.list (Range.linear 0 commentsPerReview) (pure anInline)
                        <*> Gen.list (Range.linear 0 (commentsPerReview + 2)) (pure aFile)
                    )
            )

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
        <> renderMarker (FindingMarker (findingId "2.blockers.1") (round' 2))

fileBody :: Text
fileBody =
    "Pin the input.\n\n"
        <> renderMarker (FindingMarker (findingId "2.blockers.2") (round' 2))

otherSha :: Sha
otherSha = known (parseSha (Text.replicate 40 "b"))
