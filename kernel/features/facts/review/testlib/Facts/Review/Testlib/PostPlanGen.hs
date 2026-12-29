-- | Post plans within every limit, and the parts they are built from.
module Facts.Review.Testlib.PostPlanGen (
    genPostPlan,
    completePlan,
    part,
    anInline,
    inlineOf,
    onFlake,
    body,
    aSha,
) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Derived.PostPlan (
    Body,
    PartFile (..),
    PartInline (..),
    PostPart,
    PostPlan (..),
    commentsPerReview,
    parseBody,
    postPart,
 )
import Facts.Review.Data.Stored.Finding (Progress (Complete), oneLine, spanning)
import Facts.Review.Testlib.FindingGen (
    genLines,
    genPath,
    genProgress,
    genReviewText,
    genRound,
 )
import Facts.Review.Testlib.Fixtures (known, line, path, round')
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.StepArtifact (Sha, nonBlankText, parseSha)
import Shared.Testlib.ArtifactGen (genSha)

-- | A plan within every limit: up to 4 parts, each full up to 'commentsPerReview'.
genPostPlan :: Gen PostPlan
genPostPlan =
    PostPlan
        <$> genSha
        <*> genRound
        <*> genProgress
        <*> Gen.nonEmpty (Range.linear 1 4) genPostPart

genPostPart :: Gen PostPart
genPostPart =
    known
        <$> ( postPart
                <$> genBody
                <*> Gen.list (Range.linear 0 commentsPerReview) genInline
                <*> Gen.list (Range.linear 0 3) (PartFile <$> genPath <*> genBody)
            )

genInline :: Gen PartInline
genInline = PartInline <$> genPath <*> genLines <*> genBody

-- | Reviewer prose over one to three lines, hostile Markdown included.
genBody :: Gen Body
genBody =
    body . Text.intercalate "\n" . map nonBlankText
        <$> Gen.list (Range.linear 1 3) genReviewText

completePlan :: PostPlan
completePlan =
    PostPlan
        { headSha = aSha
        , round = round' 2
        , progress = Complete
        , parts =
            part
                "**Changes requested.** 2 Major findings."
                [ PartInline
                    { path = path "src/Parser.hs"
                    , lines = spanning (line 10) (line 12)
                    , body =
                        body
                            "The parser drops the last token.\n\n<!-- review:F2.correctness.1 round:2 -->"
                    }
                ]
                [ onFlake
                    (body "Pin the input.\n\n<!-- review:F2.reproducibility.1 round:2 -->")
                ]
                :| [ part
                        "Part 2 of 2: the rest of the findings."
                        [ PartInline
                            { path = path "src/Lexer.hs"
                            , lines = oneLine (line 7)
                            , body = body "An unused import."
                            }
                        ]
                        []
                   ]
        }

part :: Text -> [PartInline] -> [PartFile] -> PostPart
part summary inline = known . postPart (body summary) inline

anInline :: PartInline
anInline = inlineOf (body "c")

inlineOf :: Body -> PartInline
inlineOf comment =
    PartInline {path = path "a.hs", lines = oneLine (line 1), body = comment}

onFlake :: Body -> PartFile
onFlake comment = PartFile {path = path "flake.nix", body = comment}

body :: Text -> Body
body = known . parseBody

aSha :: Sha
aSha = known (parseSha "0123456789abcdef0123456789abcdef01234567")
