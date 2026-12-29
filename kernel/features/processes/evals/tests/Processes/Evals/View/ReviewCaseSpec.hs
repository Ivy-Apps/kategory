module Processes.Evals.View.ReviewCaseSpec (spec) where

import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Facts.Review.Testlib.Fixtures (path)
import Processes.Evals.Api
import Shared.Stored.StepArtifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "readReviewCase" $ do
    it "reads what tells the bug, and leaves the keys of other readers" $
        readReviewCase
            "{\"source\":\"PR #1\",\"title\":\"Add a flag\",\"body\":\"b\",\"files\":[\"src/a.sh\",\"src/b.sh\"],\
            \\"words\":[\"extra argument\"],\"hit\":\"An extra argument is dropped.\",\"offTopic\":\"A typo.\"}"
            `shouldBe` Right
                ReviewCase
                    { files = path "src/a.sh" :| [path "src/b.sh"]
                    , words = knownNonBlank "extra argument" :| []
                    , hit = knownNonBlank "An extra argument is dropped."
                    , offTopic = knownNonBlank "A typo."
                    }

    it "refuses no files, no words, a blank word and a missing sentence" $
        traverse_ (\bytes -> readReviewCase bytes `shouldSatisfy` isLeft) refused

refused :: [ByteString]
refused =
    [ "{\"files\":[],\"words\":[\"a\"],\"hit\":\"a\",\"offTopic\":\"b\"}"
    , "{\"files\":[\"a.sh\"],\"words\":[],\"hit\":\"a\",\"offTopic\":\"b\"}"
    , "{\"files\":[\"a.sh\"],\"words\":[\" \"],\"hit\":\"a\",\"offTopic\":\"b\"}"
    , "{\"files\":[\"a.sh\"],\"words\":[\"a\"],\"hit\":\"a\"}"
    ]
