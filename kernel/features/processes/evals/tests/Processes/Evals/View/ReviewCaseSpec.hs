module Processes.Evals.View.ReviewCaseSpec (spec) where

import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Processes.Evals.Api
import Shared.Stored.FilePath (Path (..))
import Shared.Stored.StepArtifact (NonBlank (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "readReviewCase" $ do
    it "reads what tells the bug, and leaves the keys of other readers" $
        readReviewCase
            "{\"source\":\"PR #1\",\"title\":\"Add a flag\",\"body\":\"b\",\"files\":[\"src/a.sh\",\"src/b.sh\"],\
            \\"words\":[\"extra argument\"],\"hit\":\"An extra argument is dropped.\",\"offTopic\":\"A typo.\"}"
            `shouldBe` Right
                ReviewCase
                    { files = Path "src/a.sh" :| [Path "src/b.sh"]
                    , words = NonBlank "extra argument" :| []
                    , hit = NonBlank "An extra argument is dropped."
                    , offTopic = NonBlank "A typo."
                    }

    it "refuses no files, no words, a blank word and a missing sentence" $
        mapM_ (\bytes -> readReviewCase bytes `shouldSatisfy` isLeft) refused

refused :: [ByteString]
refused =
    [ "{\"files\":[],\"words\":[\"a\"],\"hit\":\"a\",\"offTopic\":\"b\"}"
    , "{\"files\":[\"a.sh\"],\"words\":[],\"hit\":\"a\",\"offTopic\":\"b\"}"
    , "{\"files\":[\"a.sh\"],\"words\":[\" \"],\"hit\":\"a\",\"offTopic\":\"b\"}"
    , "{\"files\":[\"a.sh\"],\"words\":[\"a\"],\"hit\":\"a\"}"
    ]
