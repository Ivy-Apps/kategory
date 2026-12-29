module Shared.ShellCommandSpec (spec) where

import Data.Text qualified as Text
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.ShellCommand (Segment (..), segments)
import Shared.Stored.StepArtifact (shellWord)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec =
    describe "Shared.ShellCommand" $ do
        it "a_shell_word_reads_back_whole_line_breaks_and_quotes_included" . hedgehog $ do
            word <-
                forAll
                    ( Text.pack
                        <$> Gen.string
                            (Range.linear 0 20)
                            (Gen.frequency [(3, Gen.element ("\n'\"\\$ " :: String)), (7, Gen.unicode)])
                    )
            fmap (map (.tokens)) (segments ("state " <> shellWord word))
                === Just [["state", word]]
