module Processes.Relay.View.SuccessorSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Processes.Relay.Data.Derived.Successor
import Processes.Relay.View.Successor (readAsked, utf8Path)
import Shared.Stored.Artifact (absPath)
import Shared.Stored.StepArtifact (knownNonBlank)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the answer of state relay successor" $ do
    it "is the session's name and folder, and nothing of its resume line" $
        Just (went (start <> name <> resume <> folder))
            `shouldBe` (Goes . Successor (knownNonBlank "fix: the bug") <$> absPath "/work/a b")

    it "is its refusal, in its own words" $
        readAsked (ExitFailure 2) "" "no handover\nfix: x\n"
            `shouldBe` Refuses "no handover\nfix: x\n"

    it "is none without a name, or a folder that is absolute UTF-8"
        $ for_
            [ folder
            , name
            , name <> "successor dir: work\n"
            , name <> "successor dir: /\xff\n"
            ]
        $ \output -> went output `shouldBe` NoAnswer

    it "names no other folder for one that is not UTF-8" $
        utf8Path "/\xff" `shouldBe` Nothing
  where
    went output = readAsked ExitSuccess output ""
    start, name, resume, folder :: ByteString
    start = "relay: restart 2 of run r\n"
    name = "session name: fix: the bug\n"
    resume = "resume with: state init --resume r\n"
    folder = "successor dir: /work/a b\n"
