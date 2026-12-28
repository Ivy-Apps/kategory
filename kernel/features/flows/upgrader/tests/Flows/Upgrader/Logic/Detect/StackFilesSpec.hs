{- | Each detector stack has its reference table in the upgrader skill, and
each table its stack: the skill reads the table a stack's 'reference' names.
-}
module Flows.Upgrader.Logic.Detect.StackFilesSpec (spec) where

import Data.Set qualified as Set
import Data.Text qualified as Text
import Flows.Upgrader.Logic.Detect.Stack (Stack, reference)
import System.Directory (listDirectory)
import System.Environment (getEnv)
import System.FilePath ((</>))
import Test.Hspec (Spec, it, shouldBe)

spec :: Spec
spec =
    it "pairs every stack with one reference table in the skill, and back" $ do
        skill <- getEnv "UPGRADER_SKILL"
        tables <- listDirectory (skill </> stacksDir)
        let want = Set.fromList (map (Text.unpack . reference) [minBound .. maxBound :: Stack])
            have = Set.fromList (map (stacksDir </>) tables)
        (Set.toList (want Set.\\ have), Set.toList (have Set.\\ want))
            `shouldBe` ([], [])
  where
    stacksDir = "references/stacks"
