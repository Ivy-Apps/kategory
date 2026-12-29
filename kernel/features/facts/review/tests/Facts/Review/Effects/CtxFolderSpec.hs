-- | Reading the folder @ctx diff@ wrote, without running @ctx@.
module Facts.Review.Effects.CtxFolderSpec (spec) where

import Data.Foldable (for_)
import Data.Text qualified as Text
import Facts.Review.Effects.Ctx (CtxFailed (..))
import Facts.Review.Effects.Impl.Ctx (readFolder)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldThrow)

spec :: Spec
spec = describe "Facts.Review.Effects.Ctx.readFolder" $
    it "fails naming the missing attributes file, as an older ctx writes none" $
        withSystemTempDirectory "ctx-folder" $ \dir -> do
            for_ ["index", "status", "diff", "rules", "similar"] $ \name ->
                writeFile (dir </> name) ""
            readFolder dir `shouldThrow` \(CtxFailed message) ->
                "no attributes file" `Text.isInfixOf` message
