module Shared.Testlib.Golden (golden) where

import Data.Text (Text)
import Data.Text qualified as Text
import Test.Hspec.Golden (Golden (..), defaultGolden)

{- | Compares with @test/golden/<file>@. A missing file fails, rather than
being written and passing, so a check never creates what it should compare.
Every run writes the output to @test/golden/<file>.actual@, gitignored;
@just kernel accept@ moves each newer one over its golden.
-}
golden :: FilePath -> Text -> Golden String
golden file output =
    (defaultGolden file (Text.unpack output))
        { goldenFile = path
        , actualFile = Just (path <> ".actual")
        , failFirstTime = True
        }
  where
    path = "test/golden/" <> file
