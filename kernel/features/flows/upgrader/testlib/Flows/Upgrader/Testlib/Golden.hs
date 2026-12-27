module Flows.Upgrader.Testlib.Golden (golden) where

import Data.Text (Text)
import Data.Text qualified as Text
import Test.Hspec.Golden (Golden (..), defaultGolden)

{- | Compares with @features/flows/upgrader/testlib/golden/<file>@. A missing
file fails, rather than being written and passing, so a check never creates
what it should compare; delete the file and run the suite twice to accept a
new output. The twin of testlib/Shared/Testlib/Golden.hs: the suites share no
test module.
-}
golden :: FilePath -> Text -> Golden String
golden file output =
    (defaultGolden file (Text.unpack output))
        { goldenFile = "features/flows/upgrader/testlib/golden/" <> file
        , actualFile = Nothing
        , failFirstTime = True
        }
