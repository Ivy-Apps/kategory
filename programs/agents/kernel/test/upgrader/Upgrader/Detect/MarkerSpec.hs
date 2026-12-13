{- | What the per-rule fixtures through 'detect' (Upgrader.DetectSpec) do not
cover: the comment skip every 'Line' marker shares, a file left unread, and
the read set 'linesRead' derives.
-}
module Upgrader.Detect.MarkerSpec (spec) where

import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)
import Upgrader.Detect.Marker (
    Marker (..),
    command,
    file,
    holds,
    linesRead,
    treeFrom,
 )
import Upgrader.Fixtures (pathOf, treeOf)

spec :: Spec
spec = do
    describe "a Line marker" $ do
        it "holds on a line of code that matches" $
            lineHolds "  go\n" `shouldBe` True
        it "skips a comment line, whatever its marker and indent" $
            map lineHolds ["# go\n", "  // go\n", "-- go\n", "\t# go\n"]
                `shouldBe` [False, False, False, False]
        it "never holds on a file left unread" $
            holds (treeFrom [pathOf "f"] []) (Line (file "f") (command "go"))
                `shouldBe` False

    describe "linesRead" $
        it "names the globs of the Line markers at any depth, and no Path's" $
            let globs =
                    linesRead
                        [ Path (file "a")
                        , Line (file "b") (command "go")
                        , AnyOf [Path (file "c"), AllOf [Line (file "d") (command "go")]]
                        ]
             in filter (\name -> any ($ pathOf name) globs) ["a", "b", "c", "d"]
                    `shouldBe` ["b", "d"]

lineHolds :: Text -> Bool
lineHolds content = holds (treeOf [("f", content)]) (Line (file "f") (command "go"))
