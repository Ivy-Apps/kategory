{- | What the per-rule fixtures through 'detect' (Flows.Upgrader.Logic.DetectSpec) do not
cover: the comment skip every 'Line' marker shares, a file left unread, the
files a 'Files' marker hands its predicate, and the read set 'linesRead'
derives.
-}
module Flows.Upgrader.Logic.Detect.MarkerSpec (spec) where

import Data.Text (Text)
import Flows.Upgrader.Logic.Detect.Marker (
    Marker (..),
    command,
    extension,
    file,
    holds,
    linesRead,
    treeFrom,
 )
import Flows.Upgrader.Testlib.Fixtures (pathOf, treeOf)
import Test.Hspec (Spec, describe, it, shouldBe)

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

    describe "a Files marker" $
        it "hands its predicate each read file its glob matches, with its whole text" $
            holds
                ( treeFrom
                    (map pathOf ["a.md", "b.md", "c.txt"])
                    [(pathOf "a.md", "# x\n"), (pathOf "c.txt", "y")]
                )
                (Files (extension [".md"]) (== [(pathOf "a.md", "# x\n")]))
                `shouldBe` True

    describe "linesRead" $
        it "names the globs of the Line and Files markers at any depth, and no Path's" $
            let globs =
                    linesRead
                        [ Path (file "a")
                        , Line (file "b") (command "go")
                        , AnyOf [Path (file "c"), AllOf [Line (file "d") (command "go")]]
                        , AllOf [Files (file "e") (const True)]
                        ]
             in filter (\name -> any ($ pathOf name) globs) ["a", "b", "c", "d", "e"]
                    `shouldBe` ["b", "d", "e"]

lineHolds :: Text -> Bool
lineHolds content = holds (treeOf [("f", content)]) (Line (file "f") (command "go"))
