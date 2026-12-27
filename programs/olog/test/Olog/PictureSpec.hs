module Olog.PictureSpec (spec) where

import Data.Fixed (Milli)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Olog.D2 (Label (..), tshow)
import Olog.Picture
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the canvas" $ do
        it "never shrinks, and holds the whole block and the pad" $ hedgehog $ do
            drawing <- forAll genDrawing
            let (width, height) = canvasOf (svgOf drawing)
                right = drawing.left + 9 * drawing.exWidth
                bottom = drawing.top + 9 * drawing.exHeight
                fits edge size = edge + fromIntegral pad <= fromIntegral size
            cover 20 "block past the canvas" (not (fits bottom drawing.height))
            cover 5 "block inside the canvas" $
                fits bottom drawing.height && fits right drawing.width
            assert (width >= drawing.width && height >= drawing.height)
            assert (fits right (width - 9) && fits bottom (height - 55))

        it "is not changed by a second pass" $ hedgehog $ do
            once <- svgOf <$> forAll genDrawing
            fmap svgFile (picture (Label "Why?") once) === Right once

    describe "the SVG" $ do
        it "has one size on its frame, canvas, background and mask" $
            svgOf small
                `shouldBe` "<?xml version=\"1.0\" encoding=\"utf-8\"?>\
                           \<svg xmlns=\"http://www.w3.org/2000/svg\"\
                           \ xmlns:xlink=\"http://www.w3.org/1999/xlink\"\
                           \ preserveAspectRatio=\"xMinYMin meet\"\
                           \ width=\"200\" height=\"265\" viewBox=\"0 0 200 265\"\
                           \ aria-label=\"Why?\">\
                           \<svg class=\"d2-1 d2-svg\" width=\"200\" height=\"265\"\
                           \ viewBox=\"-9 -55 200 265\">\
                           \<rect x=\"-9.000000\" width=\"200.000000\" height=\"265.000000\"/>\
                           \<g transform=\"translate(10.000000 100.000000)\">\
                           \<svg style=\"vertical-align: -1ex;\"\
                           \ width=\"90.000\" height=\"90.000\"></svg></g>\
                           \<mask width=\"200\" height=\"265\"></mask></svg></svg>"

        it "is refused with the message of a LaTeX error" $
            picture (Label "Why?") "<g data-mjx-error=\"Undefined control sequence \\foo\">"
                `shouldBe` Left "equations.tex: Undefined control sequence \\foo"

    it "names the olog, escaped, on one line, in the SVG and the page" $ do
        let drawn = picture (Label "is a < \"b\"\n& c?") (d2Svg small)
            name = "is a &lt; &quot;b&quot; &amp; c?"
        fmap svgFile drawn
            `shouldSatisfy` any (Text.isInfixOf ("aria-label=\"" <> name <> "\""))
        fmap htmlPage drawn
            `shouldSatisfy` any (Text.isInfixOf ("<title>" <> name <> "</title>"))
  where
    small =
        Drawing
            { width = 200
            , height = 150
            , left = 10
            , top = 100
            , exWidth = 10
            , exHeight = 10
            }

-- | What d2 decides about a drawing: its canvas and its block of equations.
data Drawing = Drawing
    { width, height :: Int
    , left, top, exWidth, exHeight :: Milli
    }
    deriving stock (Show)

genDrawing :: Gen Drawing
genDrawing = do
    width <- Gen.int (Range.linear 1 1000)
    height <- Gen.int (Range.linear 1 6000)
    left <- fromIntegral <$> Gen.int (Range.linearFrom 0 (-200) 500)
    top <- fromIntegral <$> Gen.int (Range.linearFrom 0 (-50) 6000)
    exWidth <- milli 80
    exHeight <- milli 200
    pure Drawing {width, height, left, top, exWidth, exHeight}
  where
    milli most = (/ 1000) . fromIntegral <$> Gen.int (Range.linear 1 (most * 1000))

-- | The SVG d2 0.7.1 draws, cut to the parts that hold a size.
d2Svg :: Drawing -> Text
d2Svg drawing =
    mconcat
        [ "<?xml version=\"1.0\" encoding=\"utf-8\"?><svg viewBox=\"0 0 "
        , tshow drawing.width <> " " <> tshow drawing.height <> "\">"
        , "<svg class=\"d2-1 d2-svg\" " <> size ""
        , " viewBox=\"-9 -55 " <> tshow drawing.width <> " " <> tshow drawing.height
        , "\"><rect x=\"-9.000000\" " <> size ".000000" <> "/>"
        , "<g transform=\"translate("
        , tshow drawing.left <> "000 " <> tshow drawing.top <> "000)\">"
        , "<svg style=\"vertical-align: -1ex;\" width=\"" <> tshow drawing.exWidth
        , "ex\" height=\"" <> tshow drawing.exHeight <> "ex\"></svg></g>"
        , "<mask " <> size "" <> "></mask></svg></svg>"
        ]
  where
    size decimals =
        "width=\""
            <> tshow drawing.width
            <> decimals
            <> "\" height=\""
            <> tshow drawing.height
            <> decimals
            <> "\""

svgOf :: Drawing -> Text
svgOf = either (error . Text.unpack) svgFile . picture (Label "Why?") . d2Svg

-- | The width and height of the outermost @<svg>@.
canvasOf :: Text -> (Int, Int)
canvasOf svg = (size " width=\"", size " height=\"")
  where
    size name =
        read
            . Text.unpack
            . Text.takeWhile (/= '"')
            . Text.drop (Text.length name)
            . snd
            $ Text.breakOn name svg
