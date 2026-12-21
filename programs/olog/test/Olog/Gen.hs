-- | Generators and builders of olog parts for the specs.
module Olog.Gen (genBody, genArrows, genSlug, withHeader, slug) where

import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Olog.D2 (
    Arrow (..),
    ArrowKind (..),
    Box (..),
    BoxKey (..),
    BoxShape (..),
    Label (..),
    header,
 )
import Olog.Slug (Slug, parseSlug)

genStatement :: Gen Text
genStatement =
    Gen.element
        [ ""
        , "# a comment"
        , "direction: up"
        , "  "
        ]

{- | Body lines the parser accepts: boxes with distinct keys, an arrow
between the first two, blank lines and comments.
-}
genBody :: Gen [Text]
genBody = do
    lines' <- Gen.list (Range.linear 0 20) genStatement
    count <- Gen.int (Range.linear 2 6)
    let boxes =
            [ "b" <> tshow n <> ": \"a thing " <> tshow n <> "\" {class: type}"
            | n <- [1 .. count]
            ]
    Gen.shuffle (lines' <> boxes <> ["b1 -> b2: \"has\" {class: aspect}"])
  where
    tshow = Text.pack . show @Int

{- | Arrows between up to 5 boxes, parallel ones and cycles included, each on
its own line.
-}
genArrows :: Gen [Arrow]
genArrows = do
    count <- Gen.int (Range.linear 0 12)
    traverse arrowAt [1 .. count]
  where
    arrowAt line = do
        source <- genBox
        target <- genBox
        label <- Gen.element ["has", "is", "reads"]
        pure Arrow {line, kind = Aspect, source, target, label = Label label}
    genBox = do
        n <- Gen.int (Range.constant 0 4)
        let key = "b" <> Text.pack (show n)
        pure Box {key = BoxKey key, label = Label ("a " <> key), shape = Plain}

-- | A slug: alphanumeric ends, any of the charset between.
genSlug :: Gen Slug
genSlug = Gen.just $ do
    first <- Gen.alphaNum
    inner <- Gen.text (Range.linear 0 8) (Gen.element @[] "ab1-_.")
    parseSlug . Text.cons first . Text.snoc inner <$> Gen.alphaNum

-- | An olog file: the header, then these body lines.
withHeader :: [Text] -> Text
withHeader lines' = header <> Text.unlines lines'

-- | A slug a spec spells out, such as @levels@.
slug :: Text -> Slug
slug name = case parseSlug name of
    Just parsed -> parsed
    Nothing -> error ("not a slug: " <> show name)
