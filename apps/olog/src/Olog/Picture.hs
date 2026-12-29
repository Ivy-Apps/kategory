{- | d2's SVG of an olog, made whole: the equations at a fixed size, a canvas
that holds all of them, a real size and a name.

d2 lays the equations out at 8 px per @ex@ but writes their size in @ex@,
which each viewer resolves with its own font. So the block is drawn larger or
smaller than its place, and a larger one is cut at the canvas's edge.
-}
module Olog.Picture (Picture, picture, svgFile, htmlPage, pad) where

import Control.Monad (guard)
import Data.Fixed (Milli)
import Data.Text (Text)
import Data.Text qualified as Text
import Olog.D2 (Label, oneLine, tshow)
import Text.Read (readMaybe)

-- | Only 'picture' makes one, so its canvas holds its equations.
data Picture = Picture
    { title :: Text
    , element :: Text
    -- ^ the @<svg>@ element, with no XML declaration
    }
    deriving stock (Eq, Show)

-- | The px between the drawing and the canvas's edge.
pad :: Int
pad = 20

{- | The picture of the olog with this title, from d2's SVG. Left: why not,
such as an error in the LaTeX, which d2 draws as text with exit code 0.
-}
picture :: Label -> Text -> Either Text Picture
picture label svg = case between "data-mjx-error=\"" "\"" svg of
    Just (_, message, _) -> Left ("equations.tex: " <> message)
    Nothing -> case fitted svg of
        Just (canvas, drawing) ->
            Right Picture {title, element = named title canvas drawing}
        Nothing -> Left "its SVG holds no canvas with a block of equations"
  where
    title = oneLine label

svgFile :: Picture -> Text
svgFile drawn = "<?xml version=\"1.0\" encoding=\"utf-8\"?>" <> drawn.element

{- | One file that needs no other. It opens at full size on any screen,
scrolled to the middle, since a wide drawing starts with empty space.
-}
htmlPage :: Picture -> Text
htmlPage drawn =
    Text.unlines
        [ "<!doctype html>"
        , "<html lang=\"en\">"
        , "<meta charset=\"utf-8\">"
        , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
        , "<title>" <> escaped drawn.title <> "</title>"
        , "<style>"
        , "body { margin: 0; background: white }"
        , "main { height: 100dvh; overflow: auto }"
        , "main > svg { display: block; margin: 0 auto }"
        , "</style>"
        , "<main>" <> drawn.element <> "</main>"
        , "<script>"
        , "const main = document.querySelector(\"main\");"
        , "main.scrollLeft = (main.scrollWidth - main.clientWidth) / 2;"
        , "</script>"
        , "</html>"
        ]

data Canvas = Canvas {x :: Int, y :: Int, width :: Int, height :: Int}

{- | The drawing, from its inner @<svg>@ on, with the equations' size in px
and the canvas grown to hold them. It never shrinks.
-}
fitted :: Text -> Maybe (Canvas, Text)
fitted svg = do
    (_, canvasTag, body) <- between canvasOpen ">" svg
    canvas <- canvasOf canvasTag
    (above, blockTag, below) <- between blockOpen ">" body
    (left, top) <- lastTranslation above
    blockWidth <- attribute "width" blockTag
    blockHeight <- attribute "height" blockTag
    width <- pixels blockWidth
    height <- pixels blockHeight
    let grown =
            canvas
                { width = max canvas.width (ceiling (left + width) - canvas.x + pad)
                , height = max canvas.height (ceiling (top + height) - canvas.y + pad)
                }
        block =
            Text.replace
                (sized blockWidth blockHeight)
                (sized (tshow width) (tshow height))
                blockTag
    pure
        ( grown
        , resize canvas grown (canvasOpen <> canvasTag <> above)
            <> blockOpen
            <> block
            <> resize canvas grown below
        )
  where
    canvasOpen = "<svg class=\""
    blockOpen = "<svg style=\"vertical-align:"

canvasOf :: Text -> Maybe Canvas
canvasOf tag = do
    box <- attribute "viewBox" tag
    traverse number (Text.words box) >>= \case
        [x, y, width, height] -> Just Canvas {x, y, width, height}
        _ -> Nothing

{- | Where the last group in this text is moved to: d2 places the equations
with the group around them.
-}
lastTranslation :: Text -> Maybe (Milli, Milli)
lastTranslation text = do
    let (before, after) = Text.breakOnEnd "translate(" text
    guard (not (Text.null before))
    traverse number (Text.words (Text.takeWhile (/= ')') after)) >>= \case
        [x, y] -> Just (x, y)
        _ -> Nothing

{- | A length in px. An @ex@ is 9 px: what browsers draw with DejaVu, the font
the look was approved with.
-}
pixels :: Text -> Maybe Milli
pixels size = case Text.stripSuffix "ex" size of
    Just ex -> (* 9) <$> number ex
    Nothing -> number size

{- | The canvas's size is on its @<svg>@, its background and the mask that
cuts arrows under their labels. No box is as large: the pad is between.
-}
resize :: Canvas -> Canvas -> Text -> Text
resize old new text = foldr replaceForm text [short, long, view]
  where
    replaceForm form = Text.replace (form old) (form new)
    short canvas = sized (tshow canvas.width) (tshow canvas.height)
    long canvas = sized (decimal canvas.width) (decimal canvas.height)
    decimal size = tshow size <> ".000000"
    view canvas = viewBox canvas.x canvas.y canvas

-- | The drawing in an outer @<svg>@ with its size in px and its name.
named :: Text -> Canvas -> Text -> Text
named title canvas drawing =
    Text.unwords
        [ "<svg xmlns=\"http://www.w3.org/2000/svg\""
        , "xmlns:xlink=\"http://www.w3.org/1999/xlink\""
        , "preserveAspectRatio=\"xMinYMin meet\""
        , sized (tshow canvas.width) (tshow canvas.height)
        , viewBox 0 0 canvas
        , "aria-label=\"" <> escaped title <> "\">"
        ]
        <> drawing

sized :: Text -> Text -> Text
sized width height = "width=\"" <> width <> "\" height=\"" <> height <> "\""

viewBox :: Int -> Int -> Canvas -> Text
viewBox x y canvas =
    "viewBox=\""
        <> Text.unwords (map tshow [x, y, canvas.width, canvas.height])
        <> "\""

-- | Text as HTML and XML hold it, in an attribute too.
escaped :: Text -> Text
escaped = Text.concatMap $ \case
    '&' -> "&amp;"
    '<' -> "&lt;"
    '>' -> "&gt;"
    '"' -> "&quot;"
    c -> Text.singleton c

attribute :: Text -> Text -> Maybe Text
attribute name tag = do
    (_, value, _) <- between (" " <> name <> "=\"") "\"" tag
    pure value

{- | What is before the first @open@, from it to the next @close@, and from
that @close@ on.
-}
between :: Text -> Text -> Text -> Maybe (Text, Text, Text)
between open close text = do
    let (before, found) = Text.breakOn open text
    rest <- Text.stripPrefix open found
    let (inside, after) = Text.breakOn close rest
    guard (not (Text.null after))
    pure (before, inside, after)

number :: (Read a) => Text -> Maybe a
number = readMaybe . Text.unpack
