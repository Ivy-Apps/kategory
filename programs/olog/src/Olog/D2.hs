{- | The D2 an olog is written in: the house-style 'header', then a body of
one statement per line. The body is the subset the house style uses, so a
check reads an olog's boxes and arrows exactly as d2 draws them:

> key: "label" {class: type}                  a box (a type)
> key: "label" {class: [type; pullback]}      a box defined as a pullback
> key: "label" {class: [type; union]}         a box, "an X or a Y"
> key -> key: "label" {class: aspect}         an arrow (an aspect)
> key <- key: "label" {class: aspect}         the same arrow, from the right key
> key -> key: "✓" {class: check}              a fact's mark
> title: "label" {class: title; near: ...}    the title, likewise a legend
> direction: up                               up, down, left or right

Blank lines and @#@ comments are skipped. Anything else, such as a
container, a nested key or an unquoted label, is refused with its line
rather than misread.

The invariant that keeps d2 and this parser reading the same file: no
accepted body line holds @|@, a backtick, @\@@ or @$@, in a label or a
comment alike, and every attribute value is a bare token of letters,
digits, @_@, @.@ and @-@, or a @[...]@ list of them. So d2 meets no block
string, import or substitution, nor a quoted value, and each line is one
statement to both: none can hide the next line, say an @icon@ d2 would
inline into the SVG, behind a comment.
-}
module Olog.D2 (
    header,
    Olog,
    ologBoxes,
    ologArrows,
    Box (..),
    BoxKey (..),
    BoxShape (..),
    Arrow (..),
    ArrowKind (..),
    Label (..),
    Refusal (..),
    parseOlog,
    oneLine,
) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text

-- | The house style every olog starts with, byte for byte.
header :: Text
header = Text.unlines headerLines

-- | A box's key: letters, digits and @_@, so it needs no D2 quoting.
newtype BoxKey = BoxKey Text
    deriving stock (Eq, Ord, Show)

-- | A label as drawn: D2's @\\n@ escapes are line breaks here.
newtype Label = Label Text
    deriving stock (Eq, Show)

data BoxShape = Plain | Pullback | Union
    deriving stock (Eq, Show)

data Box = Box
    { key :: BoxKey
    , label :: Label
    , shape :: BoxShape
    }
    deriving stock (Eq, Show)

-- | An aspect is a function between types; a fact arrow only carries a ✓.
data ArrowKind = Aspect | Fact
    deriving stock (Eq, Show)

{- | Its ends are boxes, so naming one needs no lookup that could miss. Its
line tells two arrows with the same ends and label apart.
-}
data Arrow = Arrow
    { line :: Int
    , kind :: ArrowKind
    , source :: Box
    , target :: Box
    , label :: Label
    }
    deriving stock (Eq, Show)

{- | Boxes and arrows in the order the file declares them. Only 'parseOlog'
makes one, so its box keys are distinct and every arrow end is one of its
boxes.
-}
data Olog = Olog [Box] [Arrow]
    deriving stock (Eq, Show)

ologBoxes :: Olog -> [Box]
ologBoxes (Olog boxes _) = boxes

ologArrows :: Olog -> [Arrow]
ologArrows (Olog _ arrows) = arrows

-- | Why a file is not an olog: its 1-based line and what is wrong there.
data Refusal = Refusal
    { line :: Int
    , message :: Text
    }
    deriving stock (Eq, Show)

-- | A label on one line, as a sentence reads it.
oneLine :: Label -> Text
oneLine (Label text) = Text.replace "\n" " " text

parseOlog :: Text -> Either Refusal Olog
parseOlog source = do
    body <- stripHeader 1 headerLines (Text.lines source)
    statements <-
        traverse
            (uncurry statementAt)
            (zip [length headerLines + 1 ..] body)
    resolve (catMaybes statements)

stripHeader :: Int -> [Text] -> [Text] -> Either Refusal [Text]
stripHeader number expected actual = case (expected, actual) of
    ([], body) -> Right body
    (want : wants, got : rest)
        | want == got -> stripHeader (number + 1) wants rest
    _ ->
        Left
            ( Refusal
                number
                "differs from the house-style header: start the file with\
                \ what `olog header` prints"
            )

-- | One body line, numbered in the whole file.
data Statement
    = ShapeLine Int BoxKey Shape
    | ArrowLine Int ArrowKind BoxKey BoxKey Label

-- | A title or legend is text on the canvas: no arrow may end at it.
data Shape = BoxShaped Label BoxShape | Text

-- | A blank, comment or direction line is no statement.
statementAt :: Int -> Text -> Either Refusal (Maybe Statement)
statementAt number raw = case Text.strip raw of
    line
        | Text.any (`elem` opener) line ->
            Left
                ( Refusal
                    number
                    "unsupported character: |, `, @ and $ open a D2 block\
                    \ string, import or substitution, even in a comment"
                )
    "" -> Right Nothing
    line
        | "#" `Text.isPrefixOf` line -> Right Nothing
        | otherwise -> first (Refusal number) (statement number line)

-- | The characters that start a D2 block string, import or substitution.
opener :: String
opener = "|`@$"

statement :: Int -> Text -> Either Text (Maybe Statement)
statement number line = do
    let (keys, colonRest) = Text.breakOn ":" line
    rest <-
        maybe
            (Left "unsupported statement: expected `key: \"label\" {...}`")
            Right
            (Text.stripPrefix ":" colonRest)
    keysOf keys >>= \case
        One one -> case Text.strip one of
            "direction" -> Nothing <$ direction (Text.strip rest)
            name -> do
                boxKey <- parseKey name
                (label, attributes) <- labelled rest
                shape <- shapeOf label =<< classOf attributes
                pure (Just (ShapeLine number boxKey shape))
        Ends from to -> do
            source <- parseKey (Text.strip from)
            target <- parseKey (Text.strip to)
            (label, attributes) <- labelled rest
            kind <- arrowKind label =<< classOf attributes
            pure (Just (ArrowLine number kind source target label))

-- | A statement's keys: one box, or an arrow's source and target.
data Keys = One Text | Ends Text Text

{- | D2's @b <- a@ is the arrow from a to b, with b ranked before a: under
@direction: down@ a function from a later part to its earlier whole keeps
the whole above.
-}
keysOf :: Text -> Either Text Keys
keysOf keys = case (Text.splitOn "->" keys, Text.splitOn "<-" keys) of
    ([one], [_]) -> Right (One one)
    ([from, to], [_]) -> Right (Ends from to)
    ([_], [to, from]) -> Right (Ends from to)
    _ -> Left "unsupported statement: one arrow per line"

direction :: Text -> Either Text ()
direction = \case
    "up" -> Right ()
    "down" -> Right ()
    "left" -> Right ()
    "right" -> Right ()
    other -> Left ("unsupported direction '" <> other <> "'")

parseKey :: Text -> Either Text BoxKey
parseKey name
    | Text.toLower name `elem` reservedKeys =
        Left ("unsupported key '" <> name <> "': a D2 keyword, not a box")
    | not (Text.null name) && Text.all keyChar name = Right (BoxKey name)
    | otherwise =
        Left
            ( "unsupported key '"
                <> name
                <> "': a box key is letters, digits and _, never nested"
            )
  where
    keyChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_'

{- | D2's reserved keys a box key could spell, matched case-blind as d2
does. As a top-level key one sets a field of the diagram, not a box: an
@icon@ or @link@ names a file or URL d2 fetches into the SVG.
-}
reservedKeys :: [Text]
reservedKeys =
    [ "label"
    , "desc"
    , "shape"
    , "icon"
    , "constraint"
    , "tooltip"
    , "link"
    , "near"
    , "width"
    , "height"
    , "top"
    , "left"
    , "class"
    , "classes"
    , "vars"
    , "style"
    , "layers"
    , "scenarios"
    , "steps"
    ]

-- | A quoted label, then one attribute block ending the line.
labelled :: Text -> Either Text (Label, [Attribute])
labelled text = case Text.uncons (Text.strip text) of
    Just ('"', quoted) -> do
        (label, rest) <- unquote "" quoted
        attributes <- attributeBlock (Text.strip rest)
        pure (label, attributes)
    _ ->
        Left
            "unsupported statement: a label is quoted, and containers are\
            \ not part of an olog"

-- | Reads up to the closing quote; @acc@ holds the label so far, reversed.
unquote :: String -> Text -> Either Text (Label, Text)
unquote acc text = case Text.uncons text of
    Nothing -> Left "unterminated label"
    Just ('"', rest) -> Right (Label (Text.pack (reverse acc)), rest)
    Just ('\\', rest) -> case Text.uncons rest of
        Just ('n', more) -> unquote ('\n' : acc) more
        Just ('"', more) -> unquote ('"' : acc) more
        Just ('\\', more) -> unquote ('\\' : acc) more
        _ -> Left "unsupported escape in a label: only \\n, \\\" and \\\\"
    Just (c, rest) -> unquote (c : acc) rest

data Attribute = Attribute Text Value

-- | A bare value, or a list such as @[type; union]@.
data Value = Single Text | Many [Text]

attributeBlock :: Text -> Either Text [Attribute]
attributeBlock text =
    case Text.stripPrefix "{" text >>= Text.stripSuffix "}" of
        Just inner
            | Text.any (`elem` ['{', '}']) inner ->
                Left "unsupported attributes: no nested {...} block"
            | otherwise -> traverse attribute (items inner)
        Nothing ->
            Left "unsupported statement: the line ends with one {...} block"

-- | Splits on the semicolons outside a @[...]@ list.
items :: Text -> [Text]
items = filter (not . Text.null) . map Text.strip . go 0 ""
  where
    go :: Int -> String -> Text -> [Text]
    go depth acc text = case Text.uncons text of
        Nothing -> [Text.pack (reverse acc)]
        Just (';', rest)
            | depth == 0 -> Text.pack (reverse acc) : go depth "" rest
        Just ('[', rest) -> go (depth + 1) ('[' : acc) rest
        Just (']', rest) -> go (depth - 1) (']' : acc) rest
        Just (c, rest) -> go depth (c : acc) rest

attribute :: Text -> Either Text Attribute
attribute item = case Text.breakOn ":" item of
    (name, colonValue)
        | Just raw <- Text.stripPrefix ":" colonValue
        , allowedAttribute (Text.strip name)
        , value <- Text.strip raw
        , not (Text.null value) ->
            Attribute (Text.strip name) <$> parseValue value
    _ -> Left ("unsupported attribute '" <> item <> "'")

{- | Layout and style only: a key that changes what a statement means,
such as @shape@ or @label@, is refused.
-}
allowedAttribute :: Text -> Bool
allowedAttribute name =
    name `elem` ["class", "near", "width", "height"]
        || "style." `Text.isPrefixOf` name

parseValue :: Text -> Either Text Value
parseValue value =
    case Text.stripPrefix "[" value >>= Text.stripSuffix "]" of
        Just inner -> Many <$> traverse (token . Text.strip) (Text.splitOn ";" inner)
        Nothing -> Single <$> token value

-- | A bare word: d2 reads nothing in it but the word.
token :: Text -> Either Text Text
token text
    | not (Text.null text) && Text.all tokenChar text = Right text
    | otherwise =
        Left
            ( "unsupported value '"
                <> text
                <> "': a value is letters, digits, _, . and -, unquoted"
            )
  where
    tokenChar c =
        isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("_.-" :: String)

classOf :: [Attribute] -> Either Text [Text]
classOf attributes = case [value | Attribute "class" value <- attributes] of
    [Single name] -> Right [name]
    [Many names] -> Right names
    [] -> Left "missing class"
    _ -> Left "one class attribute per statement"

shapeOf :: Label -> [Text] -> Either Text Shape
shapeOf label = \case
    ["type"] -> Right (BoxShaped label Plain)
    ["type", "pullback"] -> Right (BoxShaped label Pullback)
    ["type", "union"] -> Right (BoxShaped label Union)
    ["title"] -> Right Text
    ["legend"] -> Right Text
    other -> Left ("unsupported box class " <> showClass other)

arrowKind :: Label -> [Text] -> Either Text ArrowKind
arrowKind (Label label) = \case
    ["aspect"] -> Right Aspect
    ["check"]
        | label == "✓" -> Right Fact
        | otherwise -> Left "a check arrow's label is \"✓\": a fact has no name"
    other -> Left ("unsupported arrow class " <> showClass other)

showClass :: [Text] -> Text
showClass names = "[" <> Text.intercalate "; " names <> "]"

{- | Every key is declared once, on its own line, before or after the arrows
that name it: d2 would make a missing one up as an empty box.
-}
resolve :: [Statement] -> Either Refusal Olog
resolve statements = do
    shapes <- foldM declare Map.empty statements
    arrows <-
        sequenceA
            [ arrow shapes number kind from to label
            | ArrowLine number kind from to label <- statements
            ]
    pure
        ( Olog
            [ Box {key, label, shape}
            | ShapeLine _ key (BoxShaped label shape) <- statements
            ]
            arrows
        )
  where
    declare shapes = \case
        ShapeLine number key shape
            | Map.member key shapes ->
                Left (Refusal number ("key '" <> keyText key <> "' declared twice"))
            | otherwise -> Right (Map.insert key shape shapes)
        ArrowLine {} -> Right shapes

arrow ::
    Map BoxKey Shape ->
    Int ->
    ArrowKind ->
    BoxKey ->
    BoxKey ->
    Label ->
    Either Refusal Arrow
arrow shapes number kind from to label = do
    source <- end from
    target <- end to
    pure Arrow {line = number, kind, source, target, label}
  where
    end key = case Map.lookup key shapes of
        Just (BoxShaped boxLabel shape) -> Right Box {key, label = boxLabel, shape}
        Just Text ->
            Left
                ( Refusal
                    number
                    ("'" <> keyText key <> "' is a title or legend, not a box")
                )
        Nothing ->
            Left
                ( Refusal
                    number
                    ( "unknown box '"
                        <> keyText key
                        <> "': declare it on its own line"
                    )
                )

keyText :: BoxKey -> Text
keyText (BoxKey text) = text

{- | The lines of 'header'. Its unused @level@ class is left out: grey and
dashed, it would break "no colours" and read as a union.
-}
headerLines :: [Text]
headerLines =
    [ "# Olog house style v3. Boxes = types, arrows = aspects, ✓ = facts."
    , "vars: {"
    , "  d2-config: {"
    , "    theme-id: 0"
    , "    pad: 20"
    , "    sketch: false"
    , "  }"
    , "}"
    , ""
    , "classes: {"
    , "  type: {"
    , "    shape: rectangle"
    , "    style: {"
    , "      fill: white"
    , "      stroke: black"
    , "      stroke-width: 1"
    , "      font-color: black"
    , "      font-size: 16"
    , "      border-radius: 0"
    , "      bold: false"
    , "    }"
    , "  }"
    , "  # a box defined as a pullback: compose as [type; pullback]"
    , "  pullback: {"
    , "    style.double-border: true"
    , "  }"
    , "  # \"a X or a Y\": compose as [type; union]"
    , "  union: {"
    , "    style.stroke-dash: 4"
    , "  }"
    , "  aspect: {"
    , "    style: {"
    , "      stroke: black"
    , "      stroke-width: 1"
    , "      font-color: black"
    , "      font-size: 14"
    , "      italic: true"
    , "    }"
    , "  }"
    , "  # the invisible arrow that carries a fact's ✓ into its region"
    , "  check: {"
    , "    style: {"
    , "      stroke: transparent"
    , "      font-color: black"
    , "      font-size: 20"
    , "      italic: false"
    , "    }"
    , "  }"
    , "  title: {"
    , "    shape: text"
    , "    style: {"
    , "      font-size: 20"
    , "      bold: false"
    , "    }"
    , "  }"
    , "  legend: {"
    , "    shape: text"
    , "    style: {"
    , "      font-color: \"#666666\""
    , "      font-size: 12"
    , "    }"
    , "  }"
    , "}"
    ]
