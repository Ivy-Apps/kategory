{- | The D2 an olog is written in, the file @olog.d2@: one statement per line,
with no style, which "Olog.Render" puts in front. It is a subset of D2, so a
check reads an olog's boxes and arrows exactly as d2 draws them:

> key: "label" {class: type}                  a box (a type)
> key: "label" {class: [type; pullback]}      a box defined as a pullback
> key: "label" {class: [type; union]}         a box, "an X or a Y"
> key -> key: "label" {class: aspect}         an arrow (an aspect)
> key <- key: "label" {class: aspect}         the same arrow, from the right key
> title: "label" {class: title; near: ...}    the title, exactly one

Blank lines and @#@ comments are skipped. Anything else, such as a
container, a nested key or an unquoted label, is refused with its line
rather than misread.

The invariant that keeps d2 and this parser reading the same file: no
accepted line holds @|@, a backtick, @\@@ or @$@, in a label or a
comment alike, and every attribute value is a bare token of letters,
digits, @_@, @.@ and @-@, or a @[...]@ list of them. So d2 meets no block
string, import or substitution, nor a quoted value, and each line is one
statement to both: none can hide the next line, say an @icon@ d2 would
inline into the SVG, behind a comment.
-}
module Olog.D2 (
    Olog,
    ologTitle,
    ologBoxes,
    ologArrows,
    Box (..),
    BoxKey (..),
    BoxShape (..),
    Arrow (..),
    Label (..),
    Refusal (..),
    parseOlog,
    refuseOpener,
    oneLine,
    tshow,
) where

import Control.Monad (foldM, when, zipWithM)
import Data.Bifunctor (first)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text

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

{- | Its ends are boxes, so naming one needs no lookup that could miss. Its
line tells two arrows with the same ends and label apart.
-}
data Arrow = Arrow
    { line :: Int
    , source :: Box
    , target :: Box
    , label :: Label
    }
    deriving stock (Eq, Show)

{- | The title, then boxes and arrows in the order the file declares them.
Only 'parseOlog' makes one, so its box keys are distinct and every arrow end
is one of its boxes.
-}
data Olog = Olog Label [Box] [Arrow]
    deriving stock (Eq, Show)

-- | The question the olog answers.
ologTitle :: Olog -> Label
ologTitle (Olog title _ _) = title

ologBoxes :: Olog -> [Box]
ologBoxes (Olog _ boxes _) = boxes

ologArrows :: Olog -> [Arrow]
ologArrows (Olog _ _ arrows) = arrows

-- | Why a file is not an olog: its 1-based line and what is wrong there.
data Refusal = Refusal
    { line :: Int
    , message :: Text
    }
    deriving stock (Eq, Show)

-- | A label on one line, as a sentence reads it.
oneLine :: Label -> Text
oneLine (Label text) = Text.replace "\n" " " text

-- | A value's 'show' as text.
tshow :: (Show a) => a -> Text
tshow = Text.pack . show

parseOlog :: Text -> Either Refusal Olog
parseOlog source = do
    statements <- zipWithM statementAt [1 ..] (Text.lines source)
    resolve (catMaybes statements)

-- | One line, by its number.
data Statement
    = ShapeLine Int BoxKey Shape
    | ArrowLine Int BoxKey BoxKey Label

-- | The title is text on the canvas: no arrow may end at it.
data Shape = BoxShaped Label BoxShape | TitleText Label

-- | A blank or comment line is no statement.
statementAt :: Int -> Text -> Either Refusal (Maybe Statement)
statementAt number raw = do
    refuseOpener number raw
    case Text.strip raw of
        "" -> Right Nothing
        line
            | "#" `Text.isPrefixOf` line -> Right Nothing
            | otherwise -> first (Refusal number) (Just <$> statement number line)

{- | Refuses a line, by its number, with a character that starts or ends a D2
block string, import or substitution.
-}
refuseOpener :: Int -> Text -> Either Refusal ()
refuseOpener number line =
    when (Text.any (`elem` ("|`@$" :: String)) line) $
        Left
            ( Refusal
                number
                "unsupported character: |, `, @ and $ open a D2 block\
                \ string, import or substitution, even in a comment"
            )

statement :: Int -> Text -> Either Text Statement
statement number line = do
    let (keys, colonRest) = Text.breakOn ":" line
    rest <-
        maybe
            (Left "unsupported statement: expected `key: \"label\" {...}`")
            Right
            (Text.stripPrefix ":" colonRest)
    keysOf keys >>= \case
        One one -> do
            boxKey <- parseKey (Text.strip one)
            (label, attributes) <- labelled rest
            shape <- shapeOf label =<< classOf attributes
            pure (ShapeLine number boxKey shape)
        Ends from to -> do
            source <- parseKey (Text.strip from)
            target <- parseKey (Text.strip to)
            (label, attributes) <- labelled rest
            classOf attributes >>= \case
                ["aspect"] -> pure (ArrowLine number source target label)
                other -> Left ("unsupported arrow class " <> showClass other)

-- | A statement's keys: one box, or an arrow's source and target.
data Keys = One Text | Ends Text Text

{- | D2's @b <- a@ is the arrow from a to b, with b ranked before a: in a
picture read downwards a function from a later part to its earlier whole keeps
the whole above.
-}
keysOf :: Text -> Either Text Keys
keysOf keys = case (Text.splitOn "->" keys, Text.splitOn "<-" keys) of
    ([one], [_]) -> Right (One one)
    ([from, to], [_]) -> Right (Ends from to)
    ([_], [to, from]) -> Right (Ends from to)
    _ -> Left "unsupported statement: one arrow per line"

parseKey :: Text -> Either Text BoxKey
parseKey name
    | Text.toLower name `elem` reservedKeys =
        Left ("unsupported key '" <> name <> "': a D2 keyword, not a box")
    | not (Text.null name) && Text.all wordChar name = Right (BoxKey name)
    | otherwise =
        Left
            ( "unsupported key '"
                <> name
                <> "': a box key is letters, digits and _, never nested"
            )

-- | An ASCII letter, a digit or @_@.
wordChar :: Char -> Bool
wordChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_'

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
    , "direction"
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
    tokenChar c = wordChar c || c `elem` (".-" :: String)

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
    ["title"] -> Right (TitleText label)
    other -> Left ("unsupported box class " <> showClass other)

showClass :: [Text] -> Text
showClass names = "[" <> Text.intercalate "; " names <> "]"

{- | Every key is declared once, on its own line, before or after the arrows
that name it: d2 would make a missing one up as an empty box.
-}
resolve :: [Statement] -> Either Refusal Olog
resolve statements = do
    shapes <- foldM declare Map.empty statements
    title <- case [(number, label) | ShapeLine number _ (TitleText label) <- statements] of
        [(_, label)] -> Right label
        [] ->
            Left
                ( Refusal
                    1
                    "no title: an olog has one line\
                    \ `title: \"question\" {class: title; near: top-center}`"
                )
        _ : (number, _) : _ -> Left (Refusal number "a second title")
    arrows <-
        sequenceA
            [ arrow shapes number from to label
            | ArrowLine number from to label <- statements
            ]
    pure
        ( Olog
            title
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
    BoxKey ->
    BoxKey ->
    Label ->
    Either Refusal Arrow
arrow shapes number from to label = do
    source <- end from
    target <- end to
    pure Arrow {line = number, source, target, label}
  where
    end key = case Map.lookup key shapes of
        Just (BoxShaped boxLabel shape) -> Right Box {key, label = boxLabel, shape}
        Just (TitleText _) ->
            refused ("'" <> keyText key <> "' is the title, not a box")
        Nothing ->
            refused ("unknown box '" <> keyText key <> "': declare it on its own line")
    refused = Left . Refusal number

keyText :: BoxKey -> Text
keyText (BoxKey text) = text
