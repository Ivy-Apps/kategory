{- | What a client adds to our texts, as a lock: the shape of its own text, and
its tools. A client update then shows as a changed lock, an edit of our prose
does not.
-}
module AgentContext.Record (
    build,
    Refusal (..),
    refusalText,
) where

import AgentContext.Client (Client, ToolName (..), clientMasks)
import AgentContext.Delivery (
    Capture (..),
    Owner (..),
    Part (..),
    Request (..),
    Sender (..),
    Split (..),
    ToolBlocks (..),
 )
import AgentContext.Lock (
    Flavor,
    Key (..),
    Lock,
    Name,
    Provides (..),
    Row,
    flavorText,
    mkLock,
    nameText,
    rowOf,
 )
import AgentContext.Lock qualified as Lock
import AgentContext.Section (Section (..), SectionName (..))
import AgentContext.Section qualified as Section
import Data.Bifunctor (first)
import Data.Foldable (toList, traverse_)
import Data.List (sortOn, (\\))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text

-- | A name's rows: those of its texts, then of each tool, by the tool's name.
data Shape = Shape {texts :: [Row], tools :: [(ToolName, [Row])]}

{- | The record of one flavor. A shape several names have is there once, keyed by
the first of them, and so is a tool. The order of the captures does not matter.
-}
build :: NonEmpty (Capture, Split) -> Either Refusal Lock
build captures@((one, _) :| others) = do
    traverse_
        (Left . TwoFlavors one.flavor)
        [other.flavor | (other, _) <- others, other.flavor /= one.flavor]
    traverse_ (Left . NameTwice) (names \\ Set.toList (Set.fromList names))
    first NotALock $
        mkLock
            ( Map.fromList $
                [(key, rows) | (rows, key) <- Map.toList shapeKeys]
                    <> [(key, rows) | ((_, rows), key) <- Map.toList toolKeys]
            )
            (Map.fromList [(name, keysOf shape) | (name, shape) <- shapes])
            (Map.singleton one.flavor provides)
  where
    names = [capture.name | (capture, _) <- toList captures]
    shapes =
        sortOn
            (nameText . fst)
            [(capture.name, shapeOf result) | (capture, result) <- toList captures]
    shapeKeys = firstOf [(shape.texts, Key (nameText name)) | (name, shape) <- shapes]
    toolKeys =
        firstOf
            [ (tool, Key (nameText name <> " tool " <> (fst tool).text))
            | (name, shape) <- shapes
            , tool <- shape.tools
            ]
    keysOf shape =
        foldMap toList $
            Map.lookup shape.texts shapeKeys
                : [Map.lookup tool toolKeys | tool <- shape.tools]
    provides =
        Provides
            { contexts = Set.fromList names
            , everyAgent = Set.empty
            , files = Set.empty
            }

-- | Keeps the first key of each value.
firstOf :: (Ord a) => [(a, Key)] -> Map a Key
firstOf = Map.fromListWith (\_ earlier -> earlier)

shapeOf :: Split -> Shape
shapeOf result =
    Shape
        { texts = foldMap (uncurry rows) result.request.texts
        , tools =
            [ ( tool.name
              , rows "tool description" tool.description <> rows "tool schema" tool.schema
              )
            | tool <- result.request.tools
            ]
        }
  where
    rows = rowsOf result.client

-- | A block's sections, each named after the block too.
rowsOf :: Client -> Text -> [Part] -> [Row]
rowsOf client block = map (rowOf . named) . Section.split . clientMasks client . marked
  where
    named Section {name = SectionName heading, text} =
        Section {name = SectionName (block <> ": " <> heading), text}

{- | The client's text, with one mark for a run of parts that are not its own.
Blanks between two of them are part of the run: one more text is no change of
the client.
-}
marked :: [Part] -> Text
marked = \case
    a : blank : b : rest
        | blank.owner == Client
        , Text.null (Text.strip blank.text)
        , isSameRun a b ->
            marked (b : rest)
    a : b : rest | isSameRun a b -> marked (b : rest)
    part : rest -> shown part <> marked rest
    [] -> ""
  where
    isSameRun a b = isJust (mark a.owner) && mark a.owner == mark b.owner
    shown part = fromMaybe part.text (mark part.owner)

mark :: Owner -> Maybe Text
mark = \case
    Ours _ -> Just "<ours>"
    SentBy Kernel -> Just "<kernel>"
    SentBy Brief -> Just "<brief>"
    Client -> Nothing

-- | Why captures make no record.
data Refusal
    = TwoFlavors Flavor Flavor
    | NameTwice Name
    | -- | Such as a request with one tool twice.
      NotALock Lock.Refusal
    deriving stock (Eq, Show)

refusalText :: Refusal -> Text
refusalText = \case
    TwoFlavors one other ->
        "a record is of one flavor, not of "
            <> flavorText one
            <> " and "
            <> flavorText other
    NameTwice name -> "two captures of " <> nameText name
    NotALock refusal -> Lock.refusalText refusal
