{- | Where a client may differ from the manifest: the names it was not captured
for, and those that receive other texts than they hold. Its backend writes it.
-}
module AgentContext.Expected (
    Expected (..),
    Uncaptured (..),
    Deviation (..),
    parse,
    nameProblems,
    Problem (..),
    Stale (..),
    problemText,
) where

import AgentContext.Lock (Flavor (..), Key, Name, nameText)
import AgentContext.Manifest (Install (..), Manifest (..), installs)
import Data.Aeson (
    FromJSON (..),
    Value (..),
    eitherDecodeStrict,
    withObject,
    (.:),
 )
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (fold)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set, (\\))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text

data Expected = Expected
    { notCaptured :: Map Flavor Uncaptured
    , deviations :: Map Name Deviation
    }
    deriving stock (Eq, Show)

-- | Which names of a flavor have no capture.
data Uncaptured = AllNames | Only (Set Name)
    deriving stock (Eq, Show)

-- | What a name receives in place of what it holds.
data Deviation = Deviation
    { receives :: [Name]
    -- ^ One copy of what each of them holds.
    , lacks :: Set Key
    -- ^ The texts it gets no copy of, nor their lines in a list.
    }
    deriving stock (Eq, Show)

-- | Or the JSON reader's words.
parse :: ByteString -> Either Text Expected
parse = first (("not the expected data: " <>) . Text.pack) . eitherDecodeStrict

instance FromJSON Expected where
    parseJSON = withObject "expected data" $ \o ->
        Expected <$> o .: "notCaptured" <*> o .: "deviations"

instance FromJSON Uncaptured where
    parseJSON = \case
        String "all" -> pure AllNames
        names -> Only <$> parseJSON names

instance FromJSON Deviation where
    parseJSON = withObject "deviation" $ \o ->
        Deviation <$> o .: "receives" <*> o .: "lacks"

data Problem
    = NoCapture Flavor Name
    | -- | None at all, so its names are not told one by one.
      NoCaptureOf Flavor
    | StaleFlavor Flavor Stale
    | StaleName Flavor Name Stale
    | -- | No captured flavor has the name.
      StaleDeviation Name
    deriving stock (Eq, Show)

-- | Why an entry of 'notCaptured' is out of date.
data Stale = NotThere | IsCaptured
    deriving stock (Eq, Show)

{- | What the names captured in each flavor lack, and what is stale in the
expected data. The manifest has every client, a run the captures of one: only
the flavors of a captured client count.
-}
nameProblems :: Expected -> Manifest file -> Map Flavor (Set Name) -> [Problem]
nameProblems expected manifest captured =
    problems
        <> [ StaleFlavor flavor NotThere
           | flavor <- Map.keys (Map.difference expected.notCaptured flavors)
           ]
        <> map StaleDeviation (Set.toList (Map.keysSet expected.deviations \\ seen))
  where
    problems = Map.foldMapWithKey inFlavor flavors
    flavors = Map.filter ((`elem` clients) . (.client)) manifest.installed
    clients = (.client) <$> Map.intersection manifest.installed captured
    seen = fold captured <> Set.fromList [name | NoCapture _ name <- problems]
    inFlavor flavor install =
        case Map.findWithDefault (Only Set.empty) flavor expected.notCaptured of
            AllNames -> [StaleFlavor flavor IsCaptured | Map.member flavor captured]
            Only names ->
                missing flavor (installed \\ names)
                    <> stale NotThere (names \\ installed)
                    <> stale IsCaptured (foldMap (Set.intersection names) found)
              where
                stale why = map (\name -> StaleName flavor name why) . Set.toList
      where
        found = Map.lookup flavor captured
        installed = Set.filter (installs install) (Map.keysSet manifest.contexts)
    missing flavor wanted = case Map.lookup flavor captured of
        Nothing -> [NoCaptureOf flavor | not (Set.null wanted)]
        Just names -> map (NoCapture flavor) (Set.toList (wanted \\ names))

-- | One line.
problemText :: Problem -> Text
problemText = \case
    NoCapture (Flavor flavor) name -> flavor <> " " <> nameText name <> ": no capture"
    NoCaptureOf (Flavor flavor) ->
        flavor <> ": no capture, and notCaptured does not say \"all\" for it"
    StaleFlavor (Flavor flavor) why ->
        "notCaptured has " <> flavor <> ", " <> case why of
            NotThere -> "which is no flavor of the captured client"
            IsCaptured -> "which has captures"
    StaleName (Flavor flavor) name why ->
        "notCaptured has " <> nameText name <> " of " <> flavor <> ", " <> case why of
            NotThere -> "which does not install it"
            IsCaptured -> "which has its capture"
    StaleDeviation name ->
        "deviations has " <> nameText name <> ", which no captured flavor has"
