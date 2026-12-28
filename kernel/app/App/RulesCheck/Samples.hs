{- | The frozen samples of saved events, and whether a commit still holds each one
of another. They live in one @golden@ folder, which may move:

@
golden/events/\<type>/v\<N>.json         one sample
golden/events/\<type>/v\<N>/\<case>.json  one more of that version
golden/event-cases.tsv                 one sample a line
golden/CHANGELOG.md                    the versions that may go
@

A type may hold a slash, as in @security/pick.final@.
-}
module App.RulesCheck.Samples (
    Golden (..),
    EventVersion,
    Samples,
    goldenIn,
    samplesIn,
    droppedVersions,
    skippedLines,
    goneLines,
) where

import Control.Monad (guard, unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (traverse_)
import Data.List (inits, stripPrefix, tails, unfoldr, (\\))
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.Read qualified as Read
import Data.Time (Day)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Numeric.Natural (Natural)

-- | The files of one commit's golden folder: as git's ids, then as their bytes.
data Golden file = Golden
    { events :: NonEmpty (EventVersion, file)
    , cases :: file
    , changelog :: Maybe file
    }
    deriving stock (Foldable, Functor, Traversable)

data EventVersion = EventVersion {eventType :: Text, number :: Natural}
    deriving stock (Eq, Ord, Show)

data Sample = Sample {version :: EventVersion, payload :: ByteString}
    deriving stock (Eq, Ord)

{- | How often each sample stands there. The count matters: a file can repeat a
line of the TSV, and a change to one of the two must show.
-}
type Samples = Map Sample Int

-- | Finds the golden folder among a commit's files, each by its path from the root.
goldenIn :: [(Text, file)] -> Either Text (Golden file)
goldenIn files = do
    root <- case nubOrd (mapMaybe (goldenRoot . fst) paths) of
        [one] -> Right one
        [] -> Left "there is no golden/events and no golden/event-cases.tsv"
        many ->
            Left . ("samples stand in more than one folder: " <>) $
                Text.intercalate ", " (map (Text.intercalate "/") many)
    let below = [(rest, file) | (path, file) <- paths, Just rest <- [stripPrefix root path]]
    events <-
        sequenceA [(,file) <$> versionAt path | ("events" : path, file) <- below]
    Golden
        <$> maybe (Left "golden/events holds no sample") Right (nonEmpty events)
        <*> maybe
            (Left "there is no golden/event-cases.tsv")
            Right
            (lookup [casesFile] below)
        <*> pure (lookup ["CHANGELOG.md"] below)
  where
    paths = map (first (Text.splitOn "/")) files

-- | The golden folder a sample's path stands in, itself included.
goldenRoot :: [Text] -> Maybe [Text]
goldenRoot path =
    listToMaybe
        [ above <> ["golden"]
        | (above, "golden" : below) <- zip (inits path) (tails path)
        , isSample below
        ]
  where
    isSample = \case
        "events" : _ : _ -> True
        below -> below == [casesFile]

casesFile :: Text
casesFile = "event-cases.tsv"

-- | The version of the sample at this path below @golden/events@.
versionAt :: [Text] -> Either Text EventVersion
versionAt path = maybe (Left refusal) Right $ do
    file : folder : above <- Just (reverse path)
    name <- Text.stripSuffix ".json" file
    case (versionNumber name, versionNumber folder) of
        (Just number, Nothing) -> Just (version (folder : above) number)
        (Nothing, Just number)
            | not (Text.null name || null above) -> Just (version above number)
        _ -> Nothing
  where
    version above number =
        EventVersion {eventType = Text.intercalate "/" (reverse above), number}
    refusal =
        "golden/events/"
            <> Text.intercalate "/" path
            <> " is neither <type>/v<N>.json nor <type>/v<N>/<case>.json,\
               \ where no case is named v<N>"

-- | The number of @v\<N>@: from 1, with no leading zero.
versionNumber :: Text -> Maybe Natural
versionNumber text = numberIn =<< Text.stripPrefix "v" text

numberIn :: Text -> Maybe Natural
numberIn digits = case Read.decimal digits of
    Right (number, "") | not ("0" `Text.isPrefixOf` digits) -> Just number
    _ -> Nothing

samplesIn :: Golden ByteString -> Either Text Samples
samplesIn golden = do
    cases <- casesIn golden.cases
    pure . Map.fromListWith (+) . map (,1) $
        cases <> foldMap (pure . fileSample) golden.events
  where
    fileSample (version, bytes) = Sample {version, payload = withoutNewline bytes}

-- | The samples of the TSV, one for each line below its header.
casesIn :: ByteString -> Either Text [Sample]
casesIn bytes = case Char8.split '\n' (withoutNewline bytes) of
    "type\tversion\tpayload" : rows@(_ : _) -> traverse row (zip [2 :: Int ..] rows)
    _ ->
        Left
            "event-cases.tsv is not the header type, version, payload with a case below it"
  where
    row (line, text) = maybe (Left (refusal line)) Right $ do
        [eventType, digits, payload] <- Just (Char8.split '\t' text)
        guard . not $ Char8.null eventType || Char8.null payload
        number <- numberIn (decodeUtf8Lenient digits)
        pure
            Sample
                { version = EventVersion {eventType = decodeUtf8Lenient eventType, number}
                , payload
                }
    refusal line =
        "event-cases.tsv line "
            <> Text.pack (show line)
            <> " is not a type, a version and a payload"

-- | A final newline is not content: a case moved from the TSV to a file gains one.
withoutNewline :: ByteString -> ByteString
withoutNewline bytes = fromMaybe bytes (Char8.stripSuffix "\n" bytes)

{- | The versions a CHANGELOG lets go: each a heading
@## [\<type> v\<N>] - YYYY-MM-DD [DROPPED]@ with its reason below, newest first.
-}
droppedVersions :: Text -> Either Text (Set EventVersion)
droppedVersions changelog = do
    (versions, days) <-
        fmap unzip . traverse entry . sections . Text.lines $ changelog
    traverse_ (Left . listedTwice) (versions \\ nubOrd versions)
    unless (and . zipWith (>=) days . drop 1 $ days) $
        Left "CHANGELOG.md does not list the newest version first"
    pure (Set.fromList versions)
  where
    listedTwice version = "CHANGELOG.md lists " <> versionText version <> " twice"
    entry (heading, below) = do
        dropped <-
            maybe
                (Left ("CHANGELOG.md: not ## [<type> v<N>] - YYYY-MM-DD [DROPPED]: " <> heading))
                Right
                (droppedIn heading)
        when (all (Text.null . Text.strip) below) $
            Left ("CHANGELOG.md gives no reason below " <> heading)
        pure dropped

{- | Each heading with the lines below it. An indented one counts, and one of a
deeper level: neither may pass for an entry's reason.
-}
sections :: [Text] -> [(Text, [Text])]
sections = unfoldr section . dropWhile (not . isHeading)
  where
    section = \case
        [] -> Nothing
        heading : rest -> Just . first (heading,) . break isHeading $ rest
    isHeading = ("##" `Text.isPrefixOf`) . Text.stripStart

droppedIn :: Text -> Maybe (EventVersion, Day)
droppedIn heading = do
    inner <- Text.stripSuffix " [DROPPED]" =<< Text.stripPrefix "## [" heading
    [name, date] <- Just (Text.splitOn "] - " inner)
    [eventType, version] <- Just (Text.splitOn " " name)
    guard . not $ Text.null eventType
    number <- versionNumber version
    day <- iso8601ParseM (Text.unpack date)
    pure (EventVersion {eventType, number}, day)

{- | The dropped versions whose samples are all gone from the head. While it holds
one, the version is still in use, and its samples are compared as any other.
-}
letGo :: Set EventVersion -> Samples -> Set EventVersion
letGo dropped new = Set.difference dropped (versionsOf new)

versionsOf :: Samples -> Set EventVersion
versionsOf = Set.map (.version) . Map.keysSet

-- | A line for each version let go that the base still holds samples of.
skippedLines :: Set EventVersion -> Samples -> Samples -> [Text]
skippedLines dropped base new =
    [ versionText version <> ": skipped, CHANGELOG.md marks it DROPPED"
    | version <- Set.toList . Set.intersection (letGo dropped new) . versionsOf $ base
    ]

-- | A line for each sample of the base the head holds fewer of, its version not let go.
goneLines :: Set EventVersion -> Samples -> Samples -> [Text]
goneLines dropped base new =
    [ versionText sample.version
        <> ": a sample was changed or deleted, "
        <> Text.pack (show left)
        <> " of "
        <> Text.pack (show count)
        <> " left: "
        <> decodeUtf8Lenient sample.payload
    | (sample, count) <- Map.toList base
    , let left = Map.findWithDefault 0 sample new
    , left < count
    , Set.notMember sample.version excused
    ]
  where
    excused = letGo dropped new

versionText :: EventVersion -> Text
versionText version = version.eventType <> " v" <> Text.pack (show version.number)
