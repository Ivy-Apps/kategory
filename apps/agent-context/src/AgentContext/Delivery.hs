{- | Whether each text arrived in a request exactly once, and nothing else of
ours with it. A request is captured from a client that ran against a fake model.
-}
module AgentContext.Delivery (
    Capture (..),
    Tool (..),
    Sent (..),
    Sender (..),
    parse,
    Split (..),
    split,
    Part (..),
    Owner (..),
    Problem (..),
    What (..),
    problemText,
    Refusal (..),
    refusalText,
) where

import AgentContext.Canonical (canonical)
import AgentContext.Client (
    DescriptionRefusal (..),
    Listed (..),
    description,
    expand,
    listing,
    skillDirIn,
 )
import AgentContext.Client qualified as Client
import AgentContext.Lock (
    Flavor (..),
    Key (..),
    Name (..),
    SkillId (..),
    flavorText,
    nameText,
    sectionText,
 )
import AgentContext.Manifest (
    Holds (..),
    Install (..),
    Installed (..),
    Kind (..),
    Manifest (..),
    SourceText (..),
    skillOf,
 )
import AgentContext.Manifest qualified as Manifest
import AgentContext.Section (SectionName (..))
import Control.Monad (unless)
import Data.Aeson (
    FromJSON (..),
    ToJSON,
    Value (..),
    eitherDecodeStrict,
    encode,
    withObject,
    withText,
    (.:),
 )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (fold, toList, traverse_)
import Data.List (intercalate, intersperse, mapAccumL, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding (decodeUtf8)

-- | All one agent received, raw.
data Capture = Capture
    { flavor :: Flavor
    , name :: Name
    , system :: [Text]
    , messages :: [Text]
    , tools :: [Tool]
    , sent :: [Sent]
    -- ^ What the capture expects beside our texts.
    }
    deriving stock (Eq, Show)

data Tool = Tool {description :: Text, schema :: Value}
    deriving stock (Eq, Show)

data Sent = Sent {owner :: Sender, text :: Text}
    deriving stock (Eq, Show)

data Sender = Kernel | Brief
    deriving stock (Eq, Ord, Show)

parse :: ByteString -> Either Refusal Capture
parse = first (NotACapture . Text.pack) . eitherDecodeStrict

instance FromJSON Capture where
    parseJSON = withObject "capture" $ \o ->
        Capture
            <$> o .: "flavor"
            <*> o .: "name"
            <*> o .: "system"
            <*> (traverse (.: "text") =<< o .: "messages")
            <*> o .: "tools"
            <*> o .: "sent"

instance FromJSON Tool where
    parseJSON = withObject "tool" $ \o ->
        Tool <$> o .: "description" <*> o .: "schema"

instance FromJSON Sent where
    parseJSON = withObject "sent text" $ \o ->
        Sent <$> o .: "owner" <*> o .: "text"

instance FromJSON Sender where
    parseJSON = withText "owner" $ \case
        "kernel" -> pure Kernel
        "brief" -> pure Brief
        other -> fail ("no such owner: " <> show other)

data Split = Split
    { blocks :: [[Part]]
    {- ^ The parts of each block, which join to its canonical text. In order:
    the system texts, the messages, then each tool's description and schema.
    A part in a schema's string has the string's escapes.
    -}
    , problems :: [Problem]
    }
    deriving stock (Eq, Show)

data Part = Part {owner :: Owner, text :: Text}
    deriving stock (Eq, Show)

data Owner = Ours Key | SentBy Sender | Client
    deriving stock (Eq, Show)

-- | What can arrive.
data What
    = Whole Key
    | -- | One text of a table, by its name.
      Entry Key Text
    | -- | A skill's line in the client's list.
      DescriptionIn Key
    | SentText Sender Text
    deriving stock (Eq, Ord, Show)

data Problem
    = Lost What
    | -- | How often it arrived, and how often it should have.
      ArrivedTimes Int Int What
    | -- | A text the name does not hold, or one more copy with other blanks.
      ForeignText What
    | {- | The text whose lines are left over, the first of them and how many
      more there are. A line of several texts counts for the one with the most.
      -}
      ForeignLines What Text Int
    deriving stock (Eq, Show)

-- | One of our texts, or a table's, in one spelling.
data Known = Known
    { what :: What
    , isHeld :: Bool
    , source :: Text
    , forms :: [Text]
    -- ^ How it may arrive.
    , listed :: Maybe Claim
    }

data Claim = Claim {what :: What, times :: Times, forms :: [Text]}

data Times = Exactly Int | AtMostOnce

{- | Gives each piece of the request its owner. The longest form goes first, as
one text can hold another. What nobody claims is the client's.
-}
split :: Manifest Text -> Capture -> Either Refusal Split
split manifest capture = do
    install <-
        maybe (Left (NoSuchFlavor capture.flavor)) Right $
            Map.lookup capture.flavor manifest.installed
    held <-
        maybe (Left (NoSuchName capture.name)) (Right . Set.fromList) $
            Manifest.held manifest.contexts install capture.name
    unless (installs install capture.name) $
        Left (NotInstalled capture.flavor capture.name)
    traverse_ (Left . NoText) (Set.difference held (Map.keysSet manifest.texts))
    known <-
        concat
            <$> traverse (uncurry (knownIn install capture held)) (Map.toList manifest.texts)
    let spell = canonical install.configDir Nothing
        claims =
            [Claim k.what (Exactly 1) k.forms | k <- known, k.isHeld]
                <> mapMaybe (.listed) known
                <> [ Claim (SentText sender text) (Exactly copies) [spell text]
                   | ((sender, text), copies) <-
                        Map.toList . Map.fromListWith (+) $
                            [((sent.owner, sent.text), 1) | sent <- capture.sent]
                   ]
        (blocks, arrivals) =
            mapAccumL
                claimed
                (map (map (fmap (pure . Part Client . spell))) (received capture))
                (longestFirst claims)
    pure
        Split
            { blocks = map written blocks
            , problems =
                miscounted claims (Map.fromListWith (+) arrivals)
                    <> foreignIn known (partsIn blocks)
            }

{- | Whether an agent of this name can start in a flavor. A role runs as the root
session from its own file, or from one of that name.
-}
installs :: Install file -> Name -> Bool
installs install name =
    has name || case name of
        RoleAsRoot mode role -> has (Lead mode) && has (Role role)
        Lead _ -> False
        Role _ -> False
        Skill _ -> False
  where
    has = (`elem` map (.holds) install.files) . InContext

-- | A piece of a block. No text of ours spans two.
data Piece a
    = Plain a
    | -- | What a JSON string says. The request holds it escaped.
      InString a
    deriving stock (Foldable, Functor)

-- | Each block of a request.
received :: Capture -> [[Piece Text]]
received capture =
    map (pure . Plain) (capture.system <> capture.messages)
        <> concat
            [[[Plain tool.description], jsonPieces tool.schema] | tool <- capture.tools]

{- | As aeson writes it: no spaces, and an object's keys sorted. A key stays in
its quotes: a field's name may be a line of ours by chance.
-}
jsonPieces :: Value -> [Piece Text]
jsonPieces = \case
    String text -> [Plain "\"", InString text, Plain "\""]
    Array values -> within "[" "]" (map jsonPieces (toList values))
    Object fields -> within "{" "}" (map field (KeyMap.toAscList fields))
    Number number -> [Plain (jsonText number)]
    Bool bool -> [Plain (jsonText bool)]
    Null -> [Plain (jsonText Null)]
  where
    field (key, value) = Plain (jsonText key <> ":") : jsonPieces value
    within open close items =
        [Plain open] <> intercalate [Plain ","] items <> [Plain close]

jsonText :: (ToJSON a) => a -> Text
jsonText = Lazy.toStrict . decodeUtf8 . encode

-- | A block's parts as the request has them, the client's joined.
written :: [Piece [Part]] -> [Part]
written = map joined . NonEmpty.groupBy bothClient . foldMap spelled
  where
    spelled = \case
        Plain parts -> parts
        InString parts -> [Part part.owner (escaped part.text) | part <- parts]
    escaped = Text.dropEnd 1 . Text.drop 1 . jsonText
    bothClient a b = a.owner == Client && b.owner == Client
    joined parts@(part :| _) = Part part.owner (foldMap (.text) parts)

partsIn :: [[Piece [Part]]] -> [Part]
partsIn = foldMap (foldMap fold)

knownIn ::
    Install Text ->
    Capture ->
    Set Key ->
    Key ->
    SourceText Text ->
    Either Refusal [Known]
knownIn install capture held key source = case source.kind of
    Markdown _ -> Right [whole Client.OtherText Nothing]
    SkillFile skill -> do
        about <- first (BadDescription key) (description source.file)
        let dir = skillDirIn skill.text (foldMap (foldMap toList) (received capture))
            briefs = [sent.text | sent <- capture.sent, sent.owner == Brief]
            line = listing install.client (ListedSkill skill.text) about
        pure
            [ whole Client.SkillFile {dir, briefs} $
                Just (atMostOnce (DescriptionIn key) line)
            ]
    Table -> map entry . Map.toList <$> first BadManifest (Manifest.entries key source)
  where
    whole kind = known (Whole key) kind source.file
    entry (name, text) =
        known (Entry key name) Client.OtherText text $
            if isHeld
                then Nothing
                else Just (atMostOnce (Entry key name) (roleLine name text))
    roleLine = listing install.client . ListedRole
    known what kind text listed =
        Known
            { what
            , isHeld
            , source = spell text
            , -- Filled first: the request holds the skill dir as the client has it.
              forms = map spell . toList $ expand install.client kind text
            , listed
            }
    atMostOnce what line = Claim {what, times = AtMostOnce, forms = [spell line]}
    isHeld = Set.member key held
    spell = canonical install.configDir ((.text) <$> skillOf source.kind)

longestFirst :: [Claim] -> [(What, Text)]
longestFirst claims =
    sortOn (Down . Text.length . snd) $
        [ (claim.what, form)
        | claim <- claims
        , form <- claim.forms
        , not (Text.null form)
        ]

-- | Gives each copy of a form in the client's parts its owner, and counts them.
claimed :: [[Piece [Part]]] -> (What, Text) -> ([[Piece [Part]]], (What, Int))
claimed blocks (what, form) =
    (map (map (fmap (foldMap claimIn))) blocks, (what, copies))
  where
    copies = sum (map (Text.count form) (clientTexts (partsIn blocks)))
    claimIn part = case part.owner of
        Client ->
            filter (not . Text.null . (.text))
                . intersperse (Part (ownerOf what) form)
                . map (Part Client)
                $ Text.splitOn form part.text
        Ours _ -> [part]
        SentBy _ -> [part]

clientTexts :: [Part] -> [Text]
clientTexts parts = [part.text | part <- parts, part.owner == Client]

ownerOf :: What -> Owner
ownerOf = \case
    Whole key -> Ours key
    Entry key _ -> Ours key
    DescriptionIn key -> Ours key
    SentText sender _ -> SentBy sender

miscounted :: [Claim] -> Map What Int -> [Problem]
miscounted claims arrivals = mapMaybe (\claim -> judge claim (count claim)) claims
  where
    count claim = Map.findWithDefault 0 claim.what arrivals
    judge claim copies = case claim.times of
        Exactly wanted
            -- An empty text cannot arrive.
            | copies == wanted || all Text.null claim.forms -> Nothing
            | copies == 0 -> Just (Lost claim.what)
            | otherwise -> Just (ArrivedTimes copies wanted claim.what)
        AtMostOnce
            | copies <= 1 -> Nothing
            | otherwise -> Just (ArrivedTimes copies 1 claim.what)

{- | What the client's parts hold of our texts, held ones too: half a text sent
again is a fault. A line with no letter or digit is anyone's. A whole text is
found among other words, one line of it only when it is a whole line there.
-}
foreignIn :: [Known] -> [Part] -> [Problem]
foreignIn known parts =
    map (ForeignText . (.what)) arrived
        <> [ ForeignLines what line (length more)
           | (what, line) :| more <- NonEmpty.groupAllWith fst foreignLines
           ]
  where
    texts = clientTexts parts
    left = foldMap wordedLines texts
    leftLines = Set.fromList left
    foreignLines =
        [ (what, line)
        | line <- nubOrd left
        , Set.notMember line explained
        , Just what <- [Map.lookup line ours]
        ]
    arrived = filter (any isLeft . (.forms)) known
    isLeft form = case wordedLines form of
        [] -> False
        worded ->
            any (form `Text.isInfixOf`) texts || all (`Set.member` leftLines) worded
    explained = Set.fromList (foldMap linesOf arrived)
    ours =
        Map.fromListWith (\_ firstText -> firstText) $
            [ (line, text.what)
            | text <- sortOn (Down . leftOf) known
            , line <- linesOf text
            ]
    leftOf = Set.size . Set.intersection leftLines . Set.fromList . linesOf
    linesOf text = foldMap wordedLines (text.source : text.forms)
    wordedLines = filter (Text.any isAlphaNum) . Text.splitOn "\n"

-- | One line, with whose capture it is.
problemText :: Flavor -> Name -> Problem -> Text
problemText (Flavor flavor) name problem =
    flavor <> " " <> nameText name <> ": " <> case problem of
        Lost what -> "lost " <> whatText what
        ArrivedTimes copies wanted what ->
            whatText what
                <> " arrived "
                <> Text.show copies
                <> " times, not "
                <> Text.show wanted
        ForeignText what -> "foreign text " <> whatText what
        ForeignLines what line more ->
            "foreign line of " <> whatText what <> ": " <> line <> case more of
                0 -> ""
                _ -> " (and " <> Text.show more <> " more)"
  where
    whatText = \case
        Whole (Key key) -> key
        Entry key entry -> sectionText key (SectionName entry)
        DescriptionIn (Key key) -> "the description in " <> key
        SentText Kernel text -> "the kernel's " <> Text.show text
        SentText Brief text -> "the brief " <> Text.show text

-- | Why a capture is refused.
data Refusal
    = -- | With the JSON reader's words.
      NotACapture Text
    | NoSuchFlavor Flavor
    | NoSuchName Name
    | NotInstalled Flavor Name
    | -- | The name holds a text that is not there.
      NoText Key
    | BadDescription Key DescriptionRefusal
    | BadManifest Manifest.Refusal
    deriving stock (Eq, Show)

refusalText :: Refusal -> Text
refusalText = \case
    NotACapture why -> "not a capture: " <> why
    NoSuchFlavor flavor -> "the manifest has no " <> flavorText flavor
    NoSuchName name -> "the manifest has no context for " <> nameText name
    NotInstalled flavor name ->
        flavorText flavor <> " does not install " <> nameText name
    NoText (Key key) -> "the manifest has no text " <> key
    BadDescription (Key key) NoDescription -> key <> " has no description"
    BadDescription (Key key) NotOnePlainLine ->
        "the description in " <> key <> " is not one plain line"
    BadManifest refusal -> Manifest.refusalText refusal
