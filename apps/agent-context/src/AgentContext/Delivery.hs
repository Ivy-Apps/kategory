{- | Whether each text and tool arrived in a request as often as it should, and
nothing else of ours with it. A request is captured from a client that ran
against a fake model.
-}
module AgentContext.Delivery (
    Capture (..),
    Message (..),
    Tool (..),
    Sent (..),
    Sender (..),
    parse,
    Split (..),
    split,
    Request (..),
    ToolBlocks (..),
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
    Start (..),
    ToolName (..),
    asBuilt,
    description,
    expand,
    fileRead,
    grantedTools,
    isListedFor,
    isManualOnly,
    listing,
    ownTools,
    skillDirIn,
 )
import AgentContext.Client qualified as Client
import AgentContext.Expected (Deviation (..))
import AgentContext.Lock (
    Flavor (..),
    Key (..),
    Name (..),
    RoleId (..),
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
    agentFile,
    installs,
    skillOf,
 )
import AgentContext.Manifest qualified as Manifest
import AgentContext.Section (SectionName (..))
import Control.Arrow ((&&&))
import Control.Monad (guard, unless)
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
import Data.Foldable (fold, toList)
import Data.List (
    find,
    intercalate,
    intersperse,
    mapAccumL,
    sortOn,
    union,
    (\\),
 )
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding (decodeUtf8)
import Data.Traversable (for)

-- | All one agent received, raw.
data Capture = Capture
    { flavor :: Flavor
    , name :: Name
    , system :: [Text]
    , messages :: [Message]
    , tools :: [Tool]
    , sent :: [Sent]
    -- ^ What the capture expects beside our texts.
    }
    deriving stock (Eq, Show)

-- | The role is the client's word: @user@, @system@ or another.
data Message = Message {role :: Text, text :: Text}
    deriving stock (Eq, Show)

data Tool = Tool {name :: ToolName, description :: Text, schema :: Value}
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
            <*> o .: "messages"
            <*> o .: "tools"
            <*> o .: "sent"

instance FromJSON Message where
    parseJSON = withObject "message" $ \o ->
        Message <$> o .: "role" <*> o .: "text"

instance FromJSON Tool where
    parseJSON = withObject "tool" $ \o ->
        Tool <$> o .: "name" <*> o .: "description" <*> o .: "schema"

instance FromJSON Sent where
    parseJSON = withObject "sent text" $ \o ->
        Sent <$> o .: "owner" <*> o .: "text"

instance FromJSON Sender where
    parseJSON = withText "owner" $ \case
        "kernel" -> pure Kernel
        "brief" -> pure Brief
        other -> fail ("no such owner: " <> show other)

data Split = Split
    { client :: Client.Client
    , request :: Request [Part]
    {- ^ The parts of each block, which join to its canonical text. A part in a
    schema's string has the string's escapes.
    -}
    , problems :: [Problem]
    }
    deriving stock (Eq, Show)

-- | The blocks of a request, in order.
data Request block = Request
    { texts :: [(Text, block)]
    -- ^ The system texts, then the messages, each with the kind of block it is.
    , tools :: [ToolBlocks block]
    }
    deriving stock (Eq, Foldable, Functor, Show)

data ToolBlocks block = ToolBlocks {name :: ToolName, description :: block, schema :: block}
    deriving stock (Eq, Foldable, Functor, Show)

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
    | -- | A text of ours. Copies that are wanted come in a block each.
      TwiceInBlock What
    | -- | The role's file grants it.
      LostTool ToolName
    | -- | Neither the role's file nor 'ownTools' names it.
      ForeignTool ToolName
    | -- | A text the name does not hold, or one more copy with other blanks.
      ForeignText What
    | {- | The text whose lines are left over, the first of them and how many
      more there are. A line of several texts counts for the one with the most.
      -}
      ForeignLines What Text Int
    | -- | A text the name's deviation lacks, and which it would not get anyway.
      LacksInVain Key
    deriving stock (Eq, Show)

-- | One of our texts, or a table's, in one spelling.
data Known = Known
    { what :: What
    , copies :: Int
    -- ^ How many the name holds.
    , source :: Text
    , forms :: [Text]
    -- ^ How it may arrive.
    , listed :: Maybe Claim
    }

data Claim = Claim
    { what :: What
    , wanted :: Int
    -- ^ How often it should arrive.
    , forms :: [Text]
    }

{- | Gives each piece of the request its owner. The longest form goes first, as
one text can hold another. What nobody claims is the client's.

A name with a deviation is given what that says, in place of what it holds.
-}
split :: Manifest Text -> Map Name Deviation -> Capture -> Either Refusal Split
split manifest deviations raw = do
    install <-
        maybe (Left (NoSuchFlavor raw.flavor)) Right $
            Map.lookup raw.flavor manifest.installed
    held <-
        fmap (tally . concat) . for receives $ \name ->
            maybe (Left (NoSuchName name)) Right $
                Manifest.held manifest.contexts install name
    let notInstalled = NotInstalled raw.flavor raw.name
    unless (installs install raw.name) (Left notInstalled)
    agent <- maybe (Left notInstalled) Right (agentFile install raw.name)
    let capture = unwrapped install.client agent.file raw
    roles <- rolesIn install
    known <-
        concat
            <$> traverse
                (uncurry (knownIn install agent roles capture held))
                (Map.toList manifest.texts)
    badTools <- toolProblems install.client agent roles capture
    let spell = canonical install.configDir Nothing
        given =
            [Claim k.what k.copies k.forms | k <- known, k.copies > 0]
                <> mapMaybe (.listed) known
                <> [ Claim (SentText sender text) copies [spell text]
                   | ((sender, text), copies) <-
                        Map.toList (tally [(sent.owner, sent.text) | sent <- capture.sent])
                   ]
        claims = map (without lacks) given
        (request, arrivals) =
            mapAccumL
                claimed
                (map (fmap (pure . Part Client . spell)) <$> received capture)
                (longestFirst claims)
    pure
        Split
            { client = install.client
            , request = written <$> request
            , problems =
                miscounted claims (Map.fromListWith (zipWith (+)) arrivals)
                    <> badTools
                    <> foreignIn known (foldMap partsIn request)
                    <> [ LacksInVain key
                       | key <- Set.toList lacks
                       , all (== 0) [claim.wanted | claim <- given, isOf key claim]
                       ]
            }
  where
    Deviation {receives, lacks} =
        Map.findWithDefault
            Deviation {receives = [raw.name], lacks = Set.empty}
            raw.name
            deviations

{- | With our texts as we built them, where the client wraps them. Files read one
after the other are one text: they are the parts of one skill.
-}
unwrapped :: Client.Client -> Text -> Capture -> Capture
unwrapped client file capture =
    capture
        { system = map (asBuilt client file) capture.system
        , messages =
            map joined . NonEmpty.groupBy bothFiles . map (fileRead client . (.text) &&& id) $
                capture.messages
        }
  where
    bothFiles a b = isJust (fst a) && isJust (fst b)
    joined results@((_, message) :| _) =
        Message message.role (maybe message.text fold (traverse fst results))

-- | How often each one occurs.
tally :: (Ord a) => [a] -> Map a Int
tally = Map.fromListWith (+) . map (,1)

-- | Neither these texts nor their lines in a list are wanted.
without :: Set Key -> Claim -> Claim
without lacks claim
    | any (`isOf` claim) lacks = claim {wanted = 0}
    | otherwise = claim

isOf :: Key -> Claim -> Bool
isOf key claim = ownerOf claim.what == Ours key

-- | The roles a flavor installs, each with the tools its file grants.
rolesIn :: Install Text -> Either Refusal (Map RoleId [ToolName])
rolesIn install =
    Map.fromList
        <$> sequenceA
            [ maybe (Left (NoToolsIn installed.path)) (Right . (role,)) $
                grantedTools install.client installed.file
            | installed@Installed {holds = InContext (Role role)} <- install.files
            ]

{- | How the tools differ from those the agent's file grants. Only Antigravity has a
file that lists the tools of a session that runs no role. The order is the
client's.
-}
toolProblems ::
    Client.Client ->
    Installed Text ->
    Map RoleId [ToolName] ->
    Capture ->
    Either Refusal [Problem]
toolProblems client agent roles capture = case capture.name of
    Role role -> unlike Spawned role
    RoleAsRoot _ role -> unlike AsRoot role
    Lead _ -> ofLead
    Skill _ -> ofLead
  where
    ofLead = case client of
        Client.ClaudeCode -> Right []
        Client.OpenCode -> Right []
        Client.Antigravity ->
            maybe (Left (NoToolsIn agent.path)) (Right . differing AsRoot) $
                grantedTools client agent.file
    unlike start role =
        maybe (Left (NotInstalled capture.flavor (Role role))) (Right . differing start) $
            Map.lookup role roles
    differing start granted =
        map LostTool (wanted \\ arrived) <> map ForeignTool (arrived \\ wanted)
      where
        -- A file may grant a tool the client gives anyway. It is sent once.
        wanted = granted `union` ownTools client start
    arrived = map (.name) capture.tools

-- | A piece of a block. No text of ours spans two.
data Piece a
    = Plain a
    | -- | What a JSON string says. The request holds it escaped.
      InString a
    deriving stock (Foldable, Functor)

received :: Capture -> Request [Piece Text]
received capture =
    Request
        { texts =
            map (("system",) . plain) capture.system
                <> [(message.role <> " message", plain message.text) | message <- capture.messages]
        , tools =
            [ ToolBlocks
                { name = tool.name
                , description = plain tool.description
                , schema = jsonPieces tool.schema
                }
            | tool <- capture.tools
            ]
        }
  where
    plain = pure . Plain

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

partsIn :: [Piece [Part]] -> [Part]
partsIn = foldMap fold

knownIn ::
    Install Text ->
    Installed Text ->
    Map RoleId [ToolName] ->
    Capture ->
    Map Key Int ->
    Key ->
    SourceText Text ->
    Either Refusal [Known]
knownIn install agent roles capture held key source = case source.kind of
    Markdown _ -> Right [whole Client.OtherText Nothing]
    SkillFile skill -> do
        about <- first (BadDescription key) (description source.file)
        let dir = skillDirIn skill (foldMap (foldMap toList) (received capture))
            briefs = [sent.text | sent <- capture.sent, sent.owner == Brief]
            isListed = installs install (Skill skill) && not (isManualOnly source.file)
        listed <- line (DescriptionIn key) (ListedSkill skill) isListed about
        pure [whole Client.SkillFile {dir, briefs} (Just listed)]
    Table ->
        traverse entry . Map.toList
            =<< first BadManifest (Manifest.entries key source.file)
  where
    whole kind = known (Whole key) kind source.file
    entry (name, text) =
        known (Entry key name) Client.OtherText text
            <$> traverse (\listed -> line (Entry key name) listed True text) listedRole
      where
        listedRole = do
            guard (copies == 0)
            (role, granted) <- find ((== name) . (.text) . fst) (Map.toList roles)
            pure (ListedRole role granted)
    known what kind text listed =
        Known
            { what
            , copies
            , source = spell text
            , -- Filled first: the request holds the skill dir as the client has it.
              forms = map spell . toList $ expand install.client kind text
            , listed
            }
    -- Once for who gets the list, and never for anyone else.
    line what listed isListed about = do
        isFor <-
            maybe (Left (NoListsIn agent.path)) Right $
                isListedFor install.client agent.file tools listed
        pure
            Claim
                { what
                , wanted = fromEnum (isListed && isFor)
                , forms = [spell (listing install.client listed about)]
                }
    tools = map (.name) capture.tools
    copies = Map.findWithDefault 0 key held
    spell = canonical install.configDir (skillOf source.kind)

longestFirst :: [Claim] -> [(What, Text)]
longestFirst claims =
    sortOn (Down . Text.length . snd) $
        [ (claim.what, form)
        | claim <- claims
        , form <- claim.forms
        , not (Text.null form)
        ]

{- | Gives each copy of a form in the client's parts its owner, and counts them
in each block.
-}
claimed ::
    Request [Piece [Part]] ->
    (What, Text) ->
    (Request [Piece [Part]], (What, [Int]))
claimed request (what, form) =
    (map (fmap (foldMap claimIn)) <$> request, (what, copies))
  where
    copies = map (sum . map (Text.count form) . places) (toList request)
    places = filter (form `fitsIn`) . clientTexts . partsIn
    claimIn part = case part.owner of
        Client | not (form `fitsIn` part.text) -> [part]
        Client ->
            filter (not . Text.null . (.text))
                . intersperse (Part (ownerOf what) form)
                . map (Part Client)
                $ Text.splitOn form part.text
        Ours _ -> [part]
        SentBy _ -> [part]

{- | Asked before each search. A search for a long text costs as much in a short
one, and a tool's schema is thousands of short ones.
-}
fitsIn :: Text -> Text -> Bool
fitsIn form text = Text.length form <= Text.length text

clientTexts :: [Part] -> [Text]
clientTexts parts = [part.text | part <- parts, part.owner == Client]

ownerOf :: What -> Owner
ownerOf = \case
    Whole key -> Ours key
    Entry key _ -> Ours key
    DescriptionIn key -> Ours key
    SentText sender _ -> SentBy sender

-- | From how often each arrived in each block.
miscounted :: [Claim] -> Map What [Int] -> [Problem]
miscounted claims arrivals = mapMaybe judge claims
  where
    judge claim
        -- An empty text cannot arrive.
        | all Text.null claim.forms = Nothing
        | isOurs claim.what && any (> 1) inBlocks = Just (TwiceInBlock claim.what)
        | copies == claim.wanted = Nothing
        | copies == 0 = Just (Lost claim.what)
        | otherwise = Just (ArrivedTimes copies claim.wanted claim.what)
      where
        inBlocks = Map.findWithDefault [] claim.what arrivals
        copies = sum inBlocks
    isOurs what = case ownerOf what of
        Ours _ -> True
        SentBy _ -> False
        Client -> False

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
            any (\text -> form `fitsIn` text && form `Text.isInfixOf` text) texts
                || all (`Set.member` leftLines) worded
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
        TwiceInBlock what -> whatText what <> " arrived more than once in one block"
        LostTool tool -> "lost the tool " <> tool.text
        ForeignTool tool -> "foreign tool " <> tool.text
        ForeignText what -> "foreign text " <> whatText what
        ForeignLines what line more ->
            "foreign line of " <> whatText what <> ": " <> line <> case more of
                0 -> ""
                _ -> " (and " <> Text.show more <> " more)"
        LacksInVain (Key key) ->
            "its deviation lacks " <> key <> ", which it would not get anyway"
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
    | -- | A role's file whose tools cannot be read.
      NoToolsIn FilePath
    | -- | An agent's file that does not say which roles and skills it is told of.
      NoListsIn FilePath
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
    NoToolsIn path -> "cannot read the tools that " <> Text.pack path <> " grants"
    NoListsIn path -> "cannot read the roles and plugins that " <> Text.pack path <> " lists"
    BadDescription (Key key) NoDescription -> key <> " has no description"
    BadDescription (Key key) NotOnePlainLine ->
        "the description in " <> key <> " is not one plain line"
    BadManifest refusal -> Manifest.refusalText refusal
