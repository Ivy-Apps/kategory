{- | Reads the flags of the roadmap's commands. Clear text that is not the way
we write it is read all the same, and 'Repaired' says as what.
-}
module Processes.RoadmapCommands.Logic.Input (
    Input (..),
    inputText,
    AcceptedForm (..),
    acceptedForms,
    InputRefusal (..),
    BriefTaker (..),
    BriefFault (..),
    readItem,
    readNewItem,
    readTookOut,
    readAfter,
    readRole,
    readUntil,
    readIssue,
    readPr,
    readBrief,
) where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Plan.Work (Work (dropped))
import Facts.Roadmap.Api
import Shared.Repaired (Repaired, readAs)
import Shared.Stored.Fuel (parseByNameAnyCase)
import Shared.Stored.Id (EventRef, eventRefText, parseEventRef)
import Shared.Stored.StepArtifact (
    PrAddress,
    Url (..),
    parsePrAddress,
    parseRepo,
    prUrl,
    urlText,
 )
import Shared.Stored.Words (parsePositive)

-- | What of a command is read here.
data Input
    = -- | An item the roadmap has.
      ItemName
    | NewItemName
    | TookOutFlag
    | AfterFlag
    | RoleFlag
    | UntilFlag
    | IssueFlag
    | PrFlag
    | BriefFlag
    deriving stock (Bounded, Enum, Eq, Show)

-- | As the usage spells it.
inputText :: Input -> Text
inputText = \case
    ItemName -> "<item>"
    NewItemName -> "<item>"
    TookOutFlag -> "--took-out"
    AfterFlag -> "--after"
    RoleFlag -> "--role"
    UntilFlag -> "--until"
    IssueFlag -> "--issue"
    PrFlag -> "--pr"
    BriefFlag -> "--brief"

-- | An example of a text a flag takes beside the way we write it.
data AcceptedForm = AcceptedForm
    { flag :: Input
    , given :: NonEmpty Text
    -- ^ More than one where the flag is given again.
    , form :: Text
    -- ^ What it is read as.
    }
    deriving stock (Eq, Show)

-- | The one list of them, for the help and the tests. Its items are @a@ and @b@.
acceptedForms :: [AcceptedForm]
acceptedForms =
    [ one ItemName "A" "a"
    , one ItemName " a " "a"
    , one NewItemName " a " "a"
    , one TookOutFlag "A" "a"
    , one TookOutFlag " a " "a"
    , one AfterFlag "a, b" "a,b"
    , one AfterFlag "a b" "a,b"
    , one AfterFlag "a,b," "a,b"
    , one AfterFlag "a,b,a" "a,b"
    , one AfterFlag "A,b" "a,b"
    , AcceptedForm {flag = AfterFlag, given = "a" :| ["b"], form = "a,b"}
    , one AfterFlag "None" "none"
    ]
        <> [one AfterFlag word "none" | word <- otherNones]
        <> [one RoleFlag name (roleText role) | (name, role) <- otherRoleNames]
        <> [ one RoleFlag "10X-Engineer" "10x-engineer"
           , one UntilFlag "Live" "live"
           ]
        <> urls IssueFlag "o/r/issues/1"
        <> urls PrFlag "o/r/pull/1"
        <> [one BriefFlag " <run>:7 " "<run>:7"]
  where
    one flag given = AcceptedForm flag (pure given)
    urls flag path =
        [ one flag ("HTTPS://GitHub.com/" <> path) plain
        , one flag (plain <> "/") plain
        , one flag (plain <> "/files") plain
        , one flag (plain <> "?query") plain
        , one flag (plain <> "#part") plain
        ]
      where
        plain = github <> path

-- | Why a flag's text is not read. Each holds the text it is about.
data InputRefusal
    = -- | The roadmap never had this item.
      UnknownItem Input Text
    | -- | It is these items but for the letter case, and none exactly.
      SeveralItems Input Text (NonEmpty ItemId)
    | -- | No id of a new item, and why.
      BadNewItem Text Text
    | -- | None of the forms the flag takes.
      NotAForm Input Text
    | -- | No word on how the code left the branch, where @--took-out@ asks for it.
      BlankWhy
    | -- | The brief's line holds no stored bytes, which a start hands its agent.
      BriefNotStored BriefTaker EventRef BriefFault
    deriving stock (Eq, Show)

-- | What a brief's line holds instead of a stored file.
data BriefFault
    = AtUrl
    | -- | A file, but only its path and digest were logged.
      BytesNotKept
    | -- | Nothing registered, and why.
      NotAnArtifact Text
    deriving stock (Eq, Show)

-- | The item a command gives a brief to.
data BriefTaker = AddedItem | ChangedItem ItemId
    deriving stock (Eq, Show)

-- | An item the roadmap has. A dropped one reads too: the roadmap's own rules say what it still allows.
readItem :: Roadmap -> Text -> Either InputRefusal (Repaired ItemId)
readItem = readKnown ItemName

-- | The lower item of @--took-out@, often a dropped one.
readTookOut :: Roadmap -> Text -> Either InputRefusal (Repaired ItemId)
readTookOut = readKnown TookOutFlag

readKnown :: Input -> Roadmap -> Text -> Either InputRefusal (Repaired ItemId)
readKnown flag roadmap given =
    readAs (inputText flag) itemIdText given <$> itemNamed flag roadmap given

-- | Only its spaces are repaired: nothing tells what else its author meant.
readNewItem :: Text -> Either InputRefusal (Repaired ItemId)
readNewItem given =
    readAs (inputText NewItemName) itemIdText given
        <$> first (BadNewItem given) (newItemId (Text.strip given))

{- | The items every @--after@ of the command names together. Their order means
nothing, so another order alone is no repair.
-}
readAfter ::
    Roadmap -> NonEmpty Text -> Either InputRefusal (Repaired (Set ItemId))
readAfter roadmap texts =
    readAs (inputText AfterFlag) written given
        <$> case names of
            [] -> Left (UnknownItem AfterFlag "")
            [word] | Text.toLower word `elem` "none" : otherNones -> Right Set.empty
            _ -> Set.fromList <$> traverse (itemNamed AfterFlag roadmap) names
  where
    given = Text.intercalate "," (toList texts)
    names = filter (not . Text.null) (Text.split (\c -> c == ',' || isSpace c) given)
    written needs
        | Set.null needs = "none"
        | sort (Text.splitOn "," given) == ids = given
        | otherwise = Text.intercalate "," ids
      where
        ids = sort (map itemIdText (toList needs))

-- | In lower case, though read in any. No item has such an id: 'newItemId' refuses them.
otherNones :: [Text]
otherNones = ["none.", "nothing", "nothing."]

readRole :: Text -> Either InputRefusal (Repaired Role)
readRole =
    readForm RoleFlag roleText $ \text ->
        parseByNameAnyCase roleText text <|> lookup (Text.toLower text) otherRoleNames

-- | In lower case, though read in any.
otherRoleNames :: [(Text, Role)]
otherRoleNames =
    [ ("10x", TenXEngineer)
    , ("tenx-engineer", TenXEngineer)
    , ("10x engineer", TenXEngineer)
    ]

readUntil :: Text -> Either InputRefusal (Repaired Until)
readUntil = readForm UntilFlag untilText (parseByNameAnyCase untilText)

readIssue :: Text -> Either InputRefusal (Repaired Url)
readIssue = readForm IssueFlag urlText (issueUrl . plainUrl)

readPr :: Text -> Either InputRefusal (Repaired PrAddress)
readPr = readForm PrFlag (urlText . prUrl) (parsePrAddress . plainUrl)

readBrief :: Text -> Either InputRefusal (Repaired EventRef)
readBrief = readForm BriefFlag eventRefText parseEventRef

-- | A flag that needs no roadmap: spaces around its text never count.
readForm ::
    Input ->
    (a -> Text) ->
    (Text -> Maybe a) ->
    Text ->
    Either InputRefusal (Repaired a)
readForm flag written parse given =
    maybe
        (Left (NotAForm flag given))
        (Right . readAs (inputText flag) written given)
        (parse (Text.strip given))

-- | An exact match goes first: ids are kept in the case their author gave, so @App@ and @app@ can both exist.
itemNamed :: Input -> Roadmap -> Text -> Either InputRefusal ItemId
itemNamed flag roadmap given = case (called id, called Text.toCaseFold) of
    (exact : _, _) -> Right exact
    ([], []) -> Left (UnknownItem flag given)
    ([], [caseless]) -> Right caseless
    ([], one : more) -> Left (SeveralItems flag given (one :| more))
  where
    called fold = filter ((== fold (Text.strip given)) . fold . itemIdText) known
    known = map (.id) (items roadmap) <> toList roadmap.dropped

issueUrl :: Text -> Maybe Url
issueUrl url = case Text.splitOn "/" <$> Text.stripPrefix github url of
    Just [owner, name, "issues", number] ->
        Url url <$ parseRepo (owner <> "/" <> name) <* parsePositive number
    _ -> Nothing

{- | A link copied from the browser, without what only opens a part of its page.
A scheme and a host read in any case (RFC 3986 6.2.2.1), the path as it is.
-}
plainUrl :: Text -> Text
plainUrl raw = fromMaybe page (Text.stripSuffix "/files" page)
  where
    page = Text.dropWhileEnd (== '/') (Text.takeWhile (`notElem` ['?', '#']) onHost)
    onHost
        | Text.toLower origin == github = github <> path
        | otherwise = raw
    (origin, path) = Text.splitAt (Text.length github) raw

github :: Text
github = "https://github.com/"
