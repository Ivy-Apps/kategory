{- | A run as the JSON document (RFC 8259) that a baseline on main is too. It
holds raw counts only: a rate, a verdict or a cost is worked out by its reader.
-}
module Processes.Evals.View.Baseline (
    encodeRun,
    decodeRun,
    BadRun (..),
    badRunText,
) where

import Control.Monad (when, zipWithM)
import Data.Aeson (
    Object,
    ToJSON,
    Value,
    eitherDecodeStrictText,
    toJSON,
    withObject,
    (.:),
    (.:!),
 )
import Data.Aeson.Types (
    JSONPathElement (Index, Key),
    Parser,
    explicitParseField,
    explicitParseFieldMaybe',
    parseEither,
    (<?>),
 )
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole (..), roleText)
import Engine.Run.Stored.Span (ModelId (..), parseModelId)
import Processes.Evals.Data.Derived.Run
import Shared.List (repeated)
import Shared.Show (jsonText)
import Shared.Stored.StepArtifact (parseSha, shaRule, shaText)

{- | One case a line, sorted by id, so a diff of two baselines shows the cases
that changed.
-}
encodeRun :: Run -> Text
encodeRun run =
    Text.unlines $
        ["{"]
            <> map
                ((<> ",") . ("  " <>))
                [ member "suite" suite
                , member "mainCommit" (shaText run.mainCommit)
                , member "model" model
                , member "client" client
                , member "casesTree" casesTree
                , member "graderVersion" graderVersion
                ]
            <> ["  \"cases\":["]
            <> [ Text.intercalate ",\n" . map (("    " <>) . caseLine) . Map.toAscList $
                    run.cases
               ]
            <> ["  ],", "  " <> nested "tokens" (tokenMembers run.tokens), "}"]
  where
    SuiteName suite = run.suite
    ModelId model = run.model
    ClientVersion client = run.client
    TreeId casesTree = run.casesTree
    GraderVersion graderVersion = run.graderVersion

-- | Why a text is no run.
data BadRun
    = -- | No JSON, or a field that is missing or of the wrong type, in the parser's words.
      Malformed Text
    | NoCases
    | RepeatedCase CaseId
    | NoTrial CaseId
    | -- | Only some of the fields that make a case a pair.
      PartialPair CaseId
    | -- | A trial passes only when it did both, so no pair has more passes than found or quiet.
      PassOverHits CaseId
    deriving stock (Eq, Show)

decodeRun :: Text -> Either BadRun Run
decodeRun raw = do
    (rows, withCases) <-
        first
            (Malformed . Text.pack)
            (eitherDecodeStrictText raw >>= parseEither (withObject "run" runOf))
    withCases <$> casesOf rows

badRunText :: BadRun -> Text
badRunText = \case
    Malformed why -> why
    NoCases -> "it has no cases"
    RepeatedCase case' -> named case' <> " is there more than once"
    NoTrial case' -> named case' <> " has no trial"
    PartialPair case' -> named case' <> " has only some of role, found and quiet"
    PassOverHits case' -> named case' <> " has more passes than hits in found or quiet"
  where
    named (CaseId name) = "case " <> jsonText (toJSON name)

-- * Writing

caseLine :: (CaseId, CaseResult) -> Text
caseLine (CaseId name, result) =
    object $
        [ member "id" name
        , member "pass" counts.pass
        , member "fail" counts.fail
        , member "error" counts.error
        ]
            <> case result of
                FirstCall _ -> []
                Pair role found quiet _ ->
                    [ member "role" (roleText role)
                    , nested "found" (tallyMembers found)
                    , nested "quiet" (tallyMembers quiet)
                    ]
  where
    counts = countsOf result

tallyMembers :: Tally -> [Text]
tallyMembers tally = [member "hits" tally.hits, member "misses" tally.misses]

-- | @input@ already holds both cache counts, so the four never add up to a total.
tokenMembers :: Tokens -> [Text]
tokenMembers tokens =
    [ member "input" tokens.input
    , member "cacheRead" tokens.cacheRead
    , member "cacheWrite" tokens.cacheWrite
    , member "output" tokens.output
    ]

-- By hand, as aeson's own objects sort their keys and break no line.
member :: (ToJSON a) => Text -> a -> Text
member key value = "\"" <> key <> "\":" <> jsonText (toJSON value)

nested :: Text -> [Text] -> Text
nested key members = "\"" <> key <> "\":" <> object members

object :: [Text] -> Text
object members = "{" <> Text.intercalate "," members <> "}"

-- * Reading

-- | A line of @cases@ as written, before its fields are held against each other.
data Row = Row
    { caseId :: CaseId
    , counts :: CaseCounts
    , role :: Maybe AgentRole
    , found :: Maybe Tally
    , quiet :: Maybe Tally
    }

-- | The rows, and the run they belong to once they are read as cases.
runOf :: Object -> Parser ([Row], Map CaseId CaseResult -> Run)
runOf obj = do
    suite <- SuiteName <$> obj .: "suite"
    mainCommit <-
        obj .: "mainCommit"
            >>= maybe (fail ("mainCommit is not " <> Text.unpack shaRule)) pure . parseSha
    model <- obj .: "model" >>= maybe (fail "model is empty") pure . parseModelId
    client <- ClientVersion <$> obj .: "client"
    casesTree <- TreeId <$> obj .: "casesTree"
    graderVersion <- GraderVersion <$> obj .: "graderVersion"
    rows <- obj .: "cases" >>= zipWithM rowAt [0 ..]
    tokens <- explicitParseField tokensOf obj "tokens"
    let withCases results =
            Run
                { suite
                , mainCommit
                , model
                , client
                , casesTree
                , graderVersion
                , cases = results
                , tokens
                }
    pure (rows, withCases)
  where
    -- So a refusal says which case it is about.
    rowAt at value = rowOf value <?> Index at <?> Key "cases"

rowOf :: Value -> Parser Row
rowOf = withObject "case" $ \obj ->
    Row . CaseId
        <$> obj .: "id"
        <*> (CaseCounts <$> obj .: "pass" <*> obj .: "fail" <*> obj .: "error")
        <*> (fmap AgentRole <$> obj .:! "role")
        <*> explicitParseFieldMaybe' tallyOf obj "found"
        <*> explicitParseFieldMaybe' tallyOf obj "quiet"

tallyOf :: Value -> Parser Tally
tallyOf = withObject "tally" $ \obj -> Tally <$> obj .: "hits" <*> obj .: "misses"

tokensOf :: Value -> Parser Tokens
tokensOf = withObject "tokens" $ \obj ->
    Tokens
        <$> obj .: "input"
        <*> obj .: "cacheRead"
        <*> obj .: "cacheWrite"
        <*> obj .: "output"

casesOf :: [Row] -> Either BadRun (Map CaseId CaseResult)
casesOf rows = do
    when (null rows) (Left NoCases)
    traverse_ (Left . RepeatedCase) (repeated (map (.caseId) rows))
    Map.fromList <$> traverse (\row -> (row.caseId,) <$> resultOf row) rows

resultOf :: Row -> Either BadRun CaseResult
resultOf row = do
    when (trials row.counts == 0) (Left (NoTrial row.caseId))
    case (row.role, row.found, row.quiet) of
        (Nothing, Nothing, Nothing) -> Right (FirstCall row.counts)
        (Just role, Just found, Just quiet)
            | row.counts.pass > min found.hits quiet.hits -> Left (PassOverHits row.caseId)
            | otherwise -> Right (Pair role found quiet row.counts)
        _ -> Left (PartialPair row.caseId)
