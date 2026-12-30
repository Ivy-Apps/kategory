{- | A run as the JSON document (RFC 8259) that a baseline on main is too. It
holds raw counts only: a rate, a verdict or a cost is worked out by its reader.
-}
module Processes.Evals.View.Baseline (
    encodeRun,
    decodeRun,
    BadRun (..),
    badRunText,
    metaOf,
    sessionOf,
    tokensOf,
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
 )
import Data.Aeson.Types (
    JSONPathElement (Index, Key),
    Parser,
    explicitParseField,
    (<?>),
 )
import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (ModelId (..), parseModelId)
import Processes.Evals.Data.Derived.Run
import Processes.Evals.Data.Derived.Transcript (Session (..))
import Processes.Evals.Logic.Counted (Meta (..))
import Processes.Evals.View.JsonObject (parseObject)
import Shared.List (repeated)
import Shared.Show (jsonText)
import Shared.Stored.MergedTree (parseTreeId)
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
    | -- | More tokens from the cache than @input@, which already holds them.
      CacheOverInput
    deriving stock (Eq, Show)

decodeRun :: Text -> Either BadRun Run
decodeRun raw = do
    (rows, withCases) <-
        first Malformed . parseObject "run" runOf . eitherDecodeStrictText $ raw
    run <- withCases <$> casesOf rows
    run <$ when (cacheOverInput run.tokens) (Left CacheOverInput)

badRunText :: BadRun -> Text
badRunText = \case
    Malformed why -> why
    NoCases -> "it has no cases"
    RepeatedCase case' -> named case' <> " is there more than once"
    NoTrial case' -> named case' <> " has no trial"
    CacheOverInput -> "it has more cache tokens than input tokens"
  where
    named (CaseId name) = "case " <> jsonText (toJSON name)

-- * Writing

caseLine :: (CaseId, CaseCounts) -> Text
caseLine (CaseId name, counts) =
    object
        [ member "id" name
        , member "pass" counts.pass
        , member "fail" counts.fail
        , member "error" counts.error
        ]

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

-- | The rows, and the run they belong to once they are read as cases.
runOf :: Object -> Parser ([(CaseId, CaseCounts)], Map CaseId CaseCounts -> Run)
runOf obj = do
    suite <- SuiteName <$> (obj .: "suite" >>= notBlank "suite")
    meta <- metaOf obj
    session <- sessionOf obj
    graderVersion <- GraderVersion <$> obj .: "graderVersion"
    rows <- obj .: "cases" >>= zipWithM rowAt [0 ..]
    tokens <- explicitParseField tokensOf obj "tokens"
    let withCases cases =
            Run
                { suite
                , mainCommit = meta.mainCommit
                , model = session.model
                , client = session.client
                , casesTree = meta.casesTree
                , graderVersion
                , cases
                , tokens
                }
    pure (rows, withCases)
  where
    -- So a refusal says which case it is about.
    rowAt at value = rowOf value <?> Index at <?> Key "cases"

-- | What a run was made from, under the same keys in the runner's own note.
metaOf :: Object -> Parser Meta
metaOf obj =
    Meta
        <$> ( obj .: "mainCommit"
                >>= maybe (fail ("mainCommit is not " <> Text.unpack shaRule)) pure . parseSha
            )
        <*> ( obj .: "casesTree"
                >>= maybe (fail "casesTree is not a full git tree id") pure . parseTreeId
            )

-- | What a run's agents ran on, under the same keys in the runner's own note.
sessionOf :: Object -> Parser Session
sessionOf obj =
    Session
        <$> (obj .: "model" >>= maybe (fail "model is empty") pure . parseModelId)
        <*> (obj .: "client" >>= maybe (fail "client is blank") pure . parseClientVersion)

rowOf :: Value -> Parser (CaseId, CaseCounts)
rowOf = withObject "case" $ \obj ->
    (,) . CaseId
        <$> (obj .: "id" >>= notBlank "id")
        <*> (CaseCounts <$> obj .: "pass" <*> obj .: "fail" <*> obj .: "error")

-- | A name the report prints: a blank one would leave a hole in its line.
notBlank :: String -> Text -> Parser Text
notBlank key name
    | Text.all isSpace name = fail (key <> " is blank")
    | otherwise = pure name

tokensOf :: Value -> Parser Tokens
tokensOf = withObject "tokens" $ \obj ->
    Tokens
        <$> obj .: "input"
        <*> obj .: "cacheRead"
        <*> obj .: "cacheWrite"
        <*> obj .: "output"

casesOf :: [(CaseId, CaseCounts)] -> Either BadRun (Map CaseId CaseCounts)
casesOf rows = do
    when (null rows) (Left NoCases)
    traverse_ (Left . RepeatedCase) (repeated (map fst rows))
    traverse_ (Left . NoTrial) [case' | (case', counts) <- rows, trials counts == 0]
    pure (Map.fromList rows)
