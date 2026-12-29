{- | The commands of a moment, and the command that writes a stored event
again. Hooks are in "SameKernel.Hook".
-}
module SameKernel.Command (
    Command (..),
    Named,
    Part (..),
    Recording (..),
    Rerun (..),
    briefs,
    familiesIn,
    firstStep,
    flowsIn,
    noArguments,
    partBrief,
    reads,
    reportNames,
    rerun,
    reviewReports,
    stubsOf,
) where

import Control.Applicative (optional, (<|>))
import Data.Aeson (FromJSON, Object, (.!=), (.:), (.:?))
import Data.Aeson.Key (Key)
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.Char (isDigit, isSpace)
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Numeric.Natural (Natural)
import System.FilePath (addTrailingPathSeparator, isAbsolute)
import Prelude hiding (reads)

-- | What a session types, and what the command reads.
data Command = Command {argv :: NonEmpty String, stdin :: ByteString}
    deriving stock (Eq, Show)

-- | A command and its part of a case's name.
type Named = (Text, Command)

-- | How a stored event is written again.
data Rerun
    = Rerun Command
    | {- | Its command takes a word this payload lacks: an older kernel wrote
      it, or another of the event's writers.
      -}
      LacksWord
    | -- | A hook, chief or the kernel itself writes it, or the table has no row.
      NoCommand
    deriving stock (Eq, Show)

-- | Where an event is written again.
data Recording = Recording
    { run :: Text
    , headCommit :: Text
    -- ^ Stands in for every hash: the fixture's repository has no other.
    , plain :: Set Text
    -- ^ The events @state record@ takes with no argument: 'noArguments'.
    }

-- | The command that writes an event of this type and payload.
rerun :: Recording -> Text -> Object -> Rerun
rerun recording kind payload
    | event `Set.member` recording.plain =
        Rerun (record event [])
    | otherwise =
        maybe
            NoCommand
            (maybe LacksWord Rerun . (`parseMaybe` payload))
            (writer recording event)
  where
    -- An event inside a nested flow has its scope in front: @epic/plan.done@.
    event = Text.takeWhileEnd (/= '/') kind

{- | The table: how the command of an event reads its words from the payload.
A parser that fails lacks a word.
-}
writer :: Recording -> Text -> Maybe (Object -> Parser Command)
writer Recording {run, headCommit} event = case event of
    "fuel.set" -> recorded [word "level"]
    "extend" -> recorded [word "reason"]
    "plan.done" -> recorded [word "path"]
    "doc.written" -> recorded [word "path"]
    "brief.written" -> recorded [word "path"]
    "ready.done" -> recorded [word "url"]
    "ready.skipped" -> recorded [word "url"]
    "ticket.written" -> recorded [word "url"]
    "merge.done" -> recorded [word "url"]
    "adjust.done" -> recorded [word "correction"]
    "draft.done" -> recorded [word "url", word "base", word "branch"]
    "pick.final" -> recorded [each "--row" "rows", verdicts]
    "pick.loop" -> recorded [each "--row" "rows", verdicts]
    "triage.done" -> recorded [verdicts]
    "fix.done" -> recorded [headWord]
    "handback.done" -> recorded [option "--assessment" "assessment"]
    "await_ci.red" -> recorded [(.: "failing")]
    "review_plan.done" ->
        recorded
            [ word "tier"
            , fmap (map (Text.intercalate ",")) . listAt "groups"
            , flag "--changes-model" "changes_model"
            , flag "--changes-tests" "changes_tests"
            , flag "--sweep-hit" "sweep_hit"
            ]
    "gap" ->
        recorded
            [ word "text"
            , given "--source" "source"
            , given "--kind" "gap_kind"
            , given "--severity" "severity"
            ]
    "instructed" -> recorded [word "instruction_kind", word "text"]
    "user_needed" -> recorded [word "text"]
    "user_needed_done" ->
        state ["record", "user_needed"] [ofRun "need", is "--done"]
    "held" -> recorded [word "task", word "url"]
    "acted" -> recorded [word "task", word "url"]
    "spawning" -> recorded [word "task"]
    "resumed" -> recorded [word "child"]
    "gone" -> recorded [word "child", word "why"]
    "task_head" -> state ["record", "task", "head"] [word "task", headWord]
    "gap_wont_fix" -> state ["gap", "wontfix"] [ofRun "gap", word "reason"]
    "gap_fixed" -> state ["gap", "fixed"] [ofRun "gap", given "--pr" "pr_url"]
    "gap_fix_proposed" ->
        state ["gap", "proposed"] [ofRun "gap", given "--pr" "pr_url"]
    "gap_sourced" -> state ["gap", "source"] [ofRun "gap", word "source"]
    "gap_same" -> state ["gap", "same"] [ofRun "gap", word "root"]
    "note" -> state ["note"] [given "--topic" "topic", tier, word "text"]
    "artifact" ->
        state ["artifact"] [location, given "--kind" "artifact_kind", tier]
    "asked" ->
        state
            ["ask", "--kind"]
            [fmap (map Text.toTitle) . word "question_kind", asker, word "question"]
    "ruled" ->
        state
            ["rule"]
            [ word "qid"
            , given "--answer" "answer"
            , given "--why" "reason"
            , given "--cost" "cost"
            ]
    "answered" -> state ["answer"] [word "qid", otherReply, word "answer"]
    "parked" -> state ["answer"] [word "qid", given "--park" "reason"]
    "forwarded" -> state ["forward"] [word "qid"]
    "slice_added" -> state ["slice", "add"] [word "slice", after, word "brief"]
    "slice_changed" ->
        state ["slice", "change"] [word "slice", after, word "brief"]
    "slice_dropped" -> state ["slice", "drop"] [word "slice"]
    "slice_stopped" -> state ["slice", "stopped"] [word "slice"]
    "slice_spawned" -> state ["slice", "spawned"] [word "slice"]
    "slice_merged" -> state ["slice", "merged"] [word "slice", headWord]
    "slice_worktree" ->
        state ["slice", "worktree"] [word "slice", word "worktree"]
    "slice_handed_back" ->
        told (const (pure ("READY " <> headCommit <> "\n"))) $
            state ["handback", "implementer"] [given "--slice" "slice"]
    "worker_handed_back" ->
        told (fmap (<> "\n") . (.: "line")) $
            state ["handback"] [word "role"]
    "reviewer_handed_back" ->
        told (\payload -> payload .:? "handback" .!= "READY\n") $
            state ["handback"] [reviewerRole, fmap ("--reviewer" :) . slot]
    "requirement_added" ->
        state ["requirement", "add"] [given "--source" "source", word "text"]
    "requirement_changed" ->
        state ["requirement", "change"] [word "requirement", word "text"]
    "requirement_dropped" -> state ["requirement", "drop"] [word "requirement"]
    "overridden" -> state ["override"] [word "to", word "reason"]
    "voided" -> state ["void"] [number "seq", word "reason"]
    "stop" -> state ["stop"] [word "reason", word "detail"]
    "retiered" -> state ["retier"] [number "target", given "--tier" "tier"]
    "handover" ->
        state
            ["handover"]
            [ given "--reason" "reason"
            , given "--summary" "summary"
            , each "--next" "next_steps"
            , is "--reviewed"
            ]
    "reviewer_spawned" -> state ["reviewer", "spawned"] [slot]
    "shard" ->
        state
            ["shard", "add"]
            [ word "shard"
            , given "--title" "title"
            , given "--why" "why"
            , each "--assign" "assigned"
            , each "--context" "context"
            , each "--port" "ports"
            ]
    "shard_dropped" -> state ["shard", "drop"] [word "shard"]
    "cause_owned" -> state ["cause"] [word "cause", owner]
    "epic_opened" ->
        state
            ["epic", "open"]
            [word "epic", given "--repo" "repo", given "--branch" "branch"]
    "epic_ready" ->
        state ["epic", "ready"] [word "epic", given "--pr" "pr_url"]
    "epic_merged" -> state ["epic", "merged"] [word "epic"]
    "task_dropped" -> state ["task", "drop"] [word "task"]
    "wake_armed" -> state ["wake", "arm"] []
    "wake_checked" -> state ["wake", "check"] []
    _ -> Nothing
  where
    recorded = state ["record", event]
    headWord = is headCommit
    ofRun key payload = map ((run <> ":") <>) <$> number key payload

-- | The words one part of a command takes from a payload.
type Words = Object -> Parser [Text]

state :: [Text] -> [Words] -> Maybe (Object -> Parser Command)
state fixed parts = Just $ \payload ->
    stateCommand . (fixed <>) . concat <$> traverse ($ payload) parts

-- | Gives a command its stdin.
told ::
    (Object -> Parser Text) ->
    Maybe (Object -> Parser Command) ->
    Maybe (Object -> Parser Command)
told said = fmap $ \command payload ->
    (\text ran -> ran {stdin = encodeUtf8 text})
        <$> said payload
        <*> command payload

is :: Text -> Words
is fixed = const (pure [fixed])

word :: Key -> Words
word key payload = pure <$> payload .: key

number :: Key -> Words
number key payload = pure . Text.pack . show @Natural <$> payload .: key

given :: Text -> Key -> Words
given name key payload = (name :) <$> word key payload

option :: Text -> Key -> Words
option name key payload = maybe [] (\text -> [name, text]) <$> payload .:? key

flag :: Text -> Key -> Words
flag name key payload =
    (\set -> [name | set]) <$> payload .:? key .!= False

each :: Text -> Key -> Words
each name key payload = foldMap (\text -> [name, text]) <$> listAt key payload

listAt :: (FromJSON a) => Key -> Object -> Parser [a]
listAt key payload = payload .:? key .!= []

-- | An older row has no tier: the kernel reads it as useful.
tier :: Words
tier payload = (\text -> ["--tier", text]) <$> payload .:? "tier" .!= "useful"

-- | A legacy verdict names no requirement, so no flag can say it.
verdicts :: Words
verdicts payload = concat <$> (traverse verdict =<< listAt "verdicts" payload)
  where
    verdict one =
        (one .: "kind" :: Parser Text) >>= \case
            "keyed" -> do
                requirement <- one .: "requirement"
                outcome <- one .: "outcome"
                pure ["--verdict", requirement <> "=" <> Text.replace "_" "-" outcome]
            _ -> pure []

location :: Words
location payload = do
    at <- payload .: "location"
    word "path" at <|> word "url" at

-- | A worker's role or a child's run. The run's own question names none.
asker :: Words
asker payload =
    payload .:? "from" >>= \case
        Nothing -> pure []
        Just from ->
            maybe [] (\text -> ["--from", text])
                <$> optional (from .: "role" <|> from .: "run")

otherReply :: Words
otherReply payload =
    (\reply -> ["--other" | reply == Just ("other" :: Text)])
        <$> payload .:? "reply"

after :: Words
after payload =
    (\deps -> if null deps then [] else ["--after", Text.intercalate "," deps])
        <$> listAt "deps" payload

-- | A reviewer and its shard, @tests\@api@, as the kernel writes one.
slot :: Words
slot payload = do
    reviewer <- payload .: "reviewer"
    shard <- payload .:? "shard"
    pure [reviewer <> maybe "" ("@" <>) shard]

-- | A group of requirements, @G1@, has one role for all.
reviewerRole :: Words
reviewerRole payload = role <$> payload .: "reviewer"
  where
    role reviewer = case Text.stripPrefix "G" reviewer of
        Just digits | Text.all isDigit digits -> ["requirement-reviewer"]
        _ -> [reviewer <> "-reviewer"]

owner :: Words
owner payload =
    payload .:? "settled" >>= \case
        Just why -> pure ["--settled", "--why", why]
        Nothing -> ("--owner" :) <$> slot payload

record :: Text -> [Text] -> Command
record event = stateCommand . (["record", event] <>)

stateCommand :: [Text] -> Command
stateCommand arguments =
    Command {argv = "state" :| map Text.unpack arguments, stdin = ""}

-- | What a session reads of its run. The names are those 'reportNames' gives.
reads :: Text -> [Text] -> [Named]
reads run reports =
    [ ("resume", stateCommand ["resume", run])
    , ("next", stateCommand ["next"])
    , ("next-json", stateCommand ["next", "--json"])
    , ("show", stateCommand ["show"])
    , ("pending", stateCommand ["pending"])
    , ("tasks", stateCommand ["tasks"])
    , ("requirements", stateCommand ["requirements"])
    , ("dump", stateCommand ["dump", run])
    ]
        <> [ ("report-" <> report, stateCommand ["report", report])
           | report <- reports
           ]

-- | The report of the review of this pull request, by its url.
reviewReports :: Text -> [Named]
reviewReports url =
    [ ( "report-review-" <> form
      , stateCommand ["report", "review", "--pr", url, "--" <> form]
      )
    | form <- ["json", "markdown"]
    ]

briefs :: [Text] -> [Named]
briefs roles = [("brief-" <> role, stateCommand ["brief", role]) | role <- roles]

-- | What a role's brief can be cut to, by its id.
data Part = SlicePart Text | ReviewerPart Text | TaskPart Text

partBrief :: Part -> Named
partBrief = \case
    SlicePart slice -> cutTo "slice" "implementer" slice
    ReviewerPart reviewer -> cutTo "reviewer" "reviewer" reviewer
    TaskPart task -> cutTo "task" "engineer" task
  where
    cutTo part role name =
        ("brief-by-" <> part, stateCommand ["brief", role, "--" <> part, name])

-- | From an empty home: a run of this flow starts and tells its first step.
firstStep :: Text -> Named
firstStep flow =
    ( "init-" <> flow
    , Command
        { argv =
            "sh"
                :| ["-c", "state init \"$@\" && state next", "sh"]
                <> map Text.unpack (arguments <> needs)
        , stdin = ""
        }
    )
  where
    arguments = ["--notes", "/st/notes", "--goal", "g", "--flow", flow]
    needs = case flow of
        "review" -> ["--base", "main"]
        "pr-review" -> ["--pr", "https://github.com/o/r/pull/1"]
        _ -> []

{- | The files a command names by an absolute path, for its case's stubs. The
repository, at the given path, and the folders that hold it are none.
-}
stubsOf :: FilePath -> Command -> [FilePath]
stubsOf worktree command = filter isFile (NonEmpty.tail command.argv)
  where
    isFile text =
        isAbsolute text
            && not (any isSpace text)
            && not (addTrailingPathSeparator text `isPrefixOf` inside)
    inside = addTrailingPathSeparator worktree

-- | The events with no argument, from @state record --help@.
noArguments :: Text -> Set Text
noArguments = Map.keysSet . Map.filter (== "no arguments") . commandsIn

-- | From @state report --help@. A review's needs a url: 'reviewReports'.
reportNames :: Text -> [Text]
reportNames = Map.keys . Map.delete "review" . commandsIn

-- | The commands a help text lists, each with its description on one line.
commandsIn :: Text -> Map Text Text
commandsIn =
    Map.fromList
        . entries
        . takeWhile (not . Text.null)
        . drop 1
        . dropWhile (/= "Available commands:")
        . Text.lines
  where
    -- A name is indented by two. A description can go on, or start, below it.
    entries = \case
        [] -> []
        line : rest ->
            let (more, others) = span ("   " `Text.isPrefixOf`) rest
             in case Text.words (Text.unwords (line : more)) of
                    [] -> entries others
                    name : about -> (name, Text.unwords about) : entries others

-- | One role per family, from @state roles@: a family is named as a role of it.
familiesIn :: Text -> [Text]
familiesIn text =
    Set.toList
        (Set.fromList [family | [_, family] <- map Text.words (Text.lines text)])

-- | The flows a run can start with, from @state init --help@.
flowsIn :: Text -> [Text]
flowsIn help =
    foldMap (Text.splitOn "|") . maybeToList $
        lookup "--flow" . (zip <*> drop 1) . Text.words $
            Text.replace "[" "" (Text.replace "]" "" help)
