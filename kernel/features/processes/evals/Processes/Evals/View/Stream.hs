{- | Reads what an agent did from the stream Claude Code prints: one JSON object
a line (@--output-format stream-json@).

An exception to the kernel's vendor-free rule (@.claude/rules/agents-kernel.md@):
this module alone knows that format. Only the evals use it, and @state@ does not
hold it.
-}
module Processes.Evals.View.Stream (readTranscript) where

import Data.Aeson (FromJSON, Key, Object, Value (..), decodeStrict, (.:))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (unsnoc)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Span (parseModelId)
import Numeric.Natural (Natural)
import Processes.Evals.Data.Derived.Run (Tokens (..), parseClientVersion)
import Processes.Evals.Data.Derived.Transcript (
    Session (..),
    Step (..),
    Transcript (..),
 )
import Processes.Evals.Logic.Command (editsBelow, shellSteps)
import Shared.Stored.Artifact (AbsPath)

{- | The first turn of the lead agent that ran in this directory. A line that is
no JSON, or of a kind not known here, is passed over, so any bytes are a turn.

The turn ends at the first result. Where a subagent runs in the background the
client holds that result back and starts the next turn first, so a second start
ends the turn too.
-}
readTranscript :: AbsPath -> ByteString -> Transcript
readTranscript cwd stream =
    Transcript
        { steps = concat [steps | Called steps <- blocks]
        , final = case unsnoc blocks of
            Just (_, Wrote text) -> if end.clean then Just text else Nothing
            Just (_, Called _) -> Nothing
            Nothing -> Nothing
        , session = listToMaybe [session | Started (Just session) <- take 1 fromStart]
        , tokens =
            -- Each line of a message repeats the usage of the whole message.
            foldMap (.usage) (nubOrdOn (.id) messages) <> end.reported
        }
  where
    (untilResult, fromResult) = break isFinished (leadLines cwd stream)
    (beforeStart, fromStart) = break isStarted untilResult
    (turn, fromRestart) = break isStarted (drop 1 fromStart)
    messages = [message | Said message <- beforeStart <> turn]
    blocks = foldMap (.blocks) messages
    end = case (fromRestart, fromResult) of
        (_ : _, _) -> End {clean = True, reported = mempty}
        ([], Finished result : _) -> result
        -- Cut off, by a cap or a timeout.
        ([], _) -> End {clean = False, reported = mempty}

-- | A line that says something of the lead's turn.
data Line
    = -- | What it runs on, if the line tells.
      Started (Maybe Session)
    | Said Message
    | Finished End

-- | A part of a message: the client prints a line for each block of it.
data Message = Message {id :: Text, usage :: Tokens, blocks :: [Block]}

data Block
    = -- | A tool call, and the steps it is: none for a tool no case names.
      Called [Step]
    | Wrote Text

-- | How a turn ended, and the output tokens it reported, the one count its messages lack.
data End = End {clean :: Bool, reported :: Tokens}

isStarted :: Line -> Bool
isStarted = \case
    Started _ -> True
    Said _ -> False
    Finished _ -> False

isFinished :: Line -> Bool
isFinished = \case
    Finished _ -> True
    Started _ -> False
    Said _ -> False

leadLines :: AbsPath -> ByteString -> [Line]
leadLines cwd =
    mapMaybe (lineOf cwd)
        . filter (not . holds "parent_tool_use_id")
        . mapMaybe decodeStrict
        . Char8.lines

lineOf :: AbsPath -> Object -> Maybe Line
lineOf cwd line =
    textField "type" line >>= \case
        "system" | textField "subtype" line == Just "init" -> Just (Started (sessionOf line))
        "assistant" -> Said <$> messageOf cwd line
        "result" -> Just (Finished (endOf line))
        _ -> Nothing

sessionOf :: Object -> Maybe Session
sessionOf line =
    Session
        <$> (parseModelId =<< textField "model" line)
        <*> (parseClientVersion =<< textField "claude_code_version" line)

endOf :: Object -> End
endOf line =
    End
        { clean =
            textField "subtype" line == Just "success"
                && field "is_error" line /= Just True
        , reported =
            foldMap
                (\usage -> mempty {output = count "output_tokens" usage})
                (field "usage" line)
        }

messageOf :: AbsPath -> Object -> Maybe Message
messageOf cwd line = do
    message <- field "message" line
    id' <- field "id" message
    pure
        Message
            { id = id'
            , usage = foldMap inputTokens (field "usage" message)
            , blocks =
                -- Beside an error stand the client's words, not the agent's.
                if holds "error" line
                    then []
                    else
                        mapMaybe
                            (blockOf cwd)
                            [block | Object block <- fromMaybe [] (field "content" message)]
            }

{- | A message's tokens but for its output: the count there is a placeholder, and
only the result tells the real one. The client's @input_tokens@ leaves out both
cache counts.
-}
inputTokens :: Object -> Tokens
inputTokens usage =
    Tokens
        { input = count "input_tokens" usage + cacheRead + cacheWrite
        , cacheRead
        , cacheWrite
        , output = 0
        }
  where
    cacheRead = count "cache_read_input_tokens" usage
    cacheWrite = count "cache_creation_input_tokens" usage

blockOf :: AbsPath -> Object -> Maybe Block
blockOf cwd block =
    textField "type" block >>= \case
        "text" -> Wrote <$> field "text" block
        "tool_use" ->
            Just . Called $
                callSteps
                    cwd
                    (fromMaybe "" (field "name" block))
                    (fromMaybe mempty (field "input" block))
        _ -> Nothing

-- | The steps a call of the tool with this name and input is.
callSteps :: AbsPath -> Text -> Object -> [Step]
callSteps cwd tool input
    | tool `elem` ["Bash", "Monitor"] =
        foldMap (shellSteps cwd) (field "command" input)
    -- The client has called the same tool by both names.
    | tool `elem` ["Agent", "Task"] =
        foldMap (pure . Spawned . AgentRole) (field "subagent_type" input)
    | tool `elem` ["Edit", "Write"] =
        [Edited | any (editsBelow cwd) (field "file_path" input)]
    | tool == "SendMessage" = [Messaged]
    | otherwise = []

-- | None of a count that is null, absent or no count.
count :: Key -> Object -> Natural
count key = fromMaybe 0 . field key

-- | Whether the key is there and not null.
holds :: Key -> Object -> Bool
holds key = any (/= Null) . KeyMap.lookup key

textField :: Key -> Object -> Maybe Text
textField = field

-- | The value of the key, if it is there and of the type asked for.
field :: (FromJSON a) => Key -> Object -> Maybe a
field key = parseMaybe (.: key)
