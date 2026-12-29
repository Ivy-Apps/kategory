-- | The events a harness tells the kernel's hooks, as @state-hook@ reads them.
module SameKernel.Hook (Place (..), hooks, workerId) where

import Data.Aeson (Value (Null), encode, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as Lazy
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import SameKernel.Command (Command (..), Named)
import SameKernel.Moment (RunId (..), SessionId (..))

-- | The session a hook speaks for.
data Place = Place
    { session :: SessionId
    , worktree :: FilePath
    , clock :: UTCTime
    }

-- | The one worker the hooks speak for: a session has to bind it to its run.
workerId :: Text
workerId = "a1"

{- | One call of each hook, for the run, the role of its worker and what that
worker hands back.
-}
hooks :: Place -> RunId -> Text -> Text -> [Named]
hooks place (RunId run) role handback =
    [ hook "spawn" "spawn" (before "delegate" delegate [])
    , hook "handback" "handback" $
        before "handback" ["message" .= handback] [worker role]
    , hook "stop" "stop" $
        message
            "agentStop"
            [ worker role
            , "running" .= ([] :: [Text])
            , "response_model" .= Null
            , "final_message" .= text "bye"
            , "waits" .= ([] :: [Value])
            , "requests" .= [request place.clock]
            ]
    , hook "resume" "resume" $
        message
            "sessionStart"
            [ "source" .= text "startup"
            , "request_model" .= Null
            , "provider_name" .= Null
            ]
    , hook "bind-shell" "bind" $
        after
            "shell"
            ["command" .= text "state init --notes /n"]
            ["stdout" .= ("run " <> run <> "\n")]
            Null
    , hook "bind-delegate" "bind" $
        after "delegate" delegate ["agentId" .= text "a2"] Null
    , hook "route-shell" "route" $
        before
            "shell"
            ["command" .= text "state resume 00000000 && state next"]
            []
    , hook "route-edit" "route" (before "edit" file [])
    , hook "route-delegate" "route" (before "delegate" delegate [])
    , hook "begin-agent" "begin" $
        message "agentStart" [worker "implementer"]
    , hook "begin-prompt" "begin" $
        message
            "promptExpansion"
            ["skill" .= text "engineer", "args" .= text "fix it"]
    , hook "begin-skill" "begin" $
        before "skill" ["skill" .= text "engineer"] []
    , hook "stop-call" "stop" $
        after "stopAgent" ["task_id" .= workerId] [] Null
    , hook "stop-error" "stop" $
        message
            "agentError"
            ["error_type" .= text "rate_limited", "detail" .= text "x"]
    , hook "session-end" "stop" $
        message
            "sessionEnded"
            ["reason" .= text "other", "context_peak_tokens" .= Null]
    , hook "sent" "sent" $
        after
            "continueAgent"
            ["to" .= text "s2", "message" .= text "go"]
            ["msg_id" .= text "m1"]
            Null
    , hook "context" "context" $
        after "read" file [] (object ["tokens" .= (900_000 :: Int)])
    ]
  where
    file = ["file_path" .= (place.worktree <> "/a")]
    message = messageAt place
    before tool input more =
        message "beforeTool" $
            more
                <> call tool input
                <> [ "history" .= ([] :: [Text])
                   , "response_model" .= Null
                   , "provider_name" .= Null
                   , "origin" .= text "agent"
                   , "denied" .= False
                   ]
    after tool input output context =
        message "afterTool" $
            call tool input <> ["output" .= object output, "context" .= context]

hook :: Text -> String -> Value -> Named
hook name program event =
    ( "hook-" <> name
    , Command
        { argv = "state-hook" :| [program]
        , stdin = Lazy.toStrict (encode event)
        }
    )

-- | An event with the keys every event has. A key given here wins.
messageAt :: Place -> Text -> [Pair] -> Value
messageAt place event more =
    object $
        [ "agent" .= Null
        , "lead_role" .= Null
        , "harness" .= text "claude-code"
        , "transcript_path" .= Null
        , "launch_dir" .= Null
        , "event" .= event
        , "session" .= session
        , "cwd" .= place.worktree
        ]
            <> more
  where
    SessionId session = place.session

call :: Text -> [Pair] -> [Pair]
call tool input =
    ["tool" .= tool, "call" .= text "toolu_1", "input" .= object input]

worker :: Text -> Pair
worker role = "agent" .= object ["id" .= workerId, "role" .= role]

delegate :: [Pair]
delegate =
    [ "subagent_type" .= text "researcher"
    , "description" .= text "d"
    , "prompt" .= text "Fuel: Max\nx"
    , "model" .= text "opus"
    ]

-- | One model request, as the adapter reads it from a transcript.
request :: UTCTime -> Value
request clock =
    object
        [ "request_id" .= text "req_replay"
        , "time" .= formatTime defaultTimeLocale "%FT%T.000Z" clock
        , "model" .= text "claude-opus-4-5"
        , "source" .= text "hook"
        , "effort" .= text "high"
        , "input_tokens" .= count 3
        , "cache_read_input_tokens" .= count 50
        , "cache_write_input_tokens" .= count 700
        , "cache_write_5m_input_tokens" .= count 200
        , "cache_write_1h_input_tokens" .= count 500
        , "output_tokens" .= count 9000
        , "reasoning_output_tokens" .= count 4000
        ]
  where
    count :: Int -> Int
    count = id

-- | A literal's type, which @.=@ leaves open.
text :: Text -> Text
text = id
