{- | GitHub's reply to the query of "State.Protocol.Pull.OpenPrs", in the shape
it gave on 2026-12-24, with invented names.
-}
module State.Protocol.Pull.OpenPrsReply (
    Answer (..),
    openPrsReply,
    aliasesIn,
    nodeOf,
    user,
    rollupIn,
) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Text (Text)
import Data.Text qualified as Text
import State.GraphQl (GraphQl (..))
import State.Protocol.Pull (Outcome (..))
import State.Protocol.Pull.OpenPrs (Author (..), OpenPr (..))
import State.Protocol.PullReply (notFound, selectedBy)
import State.Step.Artifact (prUrl, urlText)

-- | What GitHub has for a repository asked for.
data Answer
    = Shown Int [Value]
    | -- | A failure of this kind, this far below the repository.
      Fails Text [Text]
    deriving stock (Show)

-- | These answers, one for each repository in order. Only the fields the query asks for are in it.
openPrsReply :: GraphQl -> [Answer] -> Value
openPrsReply query answers = object (("data" .= shown) : errors)
  where
    aliased = zip (aliasesIn query) answers
    shown =
        selectedBy
            query.document
            (object [Key.fromText alias .= dataOf answer | (alias, answer) <- aliased])
    dataOf = \case
        Shown total nodes ->
            object ["pullRequests" .= object ["totalCount" .= total, "nodes" .= nodes]]
        Fails _ _ -> Null
    errors =
        [ "errors" .= failures
        | let failures = [failure kind (alias : below) | (alias, Fails kind below) <- aliased]
        , not (null failures)
        ]
    failure "NOT_FOUND" path = notFound path
    failure kind path =
        object ["type" .= kind, "path" .= path, "message" .= ("No." :: Text)]

-- | The aliases the query gives its repositories, in order.
aliasesIn :: GraphQl -> [Text]
aliasesIn query =
    [ Text.strip alias
    | line <- Text.lines query.document
    , (alias, rest) <- [Text.breakOn ": repository(" line]
    , not (Text.null rest)
    ]

nodeOf :: OpenPr -> Value
nodeOf open =
    object
        [ "url" .= urlText (prUrl open.address)
        , "title" .= open.title
        , "isDraft" .= open.draft
        , "author" .= case open.author of
            Dependabot -> user "Bot" "dependabot"
            SomeoneElse -> user "User" "bob"
        , "statusCheckRollup" .= rollupIn (stateOf <$> open.checks)
        ]
  where
    stateOf = \case
        Passed -> "SUCCESS"
        Unfinished -> "PENDING"
        Failed -> "FAILURE"
        Cancelled -> "ERROR"

user :: Text -> Text -> Value
user kind login = object ["__typename" .= kind, "login" .= login]

rollupIn :: Maybe Text -> Value
rollupIn = maybe Null (\state -> object ["state" .= state])
