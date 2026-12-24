{- | GitHub's reply to the query of "State.Protocol.Pull.OpenPrs", in the shape
it gave on 2026-12-24, with invented names.
-}
module State.Protocol.Pull.OpenPrsReply (
    Answer (..),
    listedBy,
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
import Text.Read (readMaybe)

-- | What GitHub has for a repository asked for.
data Answer
    = Shown Int [Value]
    | -- | A failure of this kind, this far below the repository.
      Fails Text [Text]
    deriving stock (Show)

{- | A repository's answer from all its PRs, the oldest first, each with its
@PullRequestState@: those the query's arguments ask for. As GitHub, it lists
every state and the oldest first unless told otherwise, and fails with no limit
or one above 100.

<https://docs.github.com/en/graphql/guides/using-pagination-in-the-graphql-api>
-}
listedBy :: GraphQl -> [(Text, OpenPr)] -> Answer
listedBy query prs = case argument "first" >>= readMaybe . Text.unpack of
    Nothing -> Fails "MISSING_PAGINATION_BOUNDARIES" ["pullRequests"]
    Just limit
        | limit > 100 -> Fails "EXCESSIVE_PAGINATION" ["pullRequests"]
        | otherwise -> Shown (length asked) (map nodeOf (take limit (ordered asked)))
  where
    asked = [pr | (state, pr) <- prs, maybe True (== state) (argument "states")]
    ordered
        | (argument "field", argument "direction") == (Just "CREATED_AT", Just "DESC") =
            reverse
        | otherwise = id
    argument name = case Text.breakOn (name <> ": ") arguments of
        (_, "") -> Nothing
        (_, found) ->
            Just
                ( Text.takeWhile
                    (`notElem` [',', '}'])
                    (Text.drop (Text.length name + 2) found)
                )
    arguments =
        Text.takeWhile (/= ')') (snd (Text.breakOn "pullRequests(" query.document))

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
