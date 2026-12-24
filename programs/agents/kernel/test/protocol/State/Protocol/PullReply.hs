{- | GitHub's reply to the query of "State.Protocol.Pull.Query", node by node,
in the shape it gave on 2026-12-24.
-}
module State.Protocol.PullReply (
    -- * The reply
    reply,
    notFound,
    mainRef,
    requiredRule,

    -- * Of a pull request
    reviews,
    reviewsCut,
    reviewNode,
    opinionNode,
    commentNode,
    basesChanged,
    suites,

    -- * Checks
    rollup,
    runNode,
    statusNode,

    -- * Pages
    page,
    cut,

    -- * What a document asks for
    selectedBy,
) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import State.Protocol.Pull
import State.Step.Artifact (Branch, Sha, branchText, shaText)

-- * The reply

-- | What this document gets of a repository, to this account, with these errors.
reply :: Text -> Login -> [Value] -> Value -> Value
reply document viewer errors repository =
    object
        ( ( "data"
                .= selectedBy
                    document
                    (object ["viewer" .= loginNode viewer, "repository" .= repository])
          )
            : ["errors" .= errors | not (null errors)]
        )

notFound :: [Text] -> Value
notFound path =
    object
        [ "type" .= ("NOT_FOUND" :: Text)
        , "path" .= path
        , "message" .= ("Could not resolve" :: Text)
        ]

-- | The default branch, with the checks its classic protection requires, its rules and its head's checks.
mainRef :: Branch -> Maybe [Text] -> Value -> Sha -> Value -> Value
mainRef name classic rules sha checks =
    object
        [ "name" .= branchText name
        , "refUpdateRule"
            .= fmap (\contexts -> object ["requiredStatusCheckContexts" .= contexts]) classic
        , "rules" .= rules
        , "target" .= object ["oid" .= shaText sha, "statusCheckRollup" .= checks]
        ]

requiredRule :: [Required] -> Value
requiredRule required =
    object
        [ "type" .= ("REQUIRED_STATUS_CHECKS" :: Text)
        , "parameters"
            .= object
                [ "requiredStatusChecks"
                    .= [ object ["context" .= check.name, "integrationId" .= check.app]
                       | check <- required
                       ]
                ]
        ]

-- * Of a pull request

-- | The PR's reviews, all of them.
reviews :: [Value] -> [Pair]
reviews nodes = reviewsCut (length nodes) [] nodes

-- | The newest of this many reviews, and the authors GitHub names from the oldest on.
reviewsCut :: Int -> [Login] -> [Value] -> [Pair]
reviewsCut total authors newest =
    [ "reviews" .= object ["totalCount" .= total, "nodes" .= newest]
    , "reviewers"
        .= object ["nodes" .= [object ["author" .= loginNode who] | who <- authors]]
    ]

-- | A review with this body and page of inline comments, each with its last edit.
reviewNode ::
    Maybe Login ->
    UTCTime ->
    Text ->
    ([Value] -> Value) ->
    [(Maybe UTCTime, Text)] ->
    Value
reviewNode author at body paging inline =
    object
        [ "author" .= fmap loginNode author
        , "submittedAt" .= at
        , "lastEditedAt" .= Null
        , "body" .= body
        , "comments"
            .= paging
                [object ["body" .= text, "lastEditedAt" .= edited] | (edited, text) <- inline]
        ]

-- | An opinion in this state, whatever its verdict.
opinionNode :: Text -> Opinion -> Value
opinionNode state opinion =
    object
        [ "author" .= fmap loginNode opinion.author
        , "submittedAt" .= opinion.at
        , "state" .= state
        , "commit" .= fmap (\sha -> object ["oid" .= shaText sha]) opinion.commit
        ]

commentNode :: Said -> Value
commentNode said =
    object
        [ "author" .= fmap loginNode said.author
        , "createdAt" .= said.at
        , "updatedAt" .= fromMaybe said.at said.edited
        , "lastEditedAt" .= said.edited
        , "body" .= Text.intercalate "\n" said.texts
        ]

-- | The changes of the PR's base.
basesChanged :: [UTCTime] -> Pair
basesChanged times =
    "timelineItems"
        .= object ["nodes" .= [object ["createdAt" .= at] | at <- times]]

-- | The check suites of the head, each with who pushed it, if a push made it.
suites :: [(Maybe Login, UTCTime)] -> Pair
suites pushes =
    "commits"
        .= object
            [ "nodes"
                .= [ object
                        ["commit" .= object ["checkSuites" .= object ["nodes" .= map suite pushes]]]
                   ]
            ]
  where
    suite (who, at) =
        object
            [ "createdAt" .= at
            , "push" .= fmap (\login -> object ["pusher" .= loginNode login]) who
            ]

loginNode :: Login -> Value
loginNode (Login login) = object ["login" .= login]

-- * Checks

rollup :: [Value] -> Value
rollup checks = object ["contexts" .= page checks]

{- | A run of an app's check with this status and conclusion, whatever its
outcome. Only GitHub Actions has a workflow.
-}
runNode :: Text -> Maybe Text -> Reported -> Value
runNode status conclusion run =
    object
        [ "__typename" .= ("CheckRun" :: Text)
        , "name" .= run.name
        , "startedAt" .= run.started
        , "status" .= status
        , "conclusion" .= conclusion
        , "checkSuite" .= case run.source of
            CommitStatus -> Null
            CheckRun {app, workflow, event} ->
                object
                    [ "app" .= object ["databaseId" .= app]
                    , "workflowRun"
                        .= fmap
                            (\name -> object ["event" .= event, "workflow" .= object ["name" .= name]])
                            workflow
                    ]
        ]

-- | A commit status in this state, whatever its outcome.
statusNode :: Text -> Reported -> Value
statusNode state status =
    object
        [ "__typename" .= ("StatusContext" :: Text)
        , "context" .= status.name
        , "createdAt" .= status.started
        , "state" .= state
        ]

-- * Pages

-- | A whole list.
page :: [Value] -> Value
page = paged []

-- | A page that says there are more on this side.
cut :: Key -> [Value] -> Value
cut side = paged [side]

paged :: [Key] -> [Value] -> Value
paged more nodes =
    object
        [ "pageInfo"
            .= object [side .= (side `elem` more) | side <- ["hasNextPage", "hasPreviousPage"]]
        , "nodes" .= nodes
        ]

-- * What a document asks for

data Selection
    = -- | A field by its alias, or its name without one, and what is asked of it.
      Field Text [Selection]
    | -- | What is asked of a node of this type alone.
      On Text [Selection]
    | Spread Text

-- | Only the fields this document asks for, as GitHub answers it.
selectedBy :: Text -> Value -> Value
selectedBy document = select (Map.findWithDefault [] "" definitions)
  where
    definitions = definitionsIn (tokens document)
    select asked = \case
        Object node | not (null asked) -> Object (KeyMap.fromList (pairs node asked))
        Array nodes -> Array (select asked <$> nodes)
        leaf -> leaf
    pairs node = concatMap $ \case
        Field name inner ->
            [ (key, select inner value)
            | let key = Key.fromText name
            , Just value <- [KeyMap.lookup key node]
            ]
        On kind inner
            | maybe True (== String kind) (KeyMap.lookup "__typename" node) ->
                pairs node inner
            | otherwise -> []
        Spread name -> pairs node (Map.findWithDefault [] name definitions)

-- | The query under no name, and each fragment under its own.
definitionsIn :: [Text] -> Map Text [Selection]
definitionsIn = \case
    "query" : _ : "{" : rest -> define "" rest
    "fragment" : name : "on" : _ : "{" : rest -> define name rest
    _ -> Map.empty
  where
    define name rest =
        let (inner, after) = selections rest
         in Map.insert name inner (definitionsIn after)

-- | The selections up to the brace that closes them, and what follows it.
selections :: [Text] -> ([Selection], [Text])
selections = \case
    [] -> ([], [])
    "}" : rest -> ([], rest)
    "..." : "on" : kind : "{" : rest -> nested (On kind) rest
    "..." : name : rest -> next (Spread name) rest
    alias : ":" : _ : rest -> field alias rest
    name : rest -> field name rest
  where
    field name = \case
        "{" : rest -> nested (Field name) rest
        rest -> next (Field name []) rest
    nested selection rest = let (inner, after) = selections rest in next (selection inner) after
    next selection rest = let (others, after) = selections rest in (selection : others, after)

-- | Its words and marks, without the arguments, which hold no parenthesis.
tokens :: Text -> [Text]
tokens = Text.words . spaced . withoutArguments
  where
    spaced text =
        foldr
            (\mark -> Text.replace mark (" " <> mark <> " "))
            text
            ["{", "}", "...", ":"]
    withoutArguments text = case Text.breakOn "(" text of
        (whole, "") -> whole
        (before, rest) ->
            before <> " " <> withoutArguments (Text.drop 1 (Text.dropWhile (/= ')') rest))
