-- | How the log writes the questions' events and reads them back, and how the store spells a question's kind.
module Facts.Questions.Data.Stored.Codec (
    questionEventData,
    questionEventReaders,
    questionKindName,
) where

import Data.Aeson (Object, Value, withObject, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, list, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Graph.Step (StateName (..))
import Engine.Run.Codec (weightData, weightOf)
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Decider (
    Decider (..),
    Proof (..),
    ProofSource (..),
 )
import Facts.Questions.Data.Stored.Event (QuestionEvent (..))
import Facts.Questions.Data.Stored.Need (Need (..))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (..),
    Kind (..),
    Proposal (..),
    Question (..),
 )
import Shared.Stored.Artifact (
    absPathText,
    parseUri,
    sha256Text,
    uriText,
 )
import Shared.Stored.Codec (
    ijsonNatural,
    labelsData,
    labelsOf,
    lineKeyAt,
    nonBlankAt,
    oneLineAt,
    pathNamed,
    planFileAt,
    qidData,
    qidOf,
    replyData,
    replyOf,
    runIdOf,
    taskRefData,
    taskRefOf,
    verbatimAt,
 )
import Shared.Stored.Field qualified as Field
import Shared.Stored.FilePath qualified as Review (lineNumber, pathText)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (eventIdText, parseEventId, runIdText)
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.Quote qualified as Verification (Quote (..))
import Shared.Stored.StepArtifact (
    named,
    parseRepo,
    repoText,
    tag,
    tagged,
    unknownCase,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (oneLineText, verbatimText)

questionEventData :: QuestionEvent -> Series
questionEventData = \case
    Asked Asking {question, step = StateName step, from} labels ->
        qidData question.qid
            <> "question_kind" .= questionKindName question.kind
            <> "question" .= oneLineText question.text
            <> "step" .= step
            <> pair "from" (askerEncoding from)
            <> labelsData labels
    -- #360 writes the kind, though it is only ever Security.
    RetaggedSecurity qid -> qidData qid <> "question_kind" .= questionKindName Security
    RuledOn qid proposal ->
        qidData qid
            <> "answer" .= oneLineText proposal.answer
            <> "reason" .= oneLineText proposal.why
            <> "cost" .= oneLineText proposal.cost
            <> pair "basis" (basisEncoding proposal.basis)
            <> weightData proposal.weight
    Forwarded qid to -> qidData qid <> pair "to" (partyEncoding to)
    Answered qid reply by decider ->
        qidData qid
            <> replyData reply
            <> pair "by" (partyEncoding by)
            <> deciderData decider
    QuestionParked qid why -> qidData qid <> "reason" .= oneLineText why
    UserNeeded need ->
        "text" .= Artifact.nonBlankText need.text
            <> pair "blocks" (list (pairs . taskRefData) (Set.toList need.blocks))
            <> foldMap (("url" .=) . uriText) need.url
    UserNeededDone n note -> "need" .= n <> foldMap (("note" .=) . Artifact.nonBlankText) note

questionEventReaders :: [(Text, Object -> Parser QuestionEvent)]
questionEventReaders =
    [
        ( "asked"
        , \obj -> Asked <$> askingOf obj <*> labelsOf obj
        )
    ,
        ( "retagged"
        , \obj ->
            RetaggedSecurity
                <$> qidOf obj
                <* (obj .: "question_kind" >>= security)
        )
    ,
        ( "ruled"
        , \obj ->
            RuledOn
                <$> qidOf obj
                <*> ( Proposal
                        <$> oneLineAt "answer" obj
                        <*> oneLineAt "reason" obj
                        <*> oneLineAt "cost" obj
                        <*> (obj .: "basis" >>= basisOf)
                        <*> weightOf obj
                    )
        )
    ,
        ( "forwarded"
        , \obj ->
            Forwarded <$> qidOf obj <*> (obj .: "to" >>= partyOf)
        )
    ,
        ( "answered"
        , \obj ->
            Answered
                <$> qidOf obj
                <*> replyOf obj
                <*> (obj .: "by" >>= partyOf)
                <*> deciderOf obj
        )
    ,
        ( "parked"
        , \obj ->
            QuestionParked
                <$> qidOf obj
                <*> oneLineAt "reason" obj
        )
    ,
        ( "user_needed"
        , \obj ->
            UserNeeded
                <$> ( Need
                        <$> nonBlankAt "text" obj
                        <*> (Set.fromList <$> (obj .: "blocks" >>= traverse (withObject "block" taskRefOf)))
                        <*> (obj .:? "url" >>= traverse (named "absolute URI" parseUri))
                    )
        )
    ,
        ( "user_needed_done"
        , \obj ->
            UserNeededDone
                <$> (obj .: "need" >>= ijsonNatural)
                <*> (obj .:? "note" >>= traverse (named "note" Artifact.parseNonBlank))
        )
    ]

askingOf :: Object -> Parser Asking
askingOf obj = do
    qid <- qidOf obj
    kind <-
        obj .: "question_kind" >>= named "question kind" (parseByName questionKindName)
    question <- oneLineAt "question" obj
    step <- StateName <$> obj .: "step"
    from <- obj .: "from" >>= askerOf
    pure Asking {question = Question qid kind question, step, from}

-- | A retag to any other kind is refused: no event lowers a 'Security' question.
security :: Text -> Parser ()
security raw
    | raw == questionKindName Security = pure ()
    | otherwise =
        fail ("a question is only ever re-tagged as security, not " <> show raw)

askerEncoding :: Asker -> Encoding
askerEncoding =
    pairs . \case
        Itself -> tag "self"
        Subagent (AgentRole role) -> tag "subagent" <> "role" .= role
        ChildRun run -> tag "child_run" <> "run" .= runIdText run

askerOf :: Value -> Parser Asker
askerOf = tagged "asker" $ \obj -> \case
    "self" -> pure Itself
    "subagent" -> Subagent . AgentRole <$> obj .: "role"
    "child_run" -> ChildRun <$> (obj .: "run" >>= runIdOf)
    other -> unknownCase "asker" other

-- | Who a question goes to, or who answered it.
partyEncoding :: Above -> Encoding
partyEncoding =
    pairs . \case
        TheUser -> tag "user"
        ParentRun run -> tag "parent_run" <> "run" .= runIdText run
        TheCaller -> tag "caller"

partyOf :: Value -> Parser Above
partyOf = tagged "party" $ \obj -> \case
    "user" -> pure TheUser
    "parent_run" -> ParentRun <$> (obj .: "run" >>= runIdOf)
    "caller" -> pure TheCaller
    other -> unknownCase "party" other

{- | Who decided an answer, an optional key: one given in the run's own
session leaves it out, so a log written before the key reads as that. An
older kernel ignores the key and folds the answer the same.
-}
deciderData :: Decider -> Series
deciderData = \case
    InAgentSession -> mempty
    UserSaid said ->
        pair "decided_by" . pairs $ tag "user_said" <> "words" .= verbatimText said
    ByProof (Proof {chief, foundIn, quote = Verification.Quote quote, opinion}) ->
        pair "decided_by" . pairs $
            tag "proven"
                <> "run" .= runIdText chief
                <> pair "source" (proofSourceEncoding foundIn)
                <> "quote" .= Artifact.nonBlankText quote
                <> foldMap ("opinion" .=) opinion

deciderOf :: Object -> Parser Decider
deciderOf obj = obj .:? "decided_by" >>= maybe (pure InAgentSession) relayed
  where
    relayed = tagged "decider" $ \by -> \case
        "user_said" -> UserSaid <$> verbatimAt "words" by
        "proven" ->
            fmap ByProof $
                Proof
                    <$> (by .: "run" >>= runIdOf)
                    <*> (by .: "source" >>= proofSourceOf)
                    <*> (Verification.Quote <$> nonBlankAt "quote" by)
                    <*> (by .:? "opinion" >>= traverse ijsonNatural)
        other -> unknownCase "decider" other

{- | Where a quote stands. @plan_sha256@ and @plan_path@ are optional keys, both
or neither: only a plan's confirm has them, and an older kernel ignores them.
-}
proofSourceEncoding :: ProofSource -> Encoding
proofSourceEncoding =
    pairs . \case
        InstructedLine n -> instructed n
        PermittedPlan n plan ->
            instructed n
                <> "plan_path" .= absPathText plan.path
                <> "plan_sha256" .= sha256Text plan.sha256
        RepoFile repo revision path at ->
            tag "repo_file"
                <> "repo" .= repoText repo
                <> "revision" .= Field.encode Field.sha revision
                <> "path" .= Review.pathText path
                <> "line" .= Review.lineNumber at
  where
    instructed n = tag "instructed" <> "seq" .= n

proofSourceOf :: Value -> Parser ProofSource
proofSourceOf = tagged "proof source" $ \obj -> \case
    "instructed" -> do
        sha <- obj .:? "plan_sha256" :: Parser (Maybe Text)
        maybe InstructedLine (flip PermittedPlan)
            <$> traverse (const (planFileAt "plan_path" "plan_sha256" obj)) sha
            <*> (obj .: "seq" >>= ijsonNatural)
    "repo_file" ->
        RepoFile
            <$> (obj .: "repo" >>= named "repo" parseRepo)
            <*> (obj .: "revision" >>= named "revision" (Field.decode Field.sha))
            <*> (obj .: "path" >>= pathNamed)
            <*> lineKeyAt obj
    other -> unknownCase "proof source" other

-- | A ruling with no basis is @{kind: none}@, never null.
basisEncoding :: Maybe Basis -> Encoding
basisEncoding =
    pairs . \case
        Nothing -> tag "none"
        Just (AnsweredBy event) -> tag "event" <> "event" .= eventIdText event
        Just (Obvious why) -> tag "obvious" <> "reason" .= oneLineText why

basisOf :: Value -> Parser (Maybe Basis)
basisOf = tagged "basis" $ \obj -> \case
    "none" -> pure Nothing
    "event" -> Just . AnsweredBy <$> (obj .: "event" >>= named "event id" parseEventId)
    "obvious" -> Just . Obvious <$> oneLineAt "reason" obj
    other -> unknownCase "basis" other

-- | A question's kind as the log spells it; the CLI's is 'Facts.Questions.Data.Stored.Question.kindName'.
questionKindName :: Kind -> Text
questionKindName = \case
    Fact -> "fact"
    Pick -> "pick"
    Design -> "design"
    Scope -> "scope"
    Confirm -> "confirm"
    Security -> "security"
    Stuck -> "stuck"
