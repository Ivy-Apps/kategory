{- | Whether a logged question's event, or a need's, is taken. It judges on
replay too, not only before an append: an old run keeps the refusals it had.
-}
module Facts.Questions.Logic.Decide (
    decide,
    forTriage,
    forwardedAsking,
    fromAbove,
) where

import Control.Monad (void, when)
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Run.Stored.Principal (Principal)
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..), isOn)
import Facts.Questions.Data.Derived.Ruling (Refusal (MayNotRule))
import Facts.Questions.Data.Derived.State (
    EventRefusal (..),
    Grounds (..),
    Questions (..),
    Row (..),
 )
import Facts.Questions.Data.Stored.Asking (Asking (..))
import Facts.Questions.Data.Stored.Event (QuestionEvent (..))
import Facts.Questions.Data.Stored.Question (
    Above,
    Basis (..),
    Proposal (..),
    Question (..),
 )
import Facts.Questions.Logic.Route (deliver)
import Facts.Questions.Logic.Triage (ownLine, passOn, rule)
import Shared.Stored.Id (EventId (..), RunId)
import Shared.Stored.QId (QId)

{- | The checks of each event run in this order: a line two of them refuse
keeps the first one's refusal.
-}
decide :: Grounds -> Questions -> QuestionEvent -> Either EventRefusal ()
decide grounds questions = \case
    Asked asking _ ->
        when (Set.member asking.question.qid questions.everAsked) $
            Left (AskedTwice asking.question.qid)
    RetaggedSecurity qid -> void (forTriage qid questions.pending)
    RuledOn qid proposal -> do
        question <- (.question) <$> forTriage qid questions.pending
        -- Never none here: the run gives a row with every pending question.
        row <- maybe (Left (NotPending qid)) Right grounds.row
        let known = knownBasis grounds.run grounds.seen qid proposal.basis
            allowed basis =
                first NotAllowed $
                    if row.forwardsOnly
                        then Left (MayNotRule qid grounds.rung question.kind)
                        else void (rule row.up grounds.rung question.kind question proposal {basis})
        -- The question's own line, by whatever id, is its own basis, known or not.
        case proposal.basis of
            Just (AnsweredBy event)
                | Set.member event grounds.askedOn ->
                    allowed (Just (AnsweredBy (ownLine qid))) >> known
            basis -> known >> allowed basis
    {- The row only, not 'Facts.Questions.Logic.Triage.pass': a log from before
    the after-confirm rule still replays. -}
    Forwarded qid to -> do
        question <- (.question) <$> forTriage qid questions.pending
        void . first NotAllowed $ passOn grounds.rung question.kind question
        fromAbove grounds.principal qid to
    Answered qid _ by _ -> do
        traverse_ (Left . AnsweredOtherwise qid) grounds.held
        _ <- forwardedAsking qid questions.pending
        fromAbove grounds.principal qid by
    {- One still in triage is refused like its answer, so a park never lets a
    kind the run must answer itself be answered from above. -}
    QuestionParked qid _ -> void (forwardedAsking qid questions.pending)
    UserNeeded _ -> Right ()
    UserNeededDone target _ ->
        when (Map.notMember target grounds.needs) $ Left (NoOpenNeed target)

{- | A basis naming a line names one the run logged: a hook's line by its
digest, the run's own by its seq. Another run's line is not checked: its
log is not read here.
-}
knownBasis ::
    RunId -> Set EventId -> QId -> Maybe Basis -> Either EventRefusal ()
knownBasis run seen qid = \case
    Just (AnsweredBy event@(Hashed _)) -> logged event
    Just (AnsweredBy event@(Numbered on _))
        | on == run -> logged event
        | otherwise -> Right ()
    Just (Obvious _) -> Right ()
    Nothing -> Right ()
  where
    logged event
        | Set.member event seen = Right ()
        | otherwise = Left (UnknownBasis qid event)

-- | The question this run has yet to rule on or forward.
forTriage :: QId -> [Pending] -> Either EventRefusal Asking
forTriage qid pending =
    pendingOf qid pending >>= \open -> case open.waits of
        ForTriage -> Right open.asking
        ForAnswer -> Left (AlreadyForwarded qid)
        ForLater _ -> Left (IsParked qid)

{- | The question this run forwarded, for its answer to come down: a parked one
was forwarded before it was parked.
-}
forwardedAsking :: QId -> [Pending] -> Either EventRefusal Asking
forwardedAsking qid pending =
    pendingOf qid pending >>= \open -> case open.waits of
        ForTriage -> Left (NotForwarded qid)
        ForAnswer -> Right open.asking
        ForLater _ -> Right open.asking

pendingOf :: QId -> [Pending] -> Either EventRefusal Pending
pendingOf qid = maybe (Left (NotPending qid)) Right . find (isOn qid)

-- | Questions go up to, and answers come down from, whoever started the run.
fromAbove :: Principal -> QId -> Above -> Either EventRefusal ()
fromAbove principal qid named
    | named == deliver principal = Right ()
    | otherwise = Left (NotAbove qid named)
