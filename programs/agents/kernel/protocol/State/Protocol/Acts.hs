{- | When chief's own log already holds a deed, so it is not logged twice: a
command run again, or a message a command logged and a hook then sees sent.
Asked under the lock of chief's run.
-}
module State.Protocol.Acts (
    stillWithin,
    isRepeat,
    toldByCommand,
    isSendOf,
    answerGiven,
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import State.Protocol.Lineage (Lineage (..), keptLines)
import State.Protocol.RelayedAnswer (Decided (..), askingOf, newestDecided)
import State.Run.Ask (QId, Question (..), Verbatim, verbatimText)
import State.Run.ChiefEvent (
    Act (Did),
    Address (..),
    AnswerBy (..),
    AnswerGiven (..),
    ChiefEvent (Acted),
    Deed (..),
    ItemKey,
    Receiver (..),
    Settling (..),
    settles,
 )
import State.Run.Event (
    Asking (..),
    Decider (..),
    Envelope (..),
    Event (Chief),
    Proof (..),
    ProofSource (..),
    Source (Cli),
 )
import State.Run.Id (RunId)

-- | Whether a line logged then is younger than this now.
stillWithin :: UTCTime -> NominalDiffTime -> Envelope -> Bool
stillWithin now wait line = now < addUTCTime wait line.ts

{- | Whether chief's log holds this deed, with all of these items, and it still
settles. An issue closed is never a repeat: one found closed is not closed
again, so a second close follows a reopen.
-}
isRepeat :: UTCTime -> [Envelope] -> Deed -> [ItemKey] -> Bool
isRepeat now logged deed items =
    or
        [ sameDeed deed held && all (`elem` its) items
        | (_, held, its) <- settlingDeeds now logged
        ]

-- | One deed, however often its command ran: a message is one whatever address it went to.
sameDeed :: Deed -> Deed -> Bool
sameDeed new held = case (new, held) of
    (IssueClosed _, _) -> False
    (Told (LeadOf run _) text, Told (LeadOf run' _) text') -> run == run' && text == text'
    _ -> new == held

{- | The receivers a command logged this text for, while such a line still
settles: a send of it to one of them is that message. Blanks at the ends of the
text do not count.
-}
toldByCommand :: UTCTime -> [Envelope] -> Verbatim -> [Receiver]
toldByCommand now logged sent =
    [ to
    | (Cli, Told to text, _) <- settlingDeeds now logged
    , trimmed text == trimmed sent
    ]
  where
    trimmed = Text.strip . verbatimText

-- | The deeds chief's log holds that still settle, each with its line's source and its items.
settlingDeeds :: UTCTime -> [Envelope] -> [(Source, Deed, [ItemKey])]
settlingDeeds now logged =
    [ (line.source, deed, items)
    | line <- logged
    , Chief (Acted act@(Did deed items)) <- [line.event]
    , settlesStill line act
    ]
  where
    settlesStill line act = case settles act of
        ForGood -> True
        HidesFor wait -> stillWithin now wait line
        ClaimsFor wait -> stillWithin now wait line

{- | Whether a send to this address is the message told to one of these
receivers: at that address, or the lead of a run that takes messages there now.
-}
isSendOf :: Text -> [RunId] -> [Receiver] -> Bool
isSendOf to ledThere = any $ \case
    LeadOf run (Address told) -> told == to || run `elem` ledThere
    SentTo told -> told == to

{- | The answer chief gave to a question, as the root run that asked holds it.
None when its newest answer did not come through chief.
-}
answerGiven :: Lineage -> QId -> Maybe AnswerGiven
answerGiven root qid = do
    asking <- askingOf (keptLines root) qid
    held <- Map.lookup qid (newestDecided root.state root.logged)
    by <- case held.decider of
        InAgentSession -> Nothing
        UserSaid _ -> Just UsersWords
        ByProof proof -> Just $ case proof.foundIn of
            PermittedPlan _ plan -> PlanPermission plan
            InstructedLine _ -> ChiefsProof
            RepoFile {} -> ChiefsProof
    Just
        AnswerGiven
            { qid
            , question = asking.question.text
            , reply = held.reply
            , line = held.line
            , by
            }
