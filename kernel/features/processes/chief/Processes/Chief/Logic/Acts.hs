{- | When chief's own log already holds a deed, so it is not logged twice: a
command run again, or a message a command logged and a hook then sees sent.
Asked under the lock of chief's run, of the lines it keeps: a voided one holds none.
-}
module Processes.Chief.Logic.Acts (
    stillWithin,
    isRepeat,
    toldByCommand,
    isSendOf,
    answerGiven,
) where

import Data.List (tails)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Facts.Questions.Data.Stored.Asking (Asking (..))
import Facts.Questions.Data.Stored.Decider (
    Decider (..),
    Proof (..),
    ProofSource (..),
 )
import Facts.Questions.Data.Stored.Question (Question (..))
import Processes.Chief.Data.Stored.Event (
    Act (Did),
    Address (..),
    AnswerBy (..),
    AnswerGiven (..),
    ChiefEvent (Acted),
    Deed (..),
    ItemKey,
    Receiver (..),
    Recipient (..),
    Settling (..),
    actItems,
    settles,
 )
import Processes.Chief.Logic.Lineage (Lineage (..), keptLines)
import Processes.Chief.Logic.RelayedAnswer (
    Decided (..),
    askingOf,
    newestDecided,
 )
import Run.Event (Envelope (..), Event (Chief), Source (Cli))
import Run.State (RunState (..))
import Shared.Stored.Id (EventRef (..), RunId)
import Shared.Stored.QId (QId)
import Shared.Stored.Text (Verbatim, verbatimText)

-- | Whether a line logged then is younger than this now.
stillWithin :: UTCTime -> NominalDiffTime -> Envelope -> Bool
stillWithin now wait line = now < addUTCTime wait line.ts

{- | Whether chief's log holds this deed, with all of these items, and it still
settles. One that hides its items for a time settles no more once a later act
names one of them: the watch goes by the newest act, so it may show that item
again. An issue closed is never a repeat: one found closed is not closed again,
so a second close follows a reopen.
-}
isRepeat :: UTCTime -> [Envelope] -> Deed -> [ItemKey] -> Bool
isRepeat now kept deed items =
    or
        [ sameDeed deed held && all (`elem` its) items
        | line : later <- tails kept
        , (_, held, its) <- settlingDeeds now [line]
        , case settles (Did held its) of
            ForGood -> True
            HidesFor _ -> not (actedOnSince later its)
            ClaimsFor _ -> not (actedOnSince later its)
        ]
  where
    actedOnSince later its =
        or
            [ any (`elem` its) (actItems act)
            | Chief (Acted act) <- map (.event) later
            ]

-- | One deed, however often its command ran: a message is one whatever address it went to.
sameDeed :: Deed -> Deed -> Bool
sameDeed new held = case new of
    IssueClosed _ -> False
    Told (LeadOf run _) text ->
        (run, text) `elem` [(run', text') | Told (LeadOf run' _) text' <- [held]]
    Told (SentTo _) _ -> same
    Answered _ -> same
    Merged _ _ -> same
    Archived _ _ -> same
    Revived _ _ -> same
  where
    same = new == held

{- | The receivers a command logged this text for, while such a line still
settles: a send of it to one of them is that message. Blanks at the ends of the
text do not count.
-}
toldByCommand :: UTCTime -> [Envelope] -> Verbatim -> [Receiver]
toldByCommand now kept sent =
    [ to
    | (Cli, Told to text, _) <- settlingDeeds now kept
    , trimmed text == trimmed sent
    ]
  where
    trimmed = Text.strip . verbatimText

-- | The deeds chief's log holds that still settle, each with its line's source and its items.
settlingDeeds :: UTCTime -> [Envelope] -> [(Source, Deed, [ItemKey])]
settlingDeeds now kept =
    [ (line.source, deed, items)
    | line <- kept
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
isSendOf :: Recipient -> [RunId] -> [Receiver] -> Bool
isSendOf to ledThere = any $ \case
    LeadOf run (Address told) -> Recipient told == to || run `elem` ledThere
    SentTo told -> told == to

{- | The answer chief gave to a question, as this root run holds it.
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
            , line = EventRef root.state.run held.line
            , by
            }
