-- | Whose page is due: only the last taker's own page lines count, until the next handover.
module Processes.Handover.Logic.HandoutSpec (spec) where

import Data.List (find)
import Data.Maybe (isJust)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Data.Derived.Takeover (
    PageDue (..),
    Takeover (..),
    Taking (..),
 )
import Processes.Handover.Data.Stored.Handout (Handout (..))
import Processes.Handover.Logic.Handout
import Processes.Handover.Testlib.RelayGen (
    genHandover,
    predecessor,
    successorSession,
 )
import Run.Event (Envelope (..), Event (..))
import Run.Testlib.LogLines (line, noted)
import Run.Testlib.SessionGen (sessionBegun)
import Shared.Stored.Id (AgentId (..), SessionId)
import Shared.Stored.Trigger (StartSource (Startup), Trigger (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "takeoverOf" $ do
        it "counts only the page lines of the session that took the run over last"
            . hedgehog
            $ do
                logged <- forAll genLog
                let taker = (.session) <$> find ((== HandedOut TakenOver) . (.event)) (reverse logged)
                    strangers envelope =
                        envelope.event `elem` map HandedOut [PageOut, PageRefused, LastPageOut]
                            && Just envelope.session /= taker
                    standing = takeoverOf logged
                cover 10 "pages due past a stranger's last page" $
                    pagesLeft standing
                        && any (\l -> strangers l && l.event == HandedOut LastPageOut) logged
                standing === takeoverOf (filter (not . strangers) logged)

        it "starts at page 1 for each new taker, whatever was logged before" . hedgehog $ do
            before <- forAll genLog
            taker <- forAll genSession
            let logged = before `andThen` (taker, HandedOut TakenOver)
            cover
                20
                "an earlier takeover"
                (any ((== HandedOut TakenOver) . (.event)) before)
            takeoverOf logged
                === PagesDue taker (PageDue {takenAt = nextSeq before, number = 1, refused = False})

        it "waits to be taken after any handover, and names who took it last" . hedgehog $ do
            before <- forAll genLog
            taker <- forAll genSession
            pagesOut <- forAll (Gen.list (Range.linear 0 4) genPageLine)
            handover <- forAll genHandover
            let taken = before `andThen` (taker, HandedOut TakenOver)
                logged = foldl andThen taken pagesOut `andThen` (Nothing, handover)
            takeoverOf logged === NotTaken taker

        it "has nothing due once a bind took the run, with no takeover logged"
            . hedgehog
            $ do
                before <- forAll genLog
                handover <- forAll genHandover
                let handed = before `andThen` (Nothing, handover)
                takeoverOf (handed `andThen` (Just successorSession, bound)) === NothingDue

        it "keeps its pages through the bind the hook logs after the takeover"
            . hedgehog
            $ do
                before <- forAll (Gen.filter (pagesLeft . takeoverOf) genLog)
                binder <- forAll genSession
                takeoverOf (before `andThen` (binder, bound)) === takeoverOf before

        it "knows no leader of a run nobody was seen to take" . hedgehog $ do
            handover <- forAll genHandover
            takeoverOf (linesOf [(Just predecessor, handover)]) === NotTaken Nothing

        it "does not take a harness's own session start for a takeover" . hedgehog $ do
            handover <- forAll genHandover
            let handed = linesOf [(Just predecessor, bound), (Nothing, handover)]
                started = (Just successorSession, sessionBegun (ByHarness Startup))
            takeoverOf (handed `andThen` started) === NotTaken (Just predecessor)

        it "has nothing due in a run nobody handed over" $
            map
                (takeoverOf . linesOf)
                [[], [(Just predecessor, bound), (Just predecessor, HandedOut PageOut)]]
                `shouldBe` [NothingDue, NothingDue]

    describe "taking" $ do
        it "goes on only for the known session that took the run over last" . hedgehog $ do
            before <- forAll genLog
            (taker, caller) <- forAll ((,) <$> genSession <*> genSession)
            pagesOut <- forAll (Gen.list (Range.linear 0 4) genPageLine)
            let logged = foldl andThen (before `andThen` (taker, HandedOut TakenOver)) pagesOut
                again = isJust caller && caller == taker
            cover 10 "the taker again" again
            cover 20 "another" (caller /= taker)
            taking caller logged === if again then Again (due caller logged) else Anew

        it "starts over after any handover, whoever asks" . hedgehog $ do
            before <- forAll genLog
            caller <- forAll genSession
            handover <- forAll genHandover
            taking
                caller
                (before `andThen` (caller, HandedOut TakenOver) `andThen` (Nothing, handover))
                === Anew

    describe "due" $ do
        it "is the taker's alone" . hedgehog $ do
            before <- forAll genLog
            taker <- forAll genSession
            caller <- forAll genSession
            cover 20 "the taker" (caller == taker)
            cover 20 "another" (caller /= taker)
            let logged = before `andThen` (taker, HandedOut TakenOver)
            isJust (due caller logged) === (caller == taker)

        it
            "goes on by one page a page out, stays at a refused one, and ends at the last"
            . hedgehog
            $ do
                before <- forAll genLog
                taker <- forAll genSession
                out <- forAll (Gen.int (Range.linear 0 12))
                let logged =
                        iterate
                            (`andThen` (taker, HandedOut PageOut))
                            (before `andThen` (taker, HandedOut TakenOver))
                            !! out
                    asked = logged `andThen` (taker, HandedOut PageRefused)
                    page number refused =
                        Just PageDue {takenAt = nextSeq before, number, refused}
                    n = fromIntegral out + 1
                due taker logged === page n False
                due taker asked === page n True
                due taker (asked `andThen` (taker, HandedOut PageOut)) === page (n + 1) False
                due taker (asked `andThen` (taker, HandedOut LastPageOut)) === Nothing

pagesLeft :: Takeover -> Bool
pagesLeft = \case
    NotTaken _ -> False
    PagesDue _ _ -> True
    NothingDue -> False

-- | What two sessions and callers with none logged of handovers, takings and pages, among other lines.
genLog :: Gen [Envelope]
genLog = linesOf <$> Gen.list (Range.linear 0 20) genLogged
  where
    genLogged =
        Gen.frequency
            [ (6, genPageLine)
            , (2, (,HandedOut TakenOver) <$> genSession)
            , (1, (,bound) <$> genSession)
            , (1, (,) <$> genSession <*> genHandover)
            , (1, (,noted "a note") <$> genSession)
            ]

genPageLine :: Gen (Maybe SessionId, Event)
genPageLine =
    (,)
        <$> genSession
        <*> Gen.element (map HandedOut [PageOut, PageRefused, LastPageOut])

genSession :: Gen (Maybe SessionId)
genSession = Gen.element [Nothing, Just predecessor, Just successorSession]

-- | A subagent's @state init@, its bind.
bound :: Event
bound = sessionBegun (ByInit (Just (AgentId "a1")))

linesOf :: [(Maybe SessionId, Event)] -> [Envelope]
linesOf = foldl andThen []

-- | The log with one more line, of this session.
andThen :: [Envelope] -> (Maybe SessionId, Event) -> [Envelope]
andThen logged (session, event) = logged <> [(line (nextSeq logged) event) {session}]

nextSeq :: [Envelope] -> Natural
nextSeq logged = fromIntegral (length logged) + 1
