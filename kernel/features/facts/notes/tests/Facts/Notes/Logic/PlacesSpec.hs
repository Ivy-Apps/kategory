-- | Where lines stand after any legal log, and the line that gets past each refusal.
module Facts.Notes.Logic.PlacesSpec (spec) where

import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Facts.Notes.Api
import Facts.Notes.Testlib.NotesGen (
    genFact,
    genMessage,
    genNoteEvent,
    genRetier,
 )
import Hedgehog (Gen, cover, evalMaybe, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Options.Applicative qualified as Optparse
import Shared.Console (Failure (..))
import Shared.Stored.Artifact (FileKind (Plan))
import Shared.Stored.Tier (Tier (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = modifyMaxSuccess (const 400) . describe "the places of a run's lines" $ do
    it
        "rest: every line of it is taken, and nothing is left unsorted or without a tier"
        . hedgehog
        $ do
            notes <- forAll genKept
            let lines' = rest notes.memory
                after = foldl' (\state event -> evolve state 99 event) notes lines'
            cover 30 "something unsorted" (not (null lines'))
            [refusal | event <- lines', Left refusal <- [judged notes event]] === []
            unsorted after.memory === Map.empty
            Map.keys (tiers after.memory) === Map.keys after.memory.places

    it
        "bound: no legal event moves a message, the newest plan or a decision below what it may take"
        . hedgehog
        $ do
            notes <- forAll genKept
            n <- forAll genLine
            event <- forAll (Retiered n <$> genRetier genLine)
            let held =
                    [ (seq', tiersFor (movable [bound]))
                    | seq' <- Map.keys (tiers notes.memory)
                    , Just bound <- [boundAt notes seq']
                    , Just tier <- [tierAt notes.memory seq']
                    , tier `elem` tiersFor (movable [bound])
                    ]
                after = either (const notes) (const (evolve notes 99 event)) (judged notes event)
            cover 8 "a bound line" (not (null held))
            [ seq'
              | (seq', allowed) <- held
              , maybe True (`notElem` allowed) (tierAt after.memory seq')
              ]
                === []

    it
        "way past: the line a refusal prints is taken, and then the merge where it says so"
        . hedgehog
        $ do
            notes <- forAll genKept
            n <- forAll genLine
            event <- forAll (Retiered n <$> genRetier genLine)
            let refusal = either Just (const Nothing) (judged notes event)
                printed = case refusal of
                    Just (MergeRefused line target why) -> Just (mergeRefused line target why)
                    Just (TierRefused line bounds tier) -> Just (tierRefused line bounds tier)
                    _ -> Nothing
            cover 5 "a merge refused" (or [True | Just MergeRefused {} <- [refusal]])
            cover 3 "a tier refused" (or [True | Just TierRefused {} <- [refusal]])
            for_ printed $ \failure -> for_ failure.fixes $ \fix -> do
                way <- evalMaybe (typed fix)
                judged notes way === Right ()
                if "then merge again" `Text.isInfixOf` fix
                    then judged (evolve notes 99 way) event === Right ()
                    else pure ()

    it "links: a message follows its answer, and ranking it unlinks it" . hedgehog $ do
        message <- forAll genMessage
        let asked = decided 2 (evolve none 1 (UserMessage message)).memory
            at events =
                tierAt
                    ( linked
                        (Map.singleton 1 2)
                        (foldl' (`evolve` 9) none {memory = asked} events).memory
                    )
                    1
            ranked n tier = Retiered n (Ranked tier BySorting)
        map at [[], [ranked 2 Useful], [ranked 2 Useful, ranked 1 Archive]]
            === [Just Core, Just Useful, Just Archive]

    it "binds the newest plan, and no older one" $
        map
            ( itemBound
                began
                none.memory {items = Map.fromList [(1, File Plan), (2, File Plan)]}
            )
            [1, 2]
            `shouldBe` [Nothing, Just NewestPlan]

none :: Notes
none = Notes (Memory Map.empty Map.empty Map.empty) Map.empty Map.empty

began :: UTCTime
began = UTCTime (fromGregorian 2026 1 1) 0

-- | What one line of its own is held by, each instruction as a rule.
boundAt :: Notes -> Natural -> Maybe Bound
boundAt notes n
    | Map.member n notes.instructions = Just Rule
    | otherwise = itemBound began notes.memory n

judged :: Notes -> NoteEvent -> Either Refusal ()
judged notes = decide movableAt notes
  where
    movableAt n
        | Map.member n notes.instructions || Map.member n notes.memory.items =
            Just (movable (mapMaybe (boundAt notes) (n : standingUnder notes.memory n)))
        | otherwise = Nothing

-- | The event a printed @state retier@ logs.
typed :: Text.Text -> Maybe NoteEvent
typed fix = case Text.words (fst (Text.breakOn "#" fix)) of
    "state" : "retier" : args ->
        either (const Nothing) Just
            =<< Optparse.getParseResult
                ( Optparse.execParserPure
                    Optparse.defaultPrefs
                    (retierInfo args)
                    (map Text.unpack args)
                )
    _ -> Nothing

-- | The notes after a log, each event it refuses left out.
genKept :: Gen Notes
genKept = do
    events <-
        Gen.list (Range.linear 4 24) $
            Gen.frequency
                [ (3, UserMessage <$> (genMessage >>= near))
                , (2, FactLogged <$> genFact)
                , (2, genNoteEvent)
                , (6, Retiered <$> genLine <*> genRetier genLine)
                ]
    pure (foldl' taking none (zip [1 ..] events))
  where
    taking notes (n, event) = either (const notes) (const (evolve notes n event)) (judged notes event)
    near message = do
        late <- Gen.bool
        pure message {sent = addUTCTime (if late then 60 else -60) began}

genLine :: Gen Natural
genLine = Gen.integral (Range.linear 1 12)
