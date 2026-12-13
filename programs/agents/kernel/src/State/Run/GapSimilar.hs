{- | Which open gaps a new gap may repeat: @state record gap@ lists them, so
the lead can link a clear duplicate with @state gap same@. Pure: the caller
reads the open gaps and passes them in.

Two gaps are alike by the Jaccard index of their word sets. A word set is the
text case-folded, split on every character that is not a letter or a digit,
less 'stopwords'.
-}
module State.Run.GapSimilar (
    OpenRoot (..),
    Scored (..),
    similar,
) where

import Data.Char (isAlphaNum)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import State.Run.Gap (GapSource (..), GapText, gapTextText)
import State.Run.Id (EventRef (..))
import State.Step.Artifact (Repo (..))

{- | An open gap a new one may repeat. Every open gap is a root: a linked gap
is not open.
-}
data OpenRoot = OpenRoot
    { ref :: EventRef
    , source :: GapSource
    , repo :: Maybe Repo
    -- ^ Its run's repository, when the run named one.
    , text :: GapText
    }
    deriving stock (Eq, Show)

-- | An open gap alike enough, with its Jaccard index, in (1/5, 1].
data Scored = Scored {root :: OpenRoot, score :: Rational}
    deriving stock (Eq, Show)

{- | The at most 3 open gaps most alike a new gap's text, best first, ties by
@run:seq@. Only gaps of the same source count, and for 'Code' and 'Setup'
only those of the same repository: another project's code is not this one's.
A gap whose run named no repository matches no code or setup gap.
-}
similar :: GapText -> GapSource -> Maybe Repo -> [OpenRoot] -> [Scored]
similar text source repo =
    take 3
        . sortOn
            (\scored -> (Down scored.score, scored.root.ref.run, scored.root.ref.seq))
        . filter (\scored -> scored.score > 1 / 5)
        . map (\root -> Scored root (jaccard new (wordSet root.text)))
        . filter (sameOwner source repo)
  where
    new = wordSet text

sameOwner :: GapSource -> Maybe Repo -> OpenRoot -> Bool
sameOwner source repo root =
    root.source == source && case source of
        Harness -> True
        Code -> sameRepo
        Setup -> sameRepo
  where
    sameRepo = case (repo, root.repo) of
        (Just ours, Just theirs) -> folded ours == folded theirs
        _ -> False
    -- GitHub names are case-insensitive.
    folded given = (Text.toCaseFold given.owner, Text.toCaseFold given.name)

-- | |A ∩ B| / |A ∪ B|; two empty sets score 0, so a text of stopwords alone matches nothing.
jaccard :: Set Text -> Set Text -> Rational
jaccard left right = case Set.size (Set.union left right) of
    0 -> 0
    whole -> fromIntegral (Set.size (Set.intersection left right)) / fromIntegral whole

wordSet :: GapText -> Set Text
wordSet =
    Set.filter (`Set.notMember` stopwords)
        . Set.fromList
        . filter (not . Text.null)
        . Text.split (not . isAlphaNum)
        . Text.toCaseFold
        . gapTextText

{- | Words too common to tell two gaps apart. Home-grown: no standard stopword
list applies to gap texts. English function words, plus the harness words
nearly every gap uses.
-}
stopwords :: Set Text
stopwords =
    Set.fromList . Text.words $
        "a about after all an and any are as at be been before but by can could \
        \did do does each for from had has have how if in into is it its no not \
        \of on one or so than that the then there this to too was were what when \
        \which who why will with would \
        \agent agents claude flow gap gaps harness lead run runs state step steps \
        \subagent worker"
