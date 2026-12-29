{- | The block of a pull request's body that lists what a run and every run
below it decided without the user (@state report decisions --pr@). Pure: the
rows and the tree's places come in, Markdown goes out (CommonMark 0.31.2 with
GitHub's extensions).

A PR may be public, so the block counts a line it may not show and never
prints its words. A line it is unsure of is one it may not show.
-}
module App.Decisions (
    Decided (..),
    Said (..),
    block,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, (<=<))
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Either (partitionEithers)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Review.Api (bodyBytes, bodyLimit, collapsed, decisionText)
import Shared.Show (counted)
import Shared.Stored.Id (RunId, parseRunId, runIdText)
import Shared.Stored.StepArtifact (Repo, oneRepo, sameRepo)
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Shared.Stored.Words (tshow)

{- | One line of the list: the runs its words come from, its weight and its
words. They come from the run that logged it and, when it settles a question,
from every run that asked that. Nothing is a run the log does not name.
-}
data Decided = Decided {from :: NonEmpty (Maybe RunId), weight :: Weight, said :: Said}
    deriving stock (Eq, Show)

-- | The words of a line, or that no PR may show them.
data Said = Withheld | Words Verbatim
    deriving stock (Eq, Show)

{- | A row as the store's read-back spells it, each flag a JSON @true@ or
@false@, never SQLite's 0 or 1:

> {"from": ["71b3890b"], "important": true, "withheld": false, "words": "Kept SQLite"}
> {"from": ["71b3890b", "8c02d1aa"], "important": false, "withheld": true}
> {"from": [null, "71b3890b"], "important": false, "withheld": false, "words": "One table"}

@words@ is needed only where @withheld@ is false, and never read where it is
true: the read-back leaves it out or sends null.
-}
instance FromJSON Decided where
    parseJSON = withObject "decision" $ \row -> do
        from <-
            maybe (fail "from holds a text that is no run id") pure
                . traverse (traverse parseRunId)
                =<< row .: "from"
        important <- row .: "important"
        withheld <- row .: "withheld"
        said <-
            if withheld
                then pure Withheld
                else
                    maybe (fail "words are blank") (pure . Words) . parseVerbatim =<< row .: "words"
        pure Decided {from, weight = if important then Important else Routine, said}

{- | The block for the PR of this run, between two markers that hold its id, so
the next print can replace it. @places@ holds every place a run of its tree
ever worked at: its repo, or none. The rows are the tree's, in the order the
report lists them.

It shows a line's words only when each run they come from is known to work in
this run's repo ('knownRepos'), which a run the log does not name never is.

Past 'budget' it drops every routine line, and never an important one, even
when those alone pass it.
-}
block :: RunId -> Map RunId (NonEmpty (Maybe Repo)) -> [Decided] -> Text
block root places rows
    | null routine || bodyBytes whole <= budget = whole
    | otherwise = holding (important <> hidden <> [moreLine (length routine)])
  where
    whole = holding (important <> routine <> hidden)
    holding = marked root . listed (length rows)
    (important, routine) = partitionEithers shown
    shown =
        [ line row.weight words'
        | row <- rows
        , all ofRootRepo row.from
        , Words words' <- [row.said]
        ]
    hidden = [hiddenLine n | let n = length rows - length shown, n > 0]
    ofRootRepo run = or (sameRepo <$> Map.lookup root repos <*> (run >>= (`Map.lookup` repos)))
    repos = knownRepos root places

-- | Half of what a GitHub body may hold: the rest is the PR's own text.
budget :: Int
budget = bodyLimit `div` 2

{- | The repo of each run all of whose places are in one. A place that names
none leaves its run out, as nobody can tell whose words it holds. Only the
block's own run may take the one repo its tree names there: the PR is its own.
-}
knownRepos :: RunId -> Map RunId (NonEmpty (Maybe Repo)) -> Map RunId Repo
knownRepos root places = Map.mapMaybeWithKey repoOf places
  where
    repoOf run = oneRepo . toList <=< traverse (<|> (guard (run == root) *> sole))
    sole = oneRepo (foldMap (catMaybes . toList) places)

-- | An important line on the left, a routine one on the right.
line :: Weight -> Verbatim -> Either Text Text
line weight words' = case weight of
    Important -> Left ("- **IMPORTANT: " <> decisionText words' <> "**")
    Routine -> Right ("- Decided: " <> decisionText words')

hiddenLine :: Int -> Text
hiddenLine n =
    "- "
        <> counted
            n
            "decision is not shown here, as it concerns"
            "decisions are not shown here, as they concern"
        <> " security or another repository: see the run"

moreLine :: Int -> Text
moreLine n = "- " <> tshow n <> " more in the run"

-- | The lines collapsed under how many decisions there are, shown or not.
listed :: Int -> [Text] -> Text
listed total items =
    collapsed
        ("Decided without you (" <> tshow total <> ")")
        [if null items then "None logged." else Text.intercalate "\n" items]

{- | Each marker is alone on its line. A blank line parts it from the block, as
the HTML block a comment opens ends on the comment's own line (§4.6). The
comment names no flag: some readers end or refuse one at a @--@ inside.
-}
marked :: RunId -> Text -> Text
marked root body =
    Text.unlines
        [ "<!-- " <> name <> " start: printed by the kernel, an edit inside is lost -->"
        , ""
        , body
        , ""
        , "<!-- " <> name <> " end -->"
        ]
  where
    name = "decisions " <> runIdText root
