{- | The block of a pull request's body that lists what a run and every run
below it decided without the user (@state report decisions --pr@). Pure: the
rows and the tree's repos come in, Markdown goes out (CommonMark 0.31.2 with
GitHub's extensions).

A PR may be public, so the block counts a line it may not show and never
prints its words.
-}
module App.Decisions (
    Decided (..),
    Said (..),
    block,
) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Review.Api (bodyBytes, bodyLimit, collapsed, decisionText)
import Shared.Stored.Id (RunId, parseRunId, runIdText)
import Shared.Stored.StepArtifact (Repo, repoKey, sameRepo)
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Shared.Stored.Words (tshow)

-- | One line of the list: the run it is of, its weight and its words.
data Decided = Decided {run :: RunId, weight :: Weight, said :: Said}
    deriving stock (Eq, Show)

-- | The words of a line, or that no PR may show them.
data Said = Withheld | Words Verbatim
    deriving stock (Eq, Show)

{- | A row as the store's read-back spells it, each flag a JSON @true@ or
@false@, never SQLite's 0 or 1:

> {"runId": "71b3890b", "important": true, "withheld": false, "words": "Kept SQLite"}
> {"runId": "71b3890b", "important": false, "withheld": true}

@words@ is needed only where @withheld@ is false, and never read where it is
true: the read-back leaves it out or sends null.
-}
instance FromJSON Decided where
    parseJSON = withObject "decision" $ \row -> do
        run <- maybe (fail "runId is no run id") pure . parseRunId =<< row .: "runId"
        important <- row .: "important"
        withheld <- row .: "withheld"
        said <-
            if withheld
                then pure Withheld
                else
                    maybe (fail "words are blank") (pure . Words) . parseVerbatim =<< row .: "words"
        pure Decided {run, weight = if important then Important else Routine, said}

{- | The block for the PR of this run, between two markers that hold its id, so
the next print can replace it. @repos@ holds the repo of each run of its tree
that names one, and of no other run. The rows are the tree's, in the order the
report lists them.

Past 'budget' it drops every routine line, and never an important one, even
when those alone pass it.
-}
block :: RunId -> Map RunId Repo -> [Decided] -> Text
block root repos rows
    | null routine || bodyBytes whole <= budget = whole
    | otherwise = holding (important <> hidden <> [moreLine (length routine)])
  where
    whole = holding (important <> routine <> hidden)
    holding = marked root . listed (length rows)
    (important, routine) = partitionEithers shown
    shown =
        [ line row.weight words'
        | row <- rows
        , Words words' <- [row.said]
        , ofRootRepo row.run
        ]
    hidden = [hiddenLine n | let n = length rows - length shown, n > 0]
    ofRootRepo = inSameRepo repos root

-- | Half of what a GitHub body may hold: the rest is the PR's own text.
budget :: Int
budget = bodyLimit `div` 2

{- | Whether two runs of the tree are known to work in one repo. A run that
names none takes the one its tree works in. In a tree of several it has none,
as nobody can tell whose words it holds.
-}
inSameRepo :: Map RunId Repo -> RunId -> RunId -> Bool
inSameRepo repos one other = or (sameRepo <$> repoOf one <*> repoOf other)
  where
    repoOf run = Map.lookup run repos <|> sole
    sole = case nubOrdOn repoKey (Map.elems repos) of
        [repo] -> Just repo
        _ -> Nothing

-- | An important line on the left, a routine one on the right.
line :: Weight -> Verbatim -> Either Text Text
line weight words' = case weight of
    Important -> Left ("- **IMPORTANT: " <> decisionText words' <> "**")
    Routine -> Right ("- Decided: " <> decisionText words')

hiddenLine :: Int -> Text
hiddenLine n =
    "- "
        <> (if n == 1 then "1 decision is not shown here, as it concerns" else many)
        <> " security or another repository: see the run"
  where
    many = tshow n <> " decisions are not shown here, as they concern"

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
