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

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Either (partitionEithers)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Review.Api (bodyBytes, bodyLimit, collapsed, decisionText)
import Shared.Show (counted)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (Repo, oneRepo)
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Shared.Stored.Words (tshow)

-- | One line of the list.
data Decided = Decided {weight :: Weight, said :: Said}
    deriving stock (Eq, Show)

-- | The words of a line, or that no PR may show them.
data Said = Withheld | Words Verbatim
    deriving stock (Eq, Show)

{- | A row as the store's read-back spells it, each flag a JSON @true@ or
@false@, never SQLite's 0 or 1:

> {"important": true, "withheld": false, "words": "Kept SQLite"}
> {"important": false, "withheld": true}

@words@ is needed only where @withheld@ is false, and never read where it is
true: the read-back leaves it out or sends null.
-}
instance FromJSON Decided where
    parseJSON = withObject "decision" $ \row -> do
        important <- row .: "important"
        withheld <- row .: "withheld"
        said <-
            if withheld
                then pure Withheld
                else
                    maybe (fail "words are blank") (pure . Words) . parseVerbatim =<< row .: "words"
        pure Decided {weight = if important then Important else Routine, said}

{- | The block for the PR of this run, between two markers that hold its id, so
the next print can replace it. @places@ holds every place any run of its tree
ever worked at: its repo, or none. The rows are the tree's, in the order the
report lists them.

It shows words only when all the places are in one repo: any line may hold the
words of any run of the tree.

Past 'budget' it drops every routine line, and never an important one, even
when those alone pass it.
-}
block :: RunId -> [Maybe Repo] -> [Decided] -> Text
block root places rows
    | null routine || bodyBytes whole <= budget = whole
    | otherwise = holding (important <> hidden <> [moreLine (length routine)])
  where
    whole = holding (important <> routine <> hidden)
    holding = marked root . listed (length rows)
    (important, routine) = partitionEithers shown
    shown =
        [ line row.weight words'
        | isJust (oneRepo =<< sequenceA places)
        , row <- rows
        , Words words' <- [row.said]
        ]
    hidden = [hiddenLine root n | let n = length rows - length shown, n > 0]

-- | Half of what a GitHub body may hold: the rest is the PR's own text.
budget :: Int
budget = bodyLimit `div` 2

-- | An important line on the left, a routine one on the right.
line :: Weight -> Verbatim -> Either Text Text
line weight words' = case weight of
    Important -> Left ("- **IMPORTANT: " <> decisionText words' <> "**")
    Routine -> Right ("- Decided: " <> decisionText words')

hiddenLine :: RunId -> Int -> Text
hiddenLine root n =
    "- "
        <> counted
            n
            "decision is not shown here, as it may concern"
            "decisions are not shown here, as they may concern"
        <> " security or another repository: `state report decisions --run "
        <> runIdText root
        <> "`"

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
