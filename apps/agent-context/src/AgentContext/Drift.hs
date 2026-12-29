{- | How a client's committed records differ from the ones built now. Each side
has a file per flavor, @\<flavor\>.lock@.
-}
module AgentContext.Drift (
    Match (..),
    match,
    driftText,
) where

import AgentContext.Lock (Lock)
import AgentContext.Report (render, report)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

-- | Which sides have a file of one name.
data Match both
    = InBoth both
    | OnlyCommitted
    | OnlyBuilt
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

-- | The committed files with the built ones, each by its name.
match ::
    Map FilePath committed ->
    Map FilePath built ->
    Map FilePath (Match (committed, built))
match =
    Map.mergeWithKey
        (\_ committed built -> Just (InBoth (committed, built)))
        (OnlyCommitted <$)
        (OnlyBuilt <$)

{- | What is wrong with a file, for a person, in the name of the check that asks.
Nothing for a committed record that equals the built one.
-}
driftText :: Text -> FilePath -> Match (Lock, Lock) -> Maybe Text
driftText check path = \case
    InBoth (committed, built) -> changed . render <$> nonEmpty (report committed built)
    OnlyCommitted -> Just (say ("records/" <> file <> " is the record of no captured flavor."))
    OnlyBuilt -> Just (say (flavor <> " is captured, but has no records/" <> file <> "."))
  where
    changed shown =
        shown
            <> say ("the record of " <> flavor <> " changed, as the report above says.")
    say what = check <> ": " <> what
    flavor = fromMaybe file (Text.stripSuffix ".lock" file)
    file = Text.pack path
