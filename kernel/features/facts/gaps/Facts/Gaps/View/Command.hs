-- | The command that moves a gap on, its arguments and help. App runs what it reads.
module Facts.Gaps.View.Command (
    GapEdit (..),
    gapInfo,
) where

import Data.Text (Text)
import Facts.Gaps.Data.Derived.State (GapChange (..))
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    GapMove (..),
    GapSource,
    gapSourceText,
 )
import Facts.Gaps.View.FixLines (gapSourceUsage)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Shared.Arguments (
    freeText,
    oneLine,
    parsedOr,
    sentence,
    sub,
    textArgument,
    textOption,
 )
import Shared.Console (Failure)
import Shared.Stored.Artifact (Uri, parseUri, uriRule)
import Shared.Stored.Fuel (choices, parseByName)
import Shared.Stored.Id (EventRef, parseEventRef)

{- | The gap logged at this line changes, in its own run: a fix proposed,
fixed, or not to be fixed; who owns its fix; or the gap it duplicates.
-}
data GapEdit = GapEdit EventRef GapChange

gapInfo :: ParserInfo (Either Failure GapEdit)
gapInfo =
    Optparse.info
        ( Optparse.hsubparser
            ( sub "proposed" "A gap's fix is proposed in a PR" (byPr Propose)
                <> sub "fixed" "A gap is fixed by a PR" (byPr (Close . Fixed))
                <> freeText
                    "wontfix"
                    "A gap is left as it is, saying why"
                    ( (\raw why -> moved <$> gapAt raw <*> (Close . WontFix <$> oneLine why))
                        <$> textArgument "<run:seq>"
                        <*> sentence "<reason>"
                    )
                <> sub
                    "source"
                    "Who owns a gap's fix: the newest source wins"
                    ( (\raw source -> GapEdit <$> gapAt raw <*> (Sources <$> gapSourceOf source))
                        <$> textArgument "<run:seq>"
                        <*> textArgument gapSourceUsage
                    )
                <> sub
                    "same"
                    "A gap duplicates another, maybe of another run: that gap's fix is its fix"
                    ( (\dup root -> GapEdit <$> gapAt dup <*> (SameAs <$> gapAt root))
                        <$> textArgument "<run:seq>"
                        <*> textArgument "<root run:seq>"
                    )
            )
        )
        ( Optparse.progDesc
            "Move a gap on: a fix proposed, fixed, or won't fix; name who owns its fix; or link it to the gap it duplicates"
        )

moved :: EventRef -> GapMove -> GapEdit
moved ref move = GapEdit ref (Moves move)

byPr :: (Uri -> GapMove) -> Optparse.Parser (Either Failure GapEdit)
byPr move =
    (\raw pr -> moved <$> gapAt raw <*> (move <$> prUri pr))
        <$> textArgument "<run:seq>"
        <*> textOption "pr" "<url>" "the PR"

gapAt :: Text -> Either Failure EventRef
gapAt raw =
    parsedOr
        ("gap " <> raw)
        "a gap is named <run:seq>, as state resume prints it"
        (parseEventRef raw)

prUri :: Text -> Either Failure Uri
prUri raw = parsedOr ("--pr " <> raw) uriRule (parseUri raw)

gapSourceOf :: Text -> Either Failure GapSource
gapSourceOf raw =
    parsedOr
        ("gap source " <> raw)
        ("a gap's source is one of " <> choices gapSourceText)
        (parseByName gapSourceText raw)
