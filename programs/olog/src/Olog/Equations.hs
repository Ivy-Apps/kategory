{- | The LaTeX below an olog's picture, the file @equations.tex@: the legend,
the equations and the laws.

d2 draws it inside a @|||@ block string, where @|||@ would end the block and
the rest would be live D2, which can inline a local file into the SVG. A
backtick or a @$@ would end or fill the JavaScript string d2 hands to
MathJax. So 'parseEquations' refuses what "Olog.D2" refuses.
-}
module Olog.Equations (Equations, parseEquations, equationsText) where

import Control.Monad (zipWithM_)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as Text
import Olog.D2 (Refusal (..), refuseOpener)

-- | Only 'parseEquations' makes one, so it cannot leave its block string.
newtype Equations = Equations Text
    deriving stock (Eq, Show)

equationsText :: Equations -> Text
equationsText (Equations text) = text

parseEquations :: Text -> Either Refusal Equations
parseEquations source =
    Equations source <$ zipWithM_ refuseAt [1 ..] (Text.lines source)
  where
    refuseAt number line = first (hint line) (refuseOpener number line)
    hint line Refusal {line = number, message}
        | Text.any (== '|') line =
            Refusal number (message <> ". For | write \\lvert x \\rvert or \\mid")
        | otherwise = Refusal number message
