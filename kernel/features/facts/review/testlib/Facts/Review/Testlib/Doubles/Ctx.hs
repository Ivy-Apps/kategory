{- | @ctx@ as scripted: the folder it writes for each base and head. A pair
not scripted fails as ctx does on a ref the repo lacks.
-}
module Facts.Review.Testlib.Doubles.Ctx (runCtxScripted) where

import Effectful (Eff)
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Exception (throwIO)
import Facts.Review.Effects.Ctx (Ctx (..), CtxDiff, CtxFailed (..))
import Shared.Stored.StepArtifact (Branch, Sha, shaText)

runCtxScripted :: [((Branch, Sha), CtxDiff)] -> Eff (Ctx : es) a -> Eff es a
runCtxScripted folders = interpret $ \_ -> \case
    BranchDiff base head' -> case lookup (base, head') folders of
        Just folder -> pure folder
        Nothing ->
            throwIO
                ( CtxFailed
                    ( "ctx diff: unknown ref '"
                        <> shaText head'
                        <> "' - not a commit in this repo\n"
                    )
                )
