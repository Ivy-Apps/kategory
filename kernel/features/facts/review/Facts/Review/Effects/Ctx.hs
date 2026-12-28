{- | A branch's diff as the @ctx@ on PATH writes it, run in the directory
'Shared.Effects.FileSystem.inDirectory' scopes: the merge base of two commits to the second, read back from the
folder @ctx diff@ prints. A @ctx@ that fails, as on a commit the repo lacks,
or one too old to write the attributes file, throws 'CtxFailed': a review
never reads a diff it could not get.
-}
module Facts.Review.Effects.Ctx (
    Ctx (..),
    CtxDiff (..),
    CtxFailed (..),
    branchDiff,
) where

import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Effectful.Exception (Exception)
import Facts.Review.Logic.Gather (DiffFolder (..))
import Shared.Stored.StepArtifact (Branch (..), Sha)

data Ctx :: Effect where
    BranchDiff :: Branch -> Sha -> Ctx m CtxDiff

type instance DispatchOf Ctx = Dynamic

-- | The files of a @ctx diff@ folder a review gathers.
data CtxDiff = CtxDiff
    { folder :: DiffFolder
    , rules :: Text
    -- ^ The repo's rule files for the changed paths, one per line.
    , similar :: Text
    -- ^ Earlier commits on the changed paths, @<sha> <subject>@ per line.
    }
    deriving stock (Eq, Show)

{- | What @ctx@ printed on stderr when it failed, or why its folder is
unusable: a message and a fix line.
-}
newtype CtxFailed = CtxFailed Text
    deriving stock (Show)

instance Exception CtxFailed

{- | @ctx diff <base> <head>@: merge-base(base, head) .. head, committed
files only. The base is any ref git reads: a branch or a sha.
-}
branchDiff :: (Ctx :> es) => Branch -> Sha -> Eff es CtxDiff
branchDiff base = send . BranchDiff base
