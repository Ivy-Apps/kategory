-- | What happened to the worker of a reviewer.
module Facts.Review.Data.Stored.ReviewerMove (
    ReviewerMove (..),
) where

import Data.Text (Text)
import Engine.Run.Stored.Span (Told (..))

{- | What happened to a reviewer's worker: no version, as a reviewer's
brief never changes.
-}
data ReviewerMove
    = -- | A worker was sent to the reviewer.
      ReviewerSent
    | {- | The reviewer's worker handed back, as its line 1 told or as the
      kernel rejected it, and the whole text as given. The text is absent
      only on events logged before the kernel kept it.
      -}
      ReviewerHandedBack Told (Maybe Text)
    | {- | The kernel stopped waiting on the reviewer's resumed worker: its
      later hand-back moves nothing.
      -}
      ReviewerStopped
    deriving stock (Eq, Show)
