-- | The sessions a harness runs right now, as its session program told.
module Processes.Chief.Logic.LiveSessions (
    tellOf,

    -- * For task owners: import these from their home, then drop them here
    Listing (..),
    LiveSessions (..),
    LiveSession (..),
    Activity (..),
) where

import Data.List (isPrefixOf)
import Processes.Chief.Data.Derived.LiveSessions (
    Activity (..),
    Listing (..),
    LiveSession (..),
    LiveSessions (..),
 )
import Shared.Stored.Artifact (AbsPath, absPathText)
import System.FilePath (splitDirectories)

{- | Whether these would show a session with this transcript if it ran: not one of
another setup or harness, whose transcript lies elsewhere, or that has none.
-}
tellOf :: LiveSessions -> Maybe AbsPath -> Bool
tellOf live = any (`isBelow` live.root)

{- | By their names alone: a path that reaches the directory through a symlink
is not below it here.
-}
isBelow :: AbsPath -> AbsPath -> Bool
isBelow path dir =
    ".." `notElem` parts && splitDirectories (absPathText dir) `isPrefixOf` parts
  where
    parts = splitDirectories (absPathText path)
