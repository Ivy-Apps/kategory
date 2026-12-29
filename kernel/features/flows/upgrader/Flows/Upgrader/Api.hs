{- | The door of the upgrader: the flow its lead follows, how far a repository
is from the engineering standard, whether its ADRs hold, and what a public
issue must not show.
-}
module Flows.Upgrader.Api (
    -- * Flow
    UpgraderS,
    upgrader,

    -- * Adr
    checkAdrs,
    renderProblem,

    -- * Detect
    detect,
    render,
    wantsContent,

    -- * Item
    adrDirs,

    -- * Marker
    RepoPath,
    Tree,
    repoPath,
    toFilePath,
    treeFrom,

    -- * Scrub
    Context (..),
    DenyWord,
    HostName (..),
    RepoName,
    Scrubbed (..),
    Span (..),
    UserName (..),
    Visibility (..),
    parseDenyFile,
    parseRepoName,
    renderHit,
    repoCandidates,
    repoNameText,
    scrub,
) where

import Flows.Upgrader.Logic.Adr (checkAdrs)
import Flows.Upgrader.Logic.Detect (detect, wantsContent)
import Flows.Upgrader.Logic.Detect.Item (adrDirs)
import Flows.Upgrader.Logic.Detect.Marker (
    RepoPath,
    Tree,
    repoPath,
    toFilePath,
    treeFrom,
 )
import Flows.Upgrader.Logic.Flow (UpgraderS, upgrader)
import Flows.Upgrader.Logic.Scrub (
    Context (..),
    DenyWord,
    HostName (..),
    RepoName,
    Scrubbed (..),
    Span (..),
    UserName (..),
    Visibility (..),
    parseDenyFile,
    parseRepoName,
    repoCandidates,
    repoNameText,
    scrub,
 )
import Flows.Upgrader.View.Adr (renderProblem)
import Flows.Upgrader.View.Detect (render)
import Flows.Upgrader.View.Scrub (renderHit)
