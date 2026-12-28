{- | The door of the upgrader: how far a repository is from the engineering
standard, whether its ADRs hold, and what a public issue must not show.

The flow itself, "Flows.Upgrader.Logic.Flow", is not here: the upgrader's
commands read a repository, not a run, and may reach no flow.
-}
module Flows.Upgrader.Api (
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
    Span,
    UserName (..),
    Visibility,
    ghAnswer,
    parseDenyFile,
    parseRepoName,
    renderHit,
    repoCandidates,
    repoNameText,
    scrub,

    -- * Gitleaks
    gitleaksArgs,
    gitleaksSpans,
) where

import Flows.Upgrader.Logic.Adr (checkAdrs, renderProblem)
import Flows.Upgrader.Logic.Detect (detect, render, wantsContent)
import Flows.Upgrader.Logic.Detect.Item (adrDirs)
import Flows.Upgrader.Logic.Detect.Marker (
    RepoPath,
    Tree,
    repoPath,
    toFilePath,
    treeFrom,
 )
import Flows.Upgrader.Logic.Scrub (
    Context (..),
    DenyWord,
    HostName (..),
    RepoName,
    Scrubbed (..),
    Span,
    UserName (..),
    Visibility,
    ghAnswer,
    parseDenyFile,
    parseRepoName,
    renderHit,
    repoCandidates,
    repoNameText,
    scrub,
 )
import Flows.Upgrader.Logic.Scrub.Gitleaks (gitleaksArgs, gitleaksSpans)
