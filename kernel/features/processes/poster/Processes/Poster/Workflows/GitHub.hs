{- | For task owners: "Processes.Poster.View.GitHub" under its old name. Import
these from "Processes.Poster.Api", then drop this module.
-}
module Processes.Poster.Workflows.GitHub (
    Write (..),
    request,
    reviewsPath,
    commentsPath,
    Listing (..),
    decodePosted,
) where

import Processes.Poster.View.GitHub (
    Listing (..),
    Write (..),
    commentsPath,
    decodePosted,
    request,
    reviewsPath,
 )
