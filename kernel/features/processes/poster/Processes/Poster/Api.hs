{- | The door of the poster: its command line, the plan it may post,
GitHub's requests and lists for a review, and the limits of its tries and waits.

Left out: @post@ and its @Action@. They are the use case, which @app@ imports
from "Processes.Poster.Workflows.Step", as an Api never reaches a workflow.
-}
module Processes.Poster.Api (
    -- * Command
    PosterCommand (..),
    PostArgs (..),
    parsePoster,
    stoppedText,

    -- * Ledger
    PrNumber,
    Observed (..),
    capPlan,
    posted,

    -- * GitHub
    Listing (..),
    commentsPath,
    decodePosted,
    request,
    reviewsPath,

    -- * Wait
    maxServerWait,
    maxTries,
) where

import Processes.Poster.Logic.Ledger (
    Observed (..),
    PrNumber,
    capPlan,
    posted,
 )
import Processes.Poster.Logic.Wait (maxServerWait, maxTries)
import Processes.Poster.View.Command (
    PostArgs (..),
    PosterCommand (..),
    parsePoster,
    stoppedText,
 )
import Processes.Poster.View.GitHub (
    Listing (..),
    commentsPath,
    decodePosted,
    request,
    reviewsPath,
 )
