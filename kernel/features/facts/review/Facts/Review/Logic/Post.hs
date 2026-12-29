{- | The markers a post plan's parts carry. A part's marker is derived from its
place in the plan, never stored.
-}
module Facts.Review.Logic.Post (
    partMarkers,

    -- * For task owners: import these from their home, then drop them here
    Body,
    PartFile (..),
    PartInline (..),
    PostPart,
    PostPlan (..),
    bodyBytes,
    bodyLimit,
    bodyText,
    commentsPerReview,
    parseBody,
    partFileLevel,
    partInline,
    partSummary,
    postPart,
    prefixWithin,
    topUp,
    trimFileLevel,
    withLine,
) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty)
import Data.Traversable (mapAccumL)
import Facts.Review.Data.Derived.PostPlan (
    Body,
    PartFile (..),
    PartInline (..),
    PostPart,
    PostPlan (..),
    bodyBytes,
    bodyLimit,
    bodyText,
    commentsPerReview,
    parseBody,
    partFileLevel,
    partInline,
    partSummary,
    postPart,
    prefixWithin,
    topUp,
    trimFileLevel,
    withLine,
 )
import Facts.Review.Data.Stored.Finding (
    Marker (..),
    PartComments (..),
    parseMarker,
    partIndices,
 )

{- | Each part with its marker: part @i@ of @n@, by its place in the plan,
with how many distinct findings of the plan's round its comments' markers
name that no earlier part names. So the parts' counts sum to the plan's
distinct finding markers, which the ledger's 'posted' check counts: two
comments of one finding, in one part or in two, count once.
-}
partMarkers :: PostPlan -> NonEmpty (Marker, PostPart)
partMarkers plan = snd (mapAccumL marked [] (partIndices plan.parts))
  where
    marked seen (index, part) =
        let new = filter (`notElem` seen) (nubOrd (findings part))
         in ( seen <> new
            ,
                ( PartMarker
                    plan.headSha
                    plan.round
                    plan.progress
                    index
                    (Counted (genericLength new))
                , part
                )
            )
    findings part =
        [ fid
        | comment <- map (.body) (partInline part) <> map (.body) (partFileLevel part)
        , Just (FindingMarker fid posted _) <- [parseMarker (bodyText comment)]
        , posted == plan.round
        ]
