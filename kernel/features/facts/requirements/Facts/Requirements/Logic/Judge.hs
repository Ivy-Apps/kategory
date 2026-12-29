-- | What a review's verdicts judge: each live requirement at its version now.
module Facts.Requirements.Logic.Judge (
    verdictKey,
    totality,
    judgedAgainst,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Facts.Requirements.Data.Derived.Judged (Judged (..))
import Facts.Requirements.Data.Derived.State (
    Refusal,
    Requirements,
    Versioned (..),
    live,
    liveAt,
 )
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (Picks (..), VerdictKey (Keyed))

-- | What a verdict on the id judges: its live requirement at its version now.
verdictKey :: RequirementId -> Requirements -> Either Refusal VerdictKey
verdictKey rid requirements = Keyed rid . (.version) <$> liveAt rid requirements

{- | The live requirements, by id, that no verdict judges at their version
now: a pick is total when there is none. A verdict at an older version, or
a legacy one by text, judges none.
-}
totality :: Requirements -> Set VerdictKey -> [RequirementId]
totality requirements judged =
    [ rid
    | (rid, versioned) <- live requirements
    , Set.notMember (Keyed rid versioned.version) judged
    ]

{- | The judgement, when its verdicts judge every live requirement at its
version now; else the live ones they do not ('totality'). A verdict on a
dropped requirement, at an older version or by legacy text judges none.
-}
judgedAgainst :: Requirements -> Picks -> Either (NonEmpty RequirementId) Judged
judgedAgainst requirements picks =
    case NonEmpty.nonEmpty (totality requirements (Map.keysSet picks.verdicts)) of
        Just unjudged -> Left unjudged
        Nothing ->
            Right
                Judged
                    { rows = picks.rows
                    , verdicts =
                        Map.fromList
                            [ (rid, judgement)
                            | (rid, versioned) <- live requirements
                            , Just judgement <- [Map.lookup (Keyed rid versioned.version) picks.verdicts]
                            ]
                    }
