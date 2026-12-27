-- | Upcasts of a kernel that renamed and retired a type, which this one never did.
module Run.Testlib.Payload.Fixtures (retiring) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Engine.Store.Upcast (Upcasts (..), shipped)

-- | @refusal@ reads as @refused@, and @legacy.note@ left the domain.
retiring :: Upcasts
retiring =
    shipped
        { aliases = Map.singleton "refusal" "refused"
        , retired = Set.singleton "legacy.note"
        }
