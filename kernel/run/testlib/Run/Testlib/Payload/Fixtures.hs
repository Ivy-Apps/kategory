-- | Upcasts of kernels that renamed, retired or dropped what this one never did.
module Run.Testlib.Payload.Fixtures (retiring, dropping, droppingFirst) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Store.Upcast (
    DropReason (..),
    Upcaster (..),
    Upcasts (..),
    shipped,
 )

-- | @refusal@ reads as @refused@, and @legacy.note@ left the domain.
retiring :: Upcasts
retiring =
    shipped
        { aliases = Map.singleton "refusal" "refused"
        , retired = Set.singleton "legacy.note"
        }

-- | Version 1 of @no_such_event@, a type no kernel reads, is dropped.
dropping :: Upcasts
dropping = droppingFirst "no_such_event"

-- | Version 1 of this type is dropped, and is its only step.
droppingFirst :: Text -> Upcasts
droppingFirst name =
    shipped
        { upcasters =
            Map.insert
                name
                [Dropped (DropReason "its shape held no owner")]
                shipped.upcasters
        }
