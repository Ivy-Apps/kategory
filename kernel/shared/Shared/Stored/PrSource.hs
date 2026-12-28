-- | The two texts a PR brings, as the log spells both a requirement's source and a gathered body.
module Shared.Stored.PrSource (prBodyName, linkedIssueName) where

import Data.Text (Text)

prBodyName :: Text
prBodyName = "pr_body"

linkedIssueName :: Text
linkedIssueName = "linked_issue"
