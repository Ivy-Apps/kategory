{- | The lines @state record gap@ prints for each open gap the new one may
repeat, as the unit and E2E suites both read them.
-}
module State.Cli.SimilarGaps (similarIn, alike) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | The lines @record gap@ prints for each open gap the new one may repeat.
similarIn :: [Text] -> [Text]
similarIn =
    filter
        (\line -> any (`Text.isPrefixOf` line) ["similar: ", "fix: state gap same "])

-- | The lines for these open gaps, each its run:seq, score and text, as the new gap's roots.
alike :: Text -> [(Text, Text, Text)] -> [Text]
alike new =
    concatMap
        ( \(root, score, text) ->
            [ "similar: " <> root <> " " <> score <> " " <> text
            , "fix: state gap same " <> new <> " " <> root
            ]
        )
