-- | Reads what @state relay successor@ printed.
module Processes.Relay.View.Successor (readAsked, utf8Path) where

import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.Foldable (asum)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Processes.Relay.Data.Derived.Environment (utf8Text)
import Processes.Relay.Data.Derived.Successor (Asked (..), Successor (..))
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.StepArtifact (parseNonBlank)

{- | Given its exit code, its output and its errors. Its @resume with:@ line is
dropped: the user would read it while the next agent starts.
-}
readAsked :: Int -> ByteString -> ByteString -> Asked
readAsked code output errors = case code of
    0 -> maybe NoAnswer Goes (successorIn . Text.lines =<< utf8Text output)
    _ -> maybe NoAnswer Refuses (nonEmpty (mapMaybe parseNonBlank said))
  where
    said = Text.lines (decodeUtf8Lenient errors)

successorIn :: [Text] -> Maybe Successor
successorIn printed =
    Successor
        <$> (parseNonBlank =<< after "session name: ")
        <*> (absPath . Text.unpack =<< after "successor dir: ")
  where
    after key = asum (map (Text.stripPrefix key) printed)

-- | JSON would name another folder for one that is not strict UTF-8.
utf8Path :: ByteString -> Maybe AbsPath
utf8Path = utf8Text >=> absPath . Text.unpack
