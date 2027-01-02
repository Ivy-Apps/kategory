-- | What the system's own programs say of this computer.
module Processes.Factory.View.Machine (
    freeText,
    onBattery,
    batteryText,
    updatesItself,
    updatesText,
) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Numeric.Natural (Natural)
import Processes.Factory.View.Report (statusRow)
import Shared.Stored.Words (tshow)
import Text.Read (readMaybe)

-- | From the answer of @df -Pk@ about one folder.
freeText :: ByteString -> Text
freeText =
    statusRow "free disk space" . maybe "unknown" gigabytes . freeKibibytes
  where
    gigabytes free = tshow (free * 1024 `div` 1000000000) <> " GB"

{- | POSIX fixes the order of the columns. The first and the last may hold spaces,
so the free space is found as the one before the percentage.
-}
freeKibibytes :: ByteString -> Maybe Natural
freeKibibytes answer = case drop 1 (Text.lines (decodeUtf8Lenient answer)) of
    line : _
        | (before, _ : _) <- break ("%" `Text.isSuffixOf`) (Text.words line)
        , free : _ <- reverse before ->
            readMaybe (Text.unpack free)
    _ -> Nothing

-- | From the answer of macOS's @pmset -g batt@.
onBattery :: ByteString -> Bool
onBattery = Text.isInfixOf "drawing from 'Battery Power'" . decodeUtf8Lenient

batteryText :: Text
batteryText =
    "warning: this computer runs on its battery. All servers end once it is empty. Plug it in."

-- | From macOS's setting @AutomaticallyInstallMacOSUpdates@.
updatesItself :: ByteString -> Bool
updatesItself = (== "1") . Text.strip . decodeUtf8Lenient

updatesText :: Text
updatesText =
    "warning: macOS installs its updates by itself. It may restart this computer, which ends all servers. Turn that off in System Settings, General, Software Update."
