{- | The pages a takeover prints, each with the lines around it, and the room
those lines take.
-}
module Processes.Handover.View.Takeover (
    Around (..),
    takeoverPages,
    pageNumbered,
    handoutOf,
    initText,
    nextText,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Processes.Handover.Data.Stored.Handout (Handout (..))
import Processes.Handover.View.Page (
    Bytes (..),
    Page,
    PageNo (..),
    Place (..),
    pageAt,
    pageText,
    pages,
    placeOf,
    widest,
 )
import Processes.Handover.View.Section (Section)
import Shared.Show (utf8Bytes)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.Words (tshow)

-- | What a takeover's lines around a page name.
data Around = Around
    { run :: RunId
    , binding :: Text
    -- ^ The line a hook binds the caller by.
    , command :: Text
    -- ^ The shell line that prints the next page, or the real next step after the last one.
    }

{- | The packet's sections cut into a takeover's pages. Every page keeps room
for the widest lines page 1 has around it, as @state next@ cuts again on its
own and must get the same cut. So give it what the log says at the
@taken_over@ line: a worktree moved since moves no cut.
-}
takeoverPages :: Around -> NonEmpty Section -> NonEmpty Page
takeoverPages around = pages (Bytes (utf8Bytes (Text.unlines widestLines)))
  where
    -- No notes dir holds as many files as the widest page number.
    widestLines = opening around widest.no <> closing around

{- | The page of this number, or the last one when the pages are fewer: another
binary may have cut more.
-}
pageNumbered :: Natural -> NonEmpty Page -> Page
pageNumbered number cut = fromMaybe (NonEmpty.last cut) (pageAt (PageNo number) cut)

-- | What to log once this page is printed.
handoutOf :: Page -> Handout
handoutOf page = case placeOf page of
    Only -> LastPageOut
    Before _ -> PageOut
    Last -> LastPageOut

{- | Page 1 as @state init@ prints it, given how many files it restored. The
binding stands near both ends, so a @head@ or a @tail@ of the output still
binds.
-}
initText :: Around -> Natural -> Page -> Text
initText around restored page =
    Text.unlines (opening around restored) <> pageText (closing around) page

-- | A page as @state next@ prints it, over this command.
nextText :: Text -> Page -> Text
nextText command = pageText [command]

opening :: Around -> Natural -> [Text]
opening around restored =
    ["resumed " <> runIdText around.run, around.binding]
        <> ["restored " <> tshow restored <> " files" | restored > 0]

closing :: Around -> [Text]
closing around = [around.binding, around.command]
