-- | The title of a successor's session, and the notes dir an engineer's title is read back from.
module Processes.Handover.Logic.Title (
    Title,
    parseTitle,
    titleRule,
    titleText,
    sessionTitle,
    engineerDir,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, defaultTimeLocale, formatTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Numeric.Natural (Natural)
import Shared.Stored.FlowName (FlowName (..), flowText)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (
    Branch,
    NonBlank,
    Repo (..),
    branchSlug,
    knownNonBlank,
    parseNonBlank,
 )
import Shared.Stored.Words (tshow)
import System.FilePath (takeFileName)

{- | A session's title: one line a launcher can pass on. A leading @-@ would
read as an option, and tmux drops a last @;@. Built by 'parseTitle' and
'sessionTitle' alone.
-}
newtype Title = Title NonBlank
    deriving stock (Eq, Show)

parseTitle :: Text -> Maybe Title
parseTitle raw = do
    guard (not ("-" `Text.isPrefixOf` raw || ";" `Text.isSuffixOf` raw))
    Title <$> parseNonBlank raw

-- | What 'parseTitle' accepts, as a refusal names it.
titleRule :: Text
titleRule = "a title is one line, not blank, with no - at its start and no ; at its end"

titleText :: Title -> NonBlank
titleText (Title text) = text

{- | The title of the session that takes a run on: @<slug> · restart N@, and
a 10x's date last. The slug is read from the notes dir's name, as the skills
name it: @<slug>-<yyyy-mm-dd>@ for a 10x (once @<yyyy-mm-dd>-<slug>@),
@<flow>-<owner>-<repo>-<slug>@ for every other flow. The owner there is often
not the repo's, so it is never matched, and a part that is absent is not
dropped. With no slug left, the run's id stands in. A slug's leading @-@
goes, and the restart or the date ends it, so it is a 'Title'.

Chief's (a fleet run) is @👑 Chief · restart N · Dec 24@, whatever its notes
dir and repo, so the user spots it at once. The date is the given day, the one
the successor starts on, which every other flow's title ignores.
-}
sessionTitle ::
    FlowName -> FilePath -> Maybe Text -> RunId -> Day -> Natural -> Title
sessionTitle flow notes repo run day restart =
    Title . knownNonBlank $
        Text.intercalate
            " · "
            ([named, "restart " <> tshow restart] <> maybeToList date)
  where
    (slug, date) = case flow of
        TenXFlow -> fmap tshow <$> datedSlug folder
        EngineerFlow -> (undated, Nothing)
        ArchitectFlow -> (undated, Nothing)
        UpgraderFlow -> (undated, Nothing)
        FleetFlow -> ("👑 Chief", Just monthDay)
        ReviewFlow -> (undated, Nothing)
        PrReviewFlow -> (undated, Nothing)
    -- As Jan 5, with no zero before the day.
    monthDay = Text.pack (formatTime defaultTimeLocale "%b %-d" day)
    folder = Text.pack (takeFileName notes)
    undated = case repo of
        Nothing -> afterFlow
        Just name -> afterRepo name afterFlow
    afterFlow = fromMaybe folder (Text.stripPrefix (flowText flow <> "-") folder)
    named = case Text.dropWhile (== '-') slug of
        "" -> runIdText run
        kept -> kept

{- | The notes dir of an engineer's run on this branch,
@/tmp/engineer-<owner>-<repo>-<slug><suffix>/@: the shape 'sessionTitle' reads
the slug back from. The suffix, such as @-r2@, tells one branch's runs apart.
-}
engineerDir :: Text -> Branch -> Repo -> Text
engineerDir suffix branch repo =
    "/tmp/"
        <> Text.intercalate
            "-"
            [flowText EngineerFlow, repo.owner, repo.name, branchSlug branch]
        <> suffix
        <> "/"

-- | The text after the first @-<repo>-@, or all of it where there is none.
afterRepo :: Text -> Text -> Text
afterRepo repo name = fromMaybe name (Text.stripPrefix part (snd (Text.breakOn part name)))
  where
    part = "-" <> repo <> "-"

-- | A 10x folder's slug and the date at its end, else at its start, if any.
datedSlug :: Text -> (Text, Maybe Day)
datedSlug name = fromMaybe (name, Nothing) (atEnd <|> atStart)
  where
    atEnd =
        dated
            (Text.stripSuffix "-" (Text.dropEnd dateLength name))
            (Text.takeEnd dateLength name)
    atStart =
        dated
            (Text.stripPrefix "-" (Text.drop dateLength name))
            (Text.take dateLength name)
    dated slug raw = (,) <$> slug <*> (Just <$> iso8601ParseM (Text.unpack raw))
    -- RFC 3339's full-date, yyyy-mm-dd.
    dateLength = 10
