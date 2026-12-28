{- | What the tools @upgrader-scrub@ runs answered, read from their exit codes
and output.

gitleaks 8 reads the body on stdin and reports each secret it finds. This
module owns its report's quirks and turns it into the code-point spans
'Flows.Upgrader.Logic.Scrub.Context' takes. gh says whether a repository is
public.
-}
module App.Upgrader.Tools (
    gitleaksArgs,
    gitleaksSpans,
    ghAnswer,
) where

import Control.Monad (guard)
import Data.Aeson (
    FromJSON (..),
    eitherDecodeStrict,
    withObject,
    (.!=),
    (.:),
    (.:?),
 )
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', decodeUtf8Lenient, encodeUtf8)
import Flows.Upgrader.Api (Span (..), Visibility (..))
import Shared.Stored.Words (tshow)
import System.Exit (ExitCode (..))

{- | @gitleaks ARGS@ with the body on stdin prints its JSON report on stdout
and nothing on stderr unless it fails. @--ignore-gitleaks-allow@: a body
must not exempt itself.
-}
gitleaksArgs :: [String]
gitleaksArgs =
    [ "stdin"
    , "--no-banner"
    , "--log-level"
    , "error"
    , "--exit-code"
    , show findingsExit
    , "--report-format"
    , "json"
    , "--report-path"
    , "-"
    , "--ignore-gitleaks-allow"
    ]

-- | 1 is gitleaks' own error exit, so finds get another code.
findingsExit :: Int
findingsExit = 3

{- | The spans of every secret in the body, from gitleaks' exit code and
report. A find's @Secret@ is redacted wherever it occurs. A decoded find
(base64, hex or percent text gitleaks decoded) holds the decoded secret,
which the body does not: its columns give the encoded text instead. So do
the columns of a @Secret@ the body lacks. Fails closed: an unknown exit
code, an unreadable report or a column outside the body is an error, never
a clean body. No error text holds a secret.
-}
gitleaksSpans :: Text -> ExitCode -> ByteString -> Either Text [Span]
gitleaksSpans body exit report = case exit of
    ExitSuccess -> spans
    ExitFailure code
        | code == findingsExit -> spans
        | otherwise -> Left ("gitleaks exited " <> tshow code)
  where
    spans = do
        findings <-
            first
                (("unreadable gitleaks report: " <>) . Text.pack)
                (eitherDecodeStrict report)
        concat <$> traverse (findingSpans body) (findings :: [Finding])

-- | One entry of the report, the keys this module reads.
data Finding = Finding
    { secret :: Text
    , tags :: [Text]
    , startLine :: Int
    , startColumn :: Int
    , endLine :: Int
    , endColumn :: Int
    }

instance FromJSON Finding where
    parseJSON = withObject "Finding" $ \o ->
        Finding
            <$> o .: "Secret"
            -- Go writes an empty tag list as null.
            <*> o .:? "Tags" .!= []
            <*> o .: "StartLine"
            <*> o .: "StartColumn"
            <*> o .: "EndLine"
            <*> o .: "EndColumn"

findingSpans :: Text -> Finding -> Either Text [Span]
findingSpans body finding = case occurrences finding.secret body of
    found@(_ : _)
        | not decoded -> Right [Span at (at + Text.length finding.secret) | at <- found]
    _ -> (: []) <$> columnSpan body finding
  where
    decoded = any ("decoded:" `Text.isPrefixOf`) finding.tags

{- | Every start of the needle in the text, overlapping ones too; none for an
empty needle.
-}
occurrences :: Text -> Text -> [Int]
occurrences needle
    | Text.null needle = const []
    | otherwise = go 0
  where
    go offset hay = case Text.breakOn needle hay of
        (_, "") -> []
        (front, _) ->
            let at = offset + Text.length front
             in at : go (at + 1) (Text.drop (Text.length front + 1) hay)

{- | The find's columns as code points. Lines are 1-based and end at LF only.
Columns are 1-based UTF-8 byte offsets, the end inclusive, and one too high
on every line after the first.
-}
columnSpan :: Text -> Finding -> Either Text Span
columnSpan body finding =
    maybe (Left outOfRange) Right $ do
        start <- at finding.startLine (finding.startColumn - 1)
        end <- at finding.endLine finding.endColumn
        if start < end then Just (Span start end) else Nothing
  where
    lineTexts = Text.splitOn "\n" body
    -- The code point at a byte offset into a line: Nothing past its end
    -- or inside a character.
    at line column = do
        guard (line >= 1)
        let (earlier, later) = splitAt (line - 1) lineTexts
            offset = column - if line == 1 then 0 else 1
        bytes <- encodeUtf8 <$> listToMaybe later
        guard (offset >= 0 && offset <= ByteString.length bytes)
        prefix <-
            either (const Nothing) Just (decodeUtf8' (ByteString.take offset bytes))
        -- Each earlier line ends in its LF.
        pure (sum (map ((+ 1) . Text.length) earlier) + Text.length prefix)
    outOfRange =
        "gitleaks find out of range: line "
            <> tshow finding.startLine
            <> " column "
            <> tshow finding.startColumn
            <> " to line "
            <> tshow finding.endLine
            <> " column "
            <> tshow finding.endColumn

{- | What @gh repo view <owner/name> --json visibility@ said: its exit code,
stdout and stderr. GitHub answers not-found for a private repository the
token cannot see too, so that one is left like a public one. Any other
failure (no auth exits 4, a network error 1) is our error text: an
unanswered check must never let a body through.
-}
ghAnswer :: ExitCode -> ByteString -> ByteString -> Either Text Visibility
ghAnswer exit out err = case exit of
    ExitSuccess -> case parseEither (withObject "repository" (.: "visibility"))
        =<< eitherDecodeStrict out of
        Right ("PUBLIC" :: Text) -> Right Public
        Right "PRIVATE" -> Right Private
        Right "INTERNAL" -> Right Internal
        Right other -> Left ("gh answered visibility " <> other)
        Left reason -> Left ("unreadable gh answer: " <> Text.pack reason)
    ExitFailure 1
        | "GraphQL: Could not resolve to a Repository" `Text.isPrefixOf` stderr ->
            Right NotFound
    ExitFailure code ->
        Left $
            "gh exited "
                <> tshow code
                <> foldMap (": " <>) (listToMaybe (Text.lines stderr))
  where
    stderr = decodeUtf8Lenient err
