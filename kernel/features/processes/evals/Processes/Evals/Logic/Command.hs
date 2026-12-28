-- | What a shell call did, and which command a case's @run@ act names, both read by the kernel's shell parser.
module Processes.Evals.Logic.Command (
    shellSteps,
    editsBelow,
    readCall,
    BadCall (..),
) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Char (isDigit, isSpace)
import Data.List (dropWhileEnd, mapAccumL)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Evals.Data.Derived.Case (
    Call (..),
    Flag (..),
    Placeholder (..),
 )
import Processes.Evals.Data.Derived.Transcript (Command (..), Step (..))
import Processes.Evals.Logic.Grade (isCall, isFlag)
import Shared.ShellCommand (Segment (..), segments)
import Shared.Stored.Artifact (AbsPath, absPath, absPathText, isBelow)
import System.FilePath (joinPath, normalise, splitDirectories, (</>))

{- | The steps of one shell call made in this working directory, one for each
simple command. A @state@ behind another word, as in @FOO=1 state next@ or
@timeout 9 state next@, stays behind it: the grader does not see it as a
@state@ call.
-}
shellSteps :: AbsPath -> Text -> [Step]
shellSteps cwd call = case segments call of
    Just found -> snd . mapAccumL (segmentStep cwd) (Just (absPathText cwd)) $ found
    Nothing
        | namesState call -> [UnreadState]
        | otherwise -> []

{- | Whether a file an edit tool wrote at this path, given from the working
directory, is an edit there. No shell reads the path, so a @$@ in it is a
character of a name. One that opens with @~@ is none: whether the client takes
that for the home directory is not known.
-}
editsBelow :: AbsPath -> Text -> Bool
editsBelow cwd path = not (opensAtHome path) && liesBelow cwd (absPathText cwd) path

{- | The command a @run@ act names, its placeholders such as @{run}@ filled by
the lookup. An act that no command could match is refused.
-}
readCall :: (Placeholder -> Maybe Text) -> Text -> Either BadCall Call
readCall valueOf text = do
    segment <- oneCommand =<< maybe (Left Unreadable) Right (segments text)
    unless (null . redirections . Text.unpack $ segment.written) (Left Redirected)
    typed <- traverse (filled valueOf) segment.tokens
    let (opening, options) = break isFlag typed
    call <-
        Call
            <$> maybe (Left OpensWithFlag) Right (nonEmpty opening)
            <*> readFlags options
    if isCall call typed then Right call else Left NeverMatches
  where
    oneCommand = \case
        [segment] -> Right segment
        _ -> Left NotOneCommand

-- | Why a @run@ act names no command.
data BadCall
    = -- | The shell parser leaves it be.
      Unreadable
    | -- | It holds no command, or more than one.
      NotOneCommand
    | Redirected
    | UnknownPlaceholder Placeholder
    | -- | A @{@ that no @}@ closes, as in @{run@.
      UnclosedBrace
    | OpensWithFlag
    | -- | A word that is neither a flag nor a flag's value, after the first flag.
      StrayWord Text
    | -- | Its own words are no such call, as with @--help@ or @--@.
      NeverMatches
    deriving stock (Eq, Show)

{- | A simple command as a step, and the directory the next one runs in:
'Nothing' once a @cd@ went where its text does not say.
-}
segmentStep :: AbsPath -> Maybe FilePath -> Segment -> (Maybe FilePath, Step)
segmentStep cwd dir segment = (dirAfter, Ran Command {words = segment.tokens, wroteFile})
  where
    wroteFile =
        or
            [ liesBelow cwd at file
            | Just at <- [dir]
            , file <- filesWritten segment.written
            , isLiteral file
            ]
    dirAfter = case segment.tokens of
        ["cd", target]
            | isLiteral target
            , not ("-" `Text.isPrefixOf` target) ->
                (</> Text.unpack target) <$> dir
        "cd" : _ -> Nothing
        _ -> dir

-- | Whether the path, given from the second directory, lies in the first.
liesBelow :: AbsPath -> FilePath -> Text -> Bool
liesBelow cwd dir path =
    any (`isBelow` cwd) . absPath . collapsed $ dir </> Text.unpack path

-- | Whether the shell takes the path as written: no home, no variable and no command's output.
isLiteral :: Text -> Bool
isLiteral path = not (opensAtHome path || Text.any (`elem` ['$', '`']) path)

opensAtHome :: Text -> Bool
opensAtHome = Text.isPrefixOf "~"

-- | An absolute path with each @..@ taken back, by names alone.
collapsed :: FilePath -> FilePath
collapsed = joinPath . reverse . foldl' enter [] . splitDirectories . normalise
  where
    enter above = \case
        ".." -> case above of
            _ : parent@(_ : _) -> parent
            _ -> above
        part -> part : above

-- | The files a simple command's redirections write, from its text as written.
filesWritten :: Text -> [Text]
filesWritten written =
    [ Text.pack target
    | ('>' : more, target) <- redirections (Text.unpack written)
    , not (null target)
    , not ('&' `elem` more && isDescriptor target)
    ]
  where
    -- What @>&@ copies, moves or closes: @2@, @2-@ or @-@.
    isDescriptor = all isDigit . dropWhileEnd (== '-')

-- | A simple command's redirections: each operator, with no descriptor, and its target unquoted.
redirections :: String -> [(String, String)]
redirections text = case dropWhile isSpace text of
    [] -> []
    rest@(c : _)
        | isAngle c ->
            let (operator, afterOperator) = span (\o -> isAngle o || o `elem` ['&', '|']) rest
                (target, after) = openingWord (dropWhile isSpace afterOperator)
             in (operator, target) : redirections after
        | otherwise -> redirections . snd . openingWord $ rest

-- | The word the text opens with, unquoted, and the text after it.
openingWord :: String -> (String, String)
openingWord = \case
    '\\' : c : rest -> first (c :) (openingWord rest)
    '\'' : rest ->
        let (inside, after) = break (== '\'') rest
         in first (inside <>) . openingWord . drop 1 $ after
    '$' : '\'' : rest -> escapable '\'' rest
    '"' : rest -> escapable '"' rest
    c : rest | not (isSpace c || isAngle c) -> first (c :) (openingWord rest)
    rest -> ("", rest)
  where
    -- Up to the closing quote, where a backslash keeps the next character from closing it.
    escapable quote = \case
        '\\' : c : rest -> first (c :) (escapable quote rest)
        c : rest
            | c == quote -> openingWord rest
            | otherwise -> first (c :) (escapable quote rest)
        [] -> ("", "")

isAngle :: Char -> Bool
isAngle c = c `elem` ['<', '>']

-- | Whether text the parser cannot read holds @state@ as a word of its own, so not @state.json@.
namesState :: Text -> Bool
namesState = elem "state" . Text.split endsWord
  where
    endsWord c = isSpace c || c `elem` ("\"'`$(){};|&<>" :: String)

-- | The word with the value of each @{name}@ in it.
filled :: (Placeholder -> Maybe Text) -> Text -> Either BadCall Text
filled valueOf word = case Text.breakOn "}" <$> Text.breakOn "{" word of
    (before, (opened, closed))
        | Just name <- Placeholder <$> Text.stripPrefix "{" opened
        , Just after <- Text.stripPrefix "}" closed -> do
            value <- maybe (Left (UnknownPlaceholder name)) Right (valueOf name)
            ((before <> value) <>) <$> filled valueOf after
        | Text.null opened -> Right word
        | otherwise -> Left UnclosedBrace

readFlags :: [Text] -> Either BadCall [Flag]
readFlags = \case
    [] -> Right []
    word : _ | not (isFlag word) -> Left (StrayWord word)
    word : rest
        | (name, assigned) <- Text.breakOn "=" word
        , Just value <- Text.stripPrefix "=" assigned ->
            (Flag name (Just value) :) <$> readFlags rest
    word : value : rest | not (isFlag value) -> (Flag word (Just value) :) <$> readFlags rest
    word : rest -> (Flag word Nothing :) <$> readFlags rest
