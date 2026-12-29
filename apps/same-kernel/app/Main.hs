{- | The @same-kernel@ command: @same-kernel [--show CASE] OLD NEW@. Exit
codes, as @diff@'s: 0 same, 1 different, 2 no verdict.
-}
module Main (main) where

import Control.Exception (SomeException (..), try)
import Control.Monad (when)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_, toList, traverse_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Typeable (typeOf)
import SameKernel.Arguments (Arguments (..), parseArguments, storePath)
import SameKernel.Compare (Asked (..), Found (..), compareKernels)
import SameKernel.Fixture (Tools (..))
import SameKernel.Sandbox (inPrivateMemory)
import SameKernel.Verdict
import System.Directory (doesFileExist)
import System.Environment (getArgs, getEnv, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, stderr, stdout)

{- | Runs itself again in a mount of its own, where @/dev/shm@ is empty and
private: when that ends in any way, the system drops the copies in it.
-}
main :: IO ()
main = do
    words' <- getArgs
    -- GHC exits 1 on an exception, which would read as "different".
    ended <- try $ case words' of
        "inside" : store : rest -> withArguments rest (inside store)
        rest -> withArguments rest (const (outside rest))
    code <- case ended of
        Right code -> pure code
        Left (SomeException failure) -> 2 <$ complain (Text.show (typeOf failure))
    exitWith (if code == 0 then ExitSuccess else ExitFailure code)

withArguments :: [String] -> (Arguments -> IO Int) -> IO Int
withArguments words' use =
    maybe (2 <$ complain usage) use (parseArguments words')
  where
    usage = "usage: same-kernel [--show CASE] OLD NEW, two absolute paths"

outside :: [String] -> IO Int
outside words' = do
    found <- storePath <$> lookupEnv "XDG_STATE_HOME" <*> lookupEnv "HOME"
    stored <- maybe (pure False) doesFileExist found
    case found of
        Just store | stored -> do
            tools <- Tools <$> getEnv "SAME_KERNEL_TOOLS"
            self <- getExecutablePath
            inPrivateMemory tools (self : "inside" : store : words') >>= \case
                Just code | code `elem` [0, 1] -> pure code
                Just _ -> pure 2
                Nothing -> 2 <$ complain "no verdict: the outer sandbox did not start"
        _ -> 2 <$ complain "no verdict: there is no run store"

inside :: FilePath -> Arguments -> IO Int
inside store arguments = do
    tools <- Tools <$> getEnv "SAME_KERNEL_TOOLS"
    found <-
        try $
            compareKernels tools Asked {arguments, store, limit = 120, memory = "/dev/shm"}
    let told = verdict ((.compared) <$> found)
    traverse_ Text.putStrLn (verdictLines told)
    for_ found $ \all' -> do
        list "kinds of event no command writes again" (toList all'.uncovered)
        list "kinds of event whose payload lacks a word" (toList all'.lacking)
        list "moments the base kernel has no state for" all'.refused
        when showing (traverse_ (ByteString.putStr . shown) all'.compared)
    when showing . for_ (either Just (const Nothing) found) $ \trouble ->
        Text.putStrLn trouble.detail
    hFlush stdout
    pure (exitOf told)
  where
    showing = isJust arguments.only
    list :: Text -> [Text] -> IO ()
    list about names =
        when (not (null names)) . Text.putStrLn $
            about <> ": " <> Text.intercalate ", " names

complain :: Text -> IO ()
complain = Text.hPutStrLn stderr . ("same-kernel: " <>)
