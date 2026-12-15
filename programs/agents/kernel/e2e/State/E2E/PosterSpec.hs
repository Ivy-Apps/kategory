{- | The built @poster@ (@$POSTER_BIN@) on a stub @gh@ first on PATH: it
logs each call and answers a list with no posts and a POST as created.
-}
module State.E2E.PosterSpec (spec) where

import Data.List (isInfixOf)
import System.Directory (
    getPermissions,
    makeAbsolute,
    setOwnerExecutable,
    setPermissions,
 )
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (env, proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, around, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "poster" $ around (withSystemTempDirectory "poster") $ do
    bin <- runIO (getEnv "POSTER_BIN")
    plan <- runIO (makeAbsolute "test/golden/report/review-report.v3.json")
    it "posts each part through gh, lists first, exit 0" $ \dir -> do
        stub dir
        (exit, _, _) <-
            run
                bin
                dir
                [ "post"
                , "--pr"
                , "42"
                , "--sha"
                , headSha
                , "--report"
                , plan
                , "--deadline"
                , "2099-01-01T00:00:00Z"
                ]
        calls <- lines <$> readFile (dir </> "calls")
        -- Part 1's file-level comment and review, then part 2's review.
        ( exit
            , length (filter ("--paginate" `isInfixOf`) calls)
            , length (filter ("POST" `isInfixOf`) calls)
            )
            `shouldBe` (ExitSuccess, 2, 3)
    it "says false when nothing is posted" $ \dir -> do
        stub dir
        (exit, out, _) <- run bin dir ["posted", "--pr", "42", "--sha", headSha]
        (exit, out) `shouldBe` (ExitSuccess, "false\n")
    it "exits 2 on a bad argument, before any call" $ \dir -> do
        stub dir
        (exit, _, _) <- run bin dir ["post", "--pr", "nope"]
        exit `shouldBe` ExitFailure 2

-- | The poster on this argv, the stub first on PATH, the repository acme/api.
run :: FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
run bin dir argv = do
    inherited <- getEnvironment
    let path = maybe dir ((dir <> ":") <>) (lookup "PATH" inherited)
        environment =
            [("PATH", path), ("GH_REPO", "acme/api")]
                <> filter ((`notElem` ["PATH", "GH_REPO"]) . fst) inherited
    readCreateProcessWithExitCode (proc bin argv) {env = Just environment} ""

-- | A @gh@ in the dir that logs its arguments to @calls@, a line each call.
stub :: FilePath -> IO ()
stub dir = do
    let gh = dir </> "gh"
    writeFile
        gh
        ( "#!/bin/sh\necho \"$*\" >> '"
            <> (dir </> "calls")
            <> "'\ncase \"$*\" in\n\
               \  *--paginate*) echo '[[]]' ;;\n\
               \  *) cat > /dev/null\n\
               \     printf 'HTTP/2.0 201 Created\\nContent-Type: application/json\\r\\n\\r\\n{\"id\":1}' ;;\n\
               \esac\n"
        )
    getPermissions gh >>= setPermissions gh . setOwnerExecutable True

-- | The head the fixture plan reviewed.
headSha :: String
headSha = "0123456789abcdef0123456789abcdef01234567"
