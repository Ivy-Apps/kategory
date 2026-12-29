-- | The built @agent-context@'s @drift@, over two dirs of locks.
module DriftSpec (spec) where

import Data.Foldable (for_)
import Data.List (isInfixOf)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)
import Testlib (agentContext, refuses, withFiles)

spec :: Spec
spec = describe "agent-context drift" $ do
    it "exits 0 and says nothing for equal records" $ withRecords $ \dir ->
        drift dir `shouldReturn` (ExitSuccess, "", "")

    it "exits 1 with the report of each changed record" $ withRecords $ \dir -> do
        for_ ["role.md", "installed.md"] $ \file ->
            writeFile (dir </> file) "# Role\nSince 2026-12-29.\n"
        lockInto dir "built"
        let reported flavor =
                [ "agent-context: what agents read changed."
                , "  role.md > Role"
                , "    changed, still 25 bytes"
                , "    reaches: role r"
                , "x-delivery: the record of " <> flavor <> " changed, as the report above says."
                ]
        drift dir
            `shouldReturn` (ExitFailure 1, unlines (foldMap reported ["a", "b"]), "")

    it "exits 1 on a flavor with no record and on a record with no flavor, unread" $
        withRecords $ \dir -> do
            removeFile (dir </> "records" </> "a.lock")
            writeFile (dir </> "records" </> "gone.lock") "<<<<<<< ours"
            drift dir
                `shouldReturn` ( ExitFailure 1
                               , unlines
                                    [ "x-delivery: a is captured, but has no records/a.lock."
                                    , "x-delivery: records/gone.lock is the record of no captured flavor."
                                    ]
                               , ""
                               )

    it "exits 2 on a record that cannot be read, and names it" $ withRecords $ \dir -> do
        let file = dir </> "records" </> "b.lock"
        writeFile file "<<<<<<< ours"
        refuses (drift dir)
        (_, _, err) <- drift dir
        err `shouldSatisfy` isInfixOf file

    it "exits 2 on a dir that is not there" $ withRecords $ \dir ->
        refuses (agentContext ["drift", "x-delivery", dir </> "gone", dir </> "built"])
  where
    drift dir = agentContext ["drift", "x-delivery", dir </> "records", dir </> "built"]

-- | A dir with the same locks of two flavors in @records@ and @built@.
withRecords :: (FilePath -> IO a) -> IO a
withRecords act = withFiles $ \dir -> do
    for_ ["records", "built"] (lockInto dir)
    act dir

-- | Locks the files as they are, as the record of flavor @a@ and of @b@.
lockInto :: FilePath -> FilePath -> IO ()
lockInto dir side = do
    (code, out, err) <- agentContext ["lock", dir </> "manifest.json"]
    (code, err) `shouldBe` (ExitSuccess, "")
    createDirectoryIfMissing False (dir </> side)
    for_ ["a.lock", "b.lock"] $ \file -> writeFile (dir </> side </> file) out
