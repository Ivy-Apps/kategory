{- | A branch's diff from the real @ctx@ on a temp repo, and the double the
shell specs run on failing as ctx does.
-}
module App.E2E.Effects.CtxSpec (spec) where

import App.E2E.Effects.TempRepo (commitIn, gitIn)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, IOE, runEff, runPureEff, (:>))
import Effectful.Exception (try)
import Facts.Review.Data.Stored.Finding (spanning)
import Facts.Review.Effects.Ctx (Ctx, CtxDiff (..), CtxFailed, branchDiff)
import Facts.Review.Effects.Impl.Ctx (runCtxIO)
import Facts.Review.Logic.Gather (
    DiffFolder (..),
    SimilarCommit (..),
    diffIndex,
    parseSimilarCommits,
 )
import Facts.Review.Data.Stored.Source (DiffFile (..))
import Facts.Review.Data.Stored.Source (AttrState (Set))
import Facts.Review.Data.Stored.Source (Filter (..))
import Facts.Review.Logic.TestCode (noMarks)
import Facts.Review.Data.Stored.Source (TestMarks (..))
import Facts.Review.Testlib.Doubles.Ctx (runCtxScripted)
import Facts.Review.Testlib.Fixtures (line)
import Run.Event qualified as Event
import Shared.Effects.FileSystem (RoFileSystem, WrFileSystem, inDirectory)
import Shared.Effects.Impl.FileSystem (runFileSystemIO)
import Shared.Stored.FilePath (pathText)
import Shared.Stored.StepArtifact (Sha (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, around, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Review.Effects.Ctx" $ testMarksSpec >> branchSpec

branchSpec :: Spec
branchSpec = around withBranch $ do
    it
        "reads the folder ctx writes: each change, its rule files, earlier commits on its paths"
        $ \branch -> do
            diff <- diffOf branch

            ( diff.folder.status
                , diff.rules
                , map (.subject) <$> parseSimilarCommits diff.similar
                )
                `shouldBe` ( "A\t" <> sqlx <> "\nA\tCargo.lock\nM\ta.txt\nA\tb.txt\n"
                           , "CLAUDE.md\n"
                           , Right ["base" :: Text]
                           )

    it "leaves the lockfile and SQLx query files a PR adds out of the review" $ \branch -> do
        diff <- diffOf branch

        map (\file -> (pathText file.path, file.filtered)) <$> diffIndex diff.folder
            `shouldBe` Right
                [ (sqlx, Just Generated)
                , ("Cargo.lock", Just Generated)
                , ("a.txt", Nothing)
                , ("b.txt", Just Vendored)
                ]

    it "reads the attributes the base tree gives the changed paths" $ \branch -> do
        diff <- diffOf branch

        diff.folder.attributes `shouldBe` "b.txt\0linguist-vendored\0set\0"

    it
        "answers as ctx does: a diff of two commits, a failure for a head the repo lacks"
        $ \branch -> do
            let missing = Sha (Text.replicate 40 "f")
                program :: (Ctx :> es) => Eff es [Outcome]
                program =
                    traverse
                        (fmap outcome . try @CtxFailed . uncurry branchDiff)
                        [(baseRef branch, branch.head), (baseRef branch, missing)]
            diff <- diffOf branch

            real <- inRepo branch program

            real `shouldBe` [Done, Failed]
            real
                `shouldBe` (runPureEff . runCtxScripted [((baseRef branch, branch.head), diff)] $ program)

-- | Not on the shared branch: its own repo, so the other cases' paths stay as they are.
testMarksSpec :: Spec
testMarksSpec =
    it "marks a file review-test sets, and an edit deep in a Rust test module" $
        withSystemTempDirectory "state-ctx-marks" $ \root -> do
            let work = root </> "work"
                lib edited =
                    unlines $
                        ["pub fn a() {}"]
                            <> ["// " <> show n | n <- [2 .. 11 :: Int]]
                            <> ["#[cfg(test)]", "mod tests {", "    fn one() {}"]
                            <> ["    // " <> show n | n <- [15 .. 22 :: Int]]
                            <> ["    fn t() {", "        assert!(" <> edited <> ");", "    }", "}"]
            _ <- gitIn root ["init", "--quiet", work]
            base <-
                commitIn
                    work
                    [("src/lib.rs", lib "true"), (".gitattributes", "helpers.rs review-test\n")]
                    "base"
            head' <-
                commitIn
                    work
                    [("src/lib.rs", lib "false"), ("helpers.rs", "fn h() {}\n")]
                    "branch"
            let branch = Branch {work, base, head = head'}
            diff <- diffOf branch

            map (\file -> (pathText file.path, file.marks)) <$> diffIndex diff.folder
                `shouldBe` Right
                    [ ("helpers.rs", noMarks {testAttr = Set})
                    , ("src/lib.rs", noMarks {testSpans = [spanning (line 21) (line 26)]})
                    ]

-- | The branch's diff from its base, as the real ctx gives it.
diffOf :: Branch -> IO CtxDiff
diffOf branch = inRepo branch (branchDiff (baseRef branch) branch.head)

-- | The base as a ref: ctx takes its sha as git does any ref.
baseRef :: Branch -> Event.Branch
baseRef branch = let Sha sha = branch.base in Event.Branch sha

data Outcome = Done | Failed
    deriving stock (Eq, Show)

outcome :: Either CtxFailed CtxDiff -> Outcome
outcome = either (const Failed) (const Done)

{- | A repo whose branch edits @a.txt@ and adds @b.txt@, a lockfile and an
SQLx query file on @base@, which has a rule file and marks @b.txt@ vendored.
-}
data Branch = Branch {work :: FilePath, base :: Sha, head :: Sha}

withBranch :: (Branch -> IO ()) -> IO ()
withBranch test = withSystemTempDirectory "state-ctx" $ \root -> do
    let work = root </> "work"
    _ <- gitIn root ["init", "--quiet", work]
    base <-
        commitIn
            work
            [ ("a.txt", "one\n")
            , ("CLAUDE.md", "rules\n")
            , (".gitattributes", "b.txt linguist-vendored\n")
            ]
            "base"
    head' <-
        commitIn
            work
            [ ("a.txt", "two\n")
            , ("b.txt", "new\n")
            , ("Cargo.lock", "version = 4\n")
            , (Text.unpack sqlx, "{}\n")
            ]
            "branch"
    test Branch {work, base, head = head'}

-- | An SQLx offline query file: Linguist marks it generated.
sqlx :: Text
sqlx = ".sqlx/query-" <> Text.replicate 64 "a" <> ".json"

inRepo :: Branch -> Eff '[Ctx, WrFileSystem, RoFileSystem, IOE] a -> IO a
inRepo branch = runEff . runFileSystemIO . runCtxIO . inDirectory branch.work
