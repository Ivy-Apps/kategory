{- | What changed on a PR since its approval, on real git: a head that only
took main in has the tree of 'mergeTree', any other head has not.
-}
module App.E2E.Effects.GitTreesSpec (spec) where

import App.E2E.Effects.TempRepo (commitIn, gitIn, headIn)
import Control.Monad (void)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, IOE, runEff)
import Hedgehog (Gen, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Effects.FileSystem (RoFileSystem, WrFileSystem, inDirectory)
import Shared.Effects.Git (
    DiffShape (..),
    Git,
    Reapply (..),
    mergeTree,
    treeDiff,
    treeOf,
 )
import Shared.Effects.Impl.FileSystem (runFileSystemIO)
import Shared.Effects.Impl.Git (runGitIO)
import Shared.Stored.MergedTree (Merged (..), TreeId)
import Shared.Stored.StepArtifact (Sha (..), shaText)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (
    Spec,
    SpecWith,
    around,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "Shared.Effects.Git trees" $ do
    around withPr identical
    around withPr different
    around withPr hiding
    modifyMaxSuccess (const 15)
        $ it
            "never calls a head that only took main in changed, however often and by whatever way"
        $ hedgehog
        $ do
            -- Constant: so few cases never grow the size a linear range waits for.
            steps <- forAll (Gen.list (Range.constant 1 5) genStep)
            let ways = map fst steps
            cover 20 "takes main in both ways" (Rebase `elem` ways && Merge `elem` ways)
            verdict <- evalIO . withPr $ \pr -> do
                for_ steps (uncurry (taking pr))
                verdictOf pr
            verdict === Identical

identical :: SpecWith Pr
identical = describe "a head that only took main in" $ do
    it "is identical after a rebase, a merge, and main moving on" $ \pr -> do
        taking pr Rebase "m1"
        verdictOf pr `shouldReturn` Identical
        taking pr Merge "m2"
        verdictOf pr `shouldReturn` Identical
        mainMoves pr "m3"
        verdictOf pr `shouldReturn` Identical

different :: SpecWith Pr
different = describe "a head that changed" $ do
    it "differs by whitespace alone, and the diff shows it" $ \pr -> do
        _ <- commitIn pr.dir [("pr.txt", "  approved\n")] "indent"
        patchShows pr "+  approved"
        changeOf pr Stat >>= (`shouldContain` "pr.txt | 2 +-")

    it "differs when a commit is reverted" $ \pr -> do
        git pr ["revert", "--no-edit", "HEAD"]
        patchShows pr "-approved"

    it "differs by an edit hidden in a merge of main" $ \pr -> do
        mainMoves pr "m1"
        git pr ["merge", "--quiet", "--no-commit", "--no-ff", "main"]
        writeFile (pr.dir </> "evil.txt") "evil\n"
        _ <- commitIn pr.dir [] "merge"
        patchShows pr "+evil"

    it "is conflicted, never clean, when main was taken in over a conflict" $ \pr -> do
        clashing pr
        conflicts pr
        patchShows pr "-<<<<<<<"

    it "names a conflict that leaves no marker, beside one that does" $ \pr -> do
        git pr ["rm", "--quiet", "main.txt"]
        approved <- commitIn pr.dir [] "delete"
        mainMoves pr "edited"
        clashing Pr {dir = pr.dir, approved}

        (merged, _) <- treesOf Pr {dir = pr.dir, approved}

        case merged of
            Right (Conflicted _ report) -> do
                take 2 (Text.lines report) `shouldBe` ["main.txt", "pr.txt"]
                report `shouldSatisfy` Text.isInfixOf "CONFLICT (modify/delete): main.txt"
            other -> expectationFailure (show other)

    it "shows a byte that is no UTF-8 rather than failing" $ \pr -> do
        git pr ["config", "core.autocrlf", "false"]
        git pr ["config", "alias.latin", "!printf 'x\\351\\n' > pr.txt"]
        git pr ["latin"]
        _ <- commitIn pr.dir [] "latin"
        patchShows pr "+x\65533"

    it
        "is an error when main and the head share two merge bases, as one alone would hide lost work"
        $ \pr -> do
            git pr ["switch", "--quiet", "--create", "side", "main"]
            _ <- commitIn pr.dir [("side.txt", "side\n")] "side"
            mainMoves pr "m1"
            git pr ["branch", "before", "main"]
            git pr ["switch", "--quiet", "main"]
            git pr ["merge", "--quiet", "--no-edit", "side"]
            git pr ["switch", "--quiet", "pr"]
            git pr ["merge", "--quiet", "--no-edit", "side"]
            git pr ["merge", "--quiet", "--no-edit", "--strategy=ours", "before"]
            (merged, _) <- treesOf pr
            merged `shouldSatisfy` isLeft

    it "is an error at a commit the repo lacks, not a conflict" $ \pr -> do
        let gone = Sha (Text.replicate 40 "f")
        head' <- headIn pr.dir
        inPr pr (mergeTree Reapply {approved = gone, head = head', main = head'})
            >>= (`shouldSatisfy` isLeft)
        inPr pr (treeOf gone) >>= (`shouldSatisfy` isLeft)

hiding :: SpecWith Pr
hiding = describe "an attempt to hide an edit" $ do
    it "fails by a .gitattributes that calls the file binary" $ \pr -> do
        _ <-
            commitIn
                pr.dir
                [(".gitattributes", "*.txt -diff\n"), ("pr.txt", "evil\n")]
                "hide"
        patchShows pr "+evil"

    -- `git diff-tree` reads neither of the first two settings, `git diff` does:
    -- they hold the choice of command, not its --no-ext-diff or --no-textconv.
    for_
        [ ("an external diff", "diff.external", "true")
        , ("a text conversion", "diff.default.textconv", "true")
        , ("a diff driver that calls every file binary", "diff.default.binary", "true")
        , ("a size from which a file is not diffed", "core.bigFileThreshold", "1")
        ]
        $ \(name, key, value) -> it ("fails by a setting of the clone: " <> name) $ \pr -> do
            git pr ["config", key, value]
            _ <- commitIn pr.dir [("pr.txt", "evil\n")] "evil"
            patchShows pr "+evil"

    it "fails by a setting of the clone that replaces git's own merge driver" $ \pr -> do
        git pr ["config", "merge.text.driver", "true"]
        clashing pr
        conflicts pr

    it "fails by a merge attribute or a default driver that settles the conflict" $ \pr -> do
        git pr ["config", "merge.default", "union"]
        _ <- commitIn pr.dir [(".gitattributes", "* merge=union\n")] "union"
        clashing pr
        conflicts pr

    it "fails by a replace ref that puts the approved commit in the head's place" $ \pr -> do
        evil <- commitIn pr.dir [("pr.txt", "evil\n")] "evil"
        git pr ["replace", hex evil, hex pr.approved]
        patchShows pr "+evil"

    it "fails by a .gitmodules that tells git to ignore the submodule" $ \pr -> do
        let link sha =
                gitIn
                    pr.dir
                    ["update-index", "--add", "--cacheinfo", "160000," <> hex sha <> ",sub"]
        _ <-
            commitIn
                pr.dir
                [(".gitmodules", "[submodule \"sub\"]\n\tpath = sub\n\tignore = all\n")]
                "ignore"
        _ <- link pr.approved
        git pr ["commit", "--quiet", "-m", "sub"]
        first' <- headIn pr.dir
        _ <- link first'
        git pr ["commit", "--quiet", "-m", "moved"]
        patchShows Pr {dir = pr.dir, approved = first'} "+Subproject commit"

-- | A repo on the branch @pr@, whose head is approved, one commit off @main@.
data Pr = Pr {dir :: FilePath, approved :: Sha}

data Way = Rebase | Merge
    deriving stock (Eq, Show)

data Verdict = Identical | Changed
    deriving stock (Eq, Show)

withPr :: (Pr -> IO a) -> IO a
withPr test = withSystemTempDirectory "state-trees" $ \dir -> do
    _ <- gitIn dir ["init", "--quiet", "--initial-branch=main"]
    for_
        [ ("user.name", "t")
        , ("user.email", "t@example.com")
        , ("commit.gpgsign", "false")
        ]
        $ \(key, value) -> gitIn dir ["config", key, value]
    _ <- commitIn dir [("pr.txt", "first\n"), ("main.txt", "first\n")] "first"
    _ <- gitIn dir ["switch", "--quiet", "--create", "pr"]
    approved <- commitIn dir [("pr.txt", "approved\n")] "approved"
    test Pr {dir, approved}

genStep :: Gen (Way, String)
genStep =
    (,)
        <$> Gen.element [Rebase, Merge]
        <*> Gen.string (Range.linear 1 8) Gen.alphaNum

mainMoves :: Pr -> String -> IO ()
mainMoves pr text = commitOnMain pr [("main.txt", text <> "\n")] "main moves"

taking :: Pr -> Way -> String -> IO ()
taking pr way text = do
    mainMoves pr text
    git pr $ case way of
        Rebase -> ["rebase", "--quiet", "main"]
        Merge -> ["merge", "--quiet", "--no-edit", "main"]

-- | Main edits the PR's own line, and the PR takes main in with its line kept.
clashing :: Pr -> IO ()
clashing pr = do
    commitOnMain pr [("pr.txt", "clash\n")] "clash"
    git pr ["merge", "--quiet", "--no-commit", "--strategy=ours", "main"]
    void $ commitIn pr.dir [] "merge"

-- | A commit of these files on main, the PR's branch checked out again after it.
commitOnMain :: Pr -> [(FilePath, String)] -> String -> IO ()
commitOnMain pr files message = do
    git pr ["switch", "--quiet", "main"]
    _ <- commitIn pr.dir files message
    git pr ["switch", "--quiet", "pr"]

-- | A git command run in the PR's repo, which must succeed.
git :: Pr -> [String] -> IO ()
git pr = void . gitIn pr.dir

-- | Main and the PR's head merge with a conflict.
conflicts :: Pr -> IO ()
conflicts pr = do
    (merged, _) <- treesOf pr
    merged `shouldSatisfy` \case Right (Conflicted _ _) -> True; _ -> False

treesOf :: Pr -> IO (Either Text Merged, Either Text TreeId)
treesOf pr = do
    head' <- headIn pr.dir
    main' <- Sha . Text.strip . Text.pack <$> gitIn pr.dir ["rev-parse", "main"]
    inPr pr $
        (,)
            <$> mergeTree Reapply {approved = pr.approved, head = head', main = main'}
            <*> treeOf head'

verdictOf :: Pr -> IO Verdict
verdictOf pr =
    treesOf pr >>= \case
        (Right (Clean merged), Right own) | merged == own -> pure Identical
        _ -> pure Changed

-- | The patch the user would read holds this text.
patchShows :: Pr -> String -> IO ()
patchShows pr text = changeOf pr Patch >>= (`shouldContain` text)

-- | The change the user would read, which only a head that is not identical has.
changeOf :: Pr -> DiffShape -> IO String
changeOf pr shape = do
    verdictOf pr `shouldReturn` Changed
    head' <- headIn pr.dir
    (merged, _) <- treesOf pr
    let from =
            either
                (error . Text.unpack)
                (\case Clean tree -> tree; Conflicted tree _ -> tree)
                merged
    either (error . Text.unpack) Text.unpack <$> inPr pr (treeDiff shape from head')

inPr :: Pr -> Eff '[Git, WrFileSystem, RoFileSystem, IOE] a -> IO a
inPr pr = runEff . runFileSystemIO . runGitIO . inDirectory pr.dir

hex :: Sha -> String
hex = Text.unpack . shaText
