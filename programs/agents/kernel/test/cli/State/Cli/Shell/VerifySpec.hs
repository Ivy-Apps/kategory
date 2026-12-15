module State.Cli.Shell.VerifySpec (spec) where

import Data.IORef (IORef, modifyIORef')
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.World (World (..), headOf, inWorld, newWorld)
import State.Review.Finding (
    Category (..),
    Confidence (..),
    Decision (..),
    DropReason (..),
    FindingId,
    Severity (..),
    atLine,
 )
import State.Review.Fixtures (findingId, path, quoted, reason)
import State.Review.Log (Change (..), DiffFile (..))
import State.Review.Verification (
    Evidence (..),
    FixVerdict (..),
    Reach (..),
    Verification (..),
    VerifyRefusal (..),
 )
import State.Run.Event (Branch (..), Sha (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)

spec :: Spec
spec = describe "State.Cli.Shell checkVerdicts" $ do
    it "passes a verdict whose quote is on its line at head" $ do
        world <- withFile atHead "src/a.hs"
        checked <-
            check world Nothing [] [(finding, proven (quoted "src/a.hs" 2 "x = 1"))]
        checked `shouldBe` [(finding, Right (proven (quoted "src/a.hs" 2 "x = 1")))]

    it "refuses a verdict whose quote is not on its line" $ do
        world <- withFile atHead "src/a.hs"
        let evidence = quoted "src/a.hs" 1 "x = 1"
        checked <- check world Nothing [] [(finding, proven evidence)]
        checked `shouldBe` [(finding, Left (QuoteNotAt evidence))]

    it "refuses a verdict on a file absent at head" $ do
        world <- withFile atHead "src/a.hs"
        let evidence = quoted "src/b.hs" 2 "x = 1"
        checked <- check world Nothing [] [(finding, proven evidence)]
        checked `shouldBe` [(finding, Left (FileAbsent evidence))]

    it "quote-checks a disproven verdict's evidence too" $ do
        world <- withFile atHead "src/a.hs"
        let evidence = quoted "src/a.hs" 3 "x = 1"
        checked <-
            check world Nothing [] [(finding, Disproven (reason "not reached") evidence)]
        checked `shouldBe` [(finding, Left (QuoteNotAt evidence))]

    it "reads a file the diff deleted at the merge base of head and the diff's base" $ do
        world <- withFile atBase "src/old.hs"
        modifyIORef' world (\w -> w {mergeBases = [((atHead, main'), atBase)]})
        let verdict = proven (quoted "src/old.hs" 2 "x = 1")
        checked <- check world (Just main') [removed "src/old.hs"] [(finding, verdict)]
        checked `shouldBe` [(finding, Right verdict)]

    it "refuses a deleted file's verdict when the diff has no base" $ do
        world <- withFile atBase "src/old.hs"
        let evidence = quoted "src/old.hs" 2 "x = 1"
        checked <-
            check world Nothing [removed "src/old.hs"] [(finding, proven evidence)]
        checked `shouldBe` [(finding, Left (NoBase evidence))]

    it "refuses a deleted file's verdict when head and base share no history" $ do
        world <- withFile atBase "src/old.hs"
        let evidence = quoted "src/old.hs" 2 "x = 1"
        checked <-
            check world (Just main') [removed "src/old.hs"] [(finding, proven evidence)]
        checked `shouldBe` [(finding, Left (NoBase evidence))]

    it "refuses a verdict on a finding triage dropped or never decided" $ do
        world <- withFile atHead "src/a.hs"
        let verdict = proven (quoted "src/a.hs" 2 "x = 1")
            other = findingId "1.tests.2"
        checked <-
            inWorld
                world
                ( Shell.checkVerdicts
                    atHead
                    Nothing
                    []
                    (Map.fromList [(finding, Dropped Refuted)])
                    [(finding, verdict), (other, verdict)]
                )
        checked `shouldBe` [(finding, Left NotKept), (other, Left NotKept)]

    it "refuses a Proven Blocker without a reach" $ do
        world <- withFile atHead "src/a.hs"
        let verdict = Proven Blocker (quoted "src/a.hs" 2 "x = 1") Nothing FixKept
        checked <- check world Nothing [] [(finding, verdict)]
        checked `shouldBe` [(finding, Left (NoReach Blocker))]

    it "passes an unproven verdict without asking git" $ do
        world <- newWorld
        modifyIORef' world (\w -> w {gitOnPath = False})
        let verdict = Unproven (reason "no test reaches it")
        checked <- check world Nothing [] [(finding, verdict)]
        checked `shouldBe` [(finding, Right verdict)]

    it
        "throws VerdictsUnread when a verdict quotes evidence and the head does not fetch"
        $ do
            world <- unfetchable
            let verdict = proven (quoted "src/a.hs" 2 "x = 1")
            checkAt world [(finding, verdict)] `shouldThrow` verdictsUnread

    it "fetches no head when no verdict left to check quotes evidence" $ do
        world <- unfetchable
        let unproven = Unproven (reason "no test reaches it")
            dropped = findingId "1.tests.2"
        checked <-
            checkAt
                world
                [(finding, unproven), (dropped, proven (quoted "src/a.hs" 2 "x = 1"))]
        checked `shouldBe` [(finding, Right unproven), (dropped, Left NotKept)]

-- | A world with an origin, whose repo neither holds 'unfetched' nor can fetch it.
unfetchable :: IO (IORef World)
unfetchable = do
    world <- newWorld
    modifyIORef'
        world
        (\w -> w {origin = Just "https://github.com/o/r", originShas = []})
    pure world

-- | The verdicts checked at 'unfetched', only 'finding' kept.
checkAt ::
    IORef World ->
    [(FindingId, Verification)] ->
    IO [(FindingId, Either VerifyRefusal Verification)]
checkAt world verdicts =
    inWorld
        world
        ( Shell.checkVerdicts
            unfetched
            Nothing
            []
            (Map.fromList [(finding, kept)])
            verdicts
        )

verdictsUnread :: Shell.VerdictsUnread -> Bool
verdictsUnread (Shell.VerdictsUnread _) = True

unfetched :: Sha
unfetched = Sha (Text.replicate 40 "c")

-- | The verdicts checked at 'atHead' against the base and the diff's files, the finding kept.
check ::
    IORef World ->
    Maybe Branch ->
    [DiffFile] ->
    [(FindingId, Verification)] ->
    IO [(FindingId, Either VerifyRefusal Verification)]
check world base files verdicts =
    inWorld
        world
        (Shell.checkVerdicts atHead base files (Map.fromList [(finding, kept)]) verdicts)

-- | A world whose repo holds 'fileText' at this commit and path.
withFile :: Sha -> Text -> IO (IORef World)
withFile commit file = do
    world <- newWorld
    modifyIORef' world (\w -> w {committed = [((commit, file), fileText)]})
    pure world

fileText :: Text
fileText = Text.unlines ["module A where", "x = 1  ", "y = 2"]

atHead :: Sha
atHead = headOf 0

atBase :: Sha
atBase = Sha (Text.replicate 40 "b")

main' :: Branch
main' = Branch "main"

finding :: FindingId
finding = findingId "1.tests.1"

kept :: Decision
kept = Kept Major (Bug Confirmed)

-- | A Proven Major with a reach, whose fix stands.
proven :: Evidence -> Verification
proven evidence =
    Proven
        Major
        evidence
        (Just (Reach (atLine evidence.path evidence.line :| [])))
        FixKept

removed :: Text -> DiffFile
removed file = DiffFile {path = path file, change = Deleted, filtered = Nothing, hunks = []}
