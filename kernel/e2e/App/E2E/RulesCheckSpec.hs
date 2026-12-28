{- | The built @rules-check@ (@$RULES_CHECK_BIN@) on temp trees, with a fake
@deslop@ on PATH: the real one is in no kernel build. @just architecture@ runs
both together.
-}
module App.E2E.RulesCheckSpec (spec) where

import App.E2E.Effects.TempRepo (commitIn, gitIn, inTree)
import App.E2E.Harness (writeExecutable)
import Data.Foldable (for_)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Stored.StepArtifact (Sha (..))
import System.Directory (removeFile)
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "rules-check" $ do
    bin <- runIO (getEnv "RULES_CHECK_BIN")
    path <- runIO (getEnv "PATH")
    let run command root = runWith bin path [command, root] root
    describe "faults" $ do
        it "exits 0 in silence when each planted fault turns its rule red" $ do
            result <- inTree (ruleSet "../kernel/x.nix") (run "faults")
            result `shouldBe` (ExitSuccess, "", "")
        it "exits 1 and names a fault its rule does not see" $ do
            result <- inTree (ruleSet "../docs/x.nix") (run "faults")
            result
                `shouldBe` (ExitFailure 1, "rules-check: lib-is-low stayed green on + lib/a.nix\n", "")
        it "exits 1 on a fault that only an import Deslop cannot resolve turns red" $ do
            result <- inTree (ruleSet "../kernel/gone.nix") (run "faults")
            result
                `shouldBe` (ExitFailure 1, "rules-check: lib-is-low stayed green on + lib/a.nix\n", "")
        it "exits 1 and names a rule with no fault, in a book of any file name" $ do
            let other = ("deslop/rules/b.yml", bookOf "unproven")
            result <- inTree (other : ruleSet "../kernel/x.nix") (run "faults")
            result
                `shouldBe` (ExitFailure 1, "rules-check: unproven has no planted fault\n", "")
        it "exits 1 and names an id that two books use" $ do
            let other = ("deslop/rules/b.yaml", bookOf "lib-is-low")
            result <- inTree (other : ruleSet "../kernel/x.nix") (run "faults")
            result
                `shouldBe` (ExitFailure 1, "rules-check: lib-is-low is the id of more than one rule\n", "")
        it "exits 1 when the rules do not load" $ do
            (exit, out, _) <- inTree (broken : ruleSet "../kernel/x.nix") (run "faults")
            ( exit
                , "rules-check: \\ESC" `isInfixOf` out
                , "did not load on the unplanted tree" `isInfixOf` out
                )
                `shouldBe` (ExitFailure 1, False, True)
        it "exits 2 on a key given twice, which would hide a rule's first list" $ do
            let twice = ("deslop/rules/b.yaml", "rules: []\nrules: []\n")
            (exit, out, _) <- inTree (twice : ruleSet "../kernel/x.nix") (run "faults")
            (exit, out) `shouldBe` (ExitFailure 2, "")
        it "prints no line that a workflow would read as its command" $ do
            let sly =
                    ( "deslop/faults.yaml"
                    , "tree: {lib/a.nix: []}\nfaults: [{rule: \"x\\n::error::y\\r\", add: {}}]\n"
                    )
            (_, out, _) <- inTree (sly : drop 1 (ruleSet "")) (run "faults")
            filter (not . ("rules-check: " `isPrefixOf`)) (lines out) `shouldBe` []
            out `shouldSatisfy` notElem '\r'
        it "breaks up the older form of a command, which counts anywhere in a line" $ do
            let sly =
                    ( "deslop/faults.yaml"
                    , "tree: {lib/a.nix: []}\nfaults: [{rule: \"###[error]x\", add: {}}]\n"
                    )
            (_, out, _) <- inTree (sly : drop 1 (ruleSet "")) (run "faults")
            out `shouldSatisfy` ("##\\[error]x" `isInfixOf`)
            out `shouldSatisfy` not . ("##[" `isInfixOf`)

    describe "alive" $ do
        it "exits 0 in silence when each pattern names a file git lists" $ do
            result <- inRepo modules (run "alive")
            result `shouldBe` (ExitSuccess, "", "")
        it "exits 1 and names a pattern only an ignored or a deleted file matches" $ do
            result <- inRepo ((".gitignore", "lib/\n") : modules) $ \root -> do
                _ <- gitIn root ["add", "kernel"]
                removeFile (root </> "kernel/x.nix")
                run "alive" root
            result
                `shouldBe` ( ExitFailure 1
                           , "rules-check: lib-is-low: target lib/** names no module\n\
                             \rules-check: lib-is-low: forbids kernel/** names no module\n"
                           , ""
                           )
        it "exits 2 where git lists nothing, as outside a repository" $ do
            (exit, out, _) <- inTree modules (run "alive")
            (exit, out) `shouldBe` (ExitFailure 2, "")

    describe "samples" $ do
        -- The base's samples stand in another folder than HEAD's.
        let sampled path' base new = inTree [] $ \root -> do
                _ <- gitIn root ["init", "--quiet"]
                Sha sha <- commitIn root (golden "old/" "{\"a\":1}\n" "") "base"
                _ <- gitIn root ["rm", "-r", "--quiet", "old"]
                _ <- commitIn root new "head"
                runWith bin path' ["samples", fromMaybe (Text.unpack sha) base] root
            samples = sampled path Nothing
            changed =
                "rules-check: security/pick.final v1: a sample was changed or deleted, \
                \0 of 1 left: {\"a\":1}\n"
        it "exits 0 in silence when each sample stands unchanged in a moved folder" $ do
            result <- samples (golden "new/" "{\"a\":1}\n" "")
            result `shouldBe` (ExitSuccess, "", "")
        it "exits 1 and names a changed sample" $ do
            result <- samples (golden "new/" "{\"a\":2}\n" "")
            result `shouldBe` (ExitFailure 1, changed, "")
        it "exits 1 and names a deleted sample" $ do
            result <- samples (withoutSample "")
            result `shouldBe` (ExitFailure 1, changed, "")
        it "exits 0 and names the version when CHANGELOG.md marks it DROPPED" $ do
            result <-
                samples . withoutSample $
                    "\n## [security/pick.final v1] - 2026-12-28 [DROPPED]\n\nNo row holds it.\n"
            result
                `shouldBe` ( ExitSuccess
                           , "rules-check: security/pick.final v1: skipped, \
                             \CHANGELOG.md marks it DROPPED\n"
                           , ""
                           )
        it "exits 1 when a DROPPED version still has a sample at HEAD" $ do
            result <-
                samples . golden "new/" "{\"a\":2}\n" $
                    "\n## [security/pick.final v1] - 2026-12-28 [DROPPED]\n\nNo row holds it.\n"
            result `shouldBe` (ExitFailure 1, changed, "")
        it "reads a sample whose file name git would quote" $ do
            let cased = "new/golden/events/security/pick.final/v1/caf\233 \"1\".json"
            result <- samples ((cased, "2") : golden "new/" "{\"a\":1}\n" "")
            result `shouldBe` (ExitSuccess, "", "")
        it "exits 2 when HEAD has no CHANGELOG.md" $ do
            (exit, out, err) <-
                samples . filter (not . ("CHANGELOG.md" `isSuffixOf`) . fst) $
                    golden "new/" "1" ""
            (exit, out) `shouldBe` (ExitFailure 2, "")
            err `shouldSatisfy` ("there is no golden/CHANGELOG.md" `isInfixOf`)
        it "exits 2 on a BASE that is no commit, or an option" $
            for_ ["no-such-commit", "--all", ""] $ \base -> do
                (exit, out, _) <- sampled path (Just base) (golden "new/" "1" "")
                (base, exit, out) `shouldBe` (base, ExitFailure 2, "")
        it "exits 2 when git is missing" $ do
            (exit, out, err) <- sampled "" Nothing (golden "new/" "{\"a\":1}\n" "")
            (exit, out) `shouldBe` (ExitFailure 2, "")
            err `shouldSatisfy` ("git" `isInfixOf`)

    it "prints its usage and exits 2 on another command" $ do
        result <- inTree [] (run "prove")
        result
            `shouldBe` (ExitFailure 2, "", "usage: rules-check (faults | alive) DIR | samples BASE\n")
  where
    inRepo files act = inTree files $ \root -> gitIn root ["init", "--quiet"] *> act root
    modules = ("lib/a.nix", "[ ]") : ("kernel/x.nix", "{ }") : ruleSet ""
    broken = ("deslop/rules/b.yaml", "rules: [] # does-not-load\n")

-- | A golden folder below the prefix: one sample of its own, and its CHANGELOG's entries.
golden :: FilePath -> String -> String -> [(FilePath, String)]
golden prefix sample entries =
    [ (prefix <> "golden/events/security/pick.final/v1.json", sample)
    , (prefix <> "golden/event-cases.tsv", "type\tversion\tpayload\na\t1\t{}\n")
    , (prefix <> "golden/CHANGELOG.md", "# Dropped event samples\n" <> entries)
    ]

-- | HEAD's golden folder with another sample in the place of the base's.
withoutSample :: String -> [(FilePath, String)]
withoutSample entries =
    ("new/golden/events/b/v1.json", "1") : drop 1 (golden "new/" "" entries)

-- | Runs the program in this directory, with the fake @deslop@ before this PATH.
runWith ::
    FilePath -> String -> [String] -> FilePath -> IO (ExitCode, String, String)
runWith bin path args root = inTree [] $ \tools -> do
    writeExecutable (tools </> "deslop") fakeDeslop
    env <- getEnvironment
    readCreateProcessWithExitCode
        (proc bin args)
            { cwd = Just root
            , env =
                Just $
                    ("PATH", tools <> ":" <> path)
                        : ("GIT_CEILING_DIRECTORIES", root </> "..")
                        : filter ((`notElem` ["PATH", "GIT_CEILING_DIRECTORIES"]) . fst) env
            }
        ""

-- | One rule, and one fault that makes @lib/a.nix@ import this.
ruleSet :: Text -> [(FilePath, Text)]
ruleSet imported =
    [
        ( "deslop/faults.yaml"
        , "tree: {lib/a.nix: [], kernel/x.nix: [], docs/x.nix: []}\nfaults: [{rule: lib-is-low, add: {lib/a.nix: ["
            <> imported
            <> "]}}]\n"
        )
    , ("deslop/rules/a.yaml", bookOf "lib-is-low")
    ]

-- | A book of one rule with this id: @lib@ imports nothing of @kernel@.
bookOf :: Text -> Text
bookOf rule =
    Text.unlines
        [ "id: book"
        , "rules:"
        , "  - id: " <> rule
        , "    target: \"lib/**\""
        , "    exclude: [\"kernel/**\"]"
        , "    forbids: [{import: \"kernel/**\"}]"
        ]

{- | Deslop 0.13.0 as the checks see it: the verdict on stdout, the findings on
stderr behind a colour, and no verdict for a book that does not load. It knows
the rule of 'ruleSet', an import of a file that is not there, which it reports as
unresolved, and a book that wants a module that is not there, where a target is
a folder.
-}
fakeDeslop :: String
fakeDeslop =
    unlines
        [ "#!/bin/sh"
        , "cd \"$2\" || exit 1"
        , "printf '\\033[94;1mChecking project: x\\n\\033[0m'"
        , "if grep -q does-not-load deslop/rules/*; then"
        , "  printf '\\033[31mError: Could not load 1 rulebook.\\033[0m\\n' >&2; exit 1"
        , "fi"
        , "red=0"
        , "finding() { red=1; printf '\\033[31m# book#%s#%s\\nFIX: f\\033[0m\\n' \"$1\" \"$2\" >&2; }"
        , "if [ -e deslop/rules/alive.yaml ]; then"
        , "  id=; while read -r key value rest; do"
        , "    [ \"$key\" = - ] && key=$value value=$rest"
        , "    case \"$key\" in"
        , "      id:) id=$value ;;"
        , "      target:) dir=${value%/\\*\\*}; [ -d \"$dir\" ] && finding \"$id\" \"$dir\" ;;"
        , "    esac"
        , "  done < deslop/rules/alive.yaml"
        , "else"
        , "  for import in $(grep -o '\\.\\./[^ ]*' lib/a.nix); do"
        , "    if [ ! -e \"lib/$import\" ]; then finding lib-is-low \"lib/a.nix#unresolved#$import\""
        , "    else case \"$import\" in ../kernel/*) finding lib-is-low lib/a.nix ;; esac; fi"
        , "  done"
        , "fi"
        , "printf 'Checked 2 modules enforcing 1 rule in 1ms\\n'"
        , "exit $red"
        ]
