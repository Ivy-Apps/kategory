{- | The built @rules-check@ (@$RULES_CHECK_BIN@) on temp trees, with a fake
@deslop@ on PATH: the real one is in no kernel build. @just architecture@ runs
both together.
-}
module App.E2E.RulesCheckSpec (spec) where

import App.E2E.Effects.TempRepo (gitIn, inTree)
import Data.List (isInfixOf, isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Directory (
    getPermissions,
    removeFile,
    setOwnerExecutable,
    setPermissions,
 )
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "rules-check" $ do
    bin <- runIO (getEnv "RULES_CHECK_BIN")
    let run = runWith bin
    describe "faults" $ do
        it "exits 0 in silence when each planted fault turns its rule red" $ do
            result <- inTree (ruleSet "../kernel/x.nix") (run "faults")
            result `shouldBe` (ExitSuccess, "", "")
        it "exits 1 and names a fault its rule does not see" $ do
            result <- inTree (ruleSet "../docs/x.nix") (run "faults")
            result
                `shouldBe` (ExitFailure 1, "rules-check: lib-is-low stayed green on + lib/a.nix\n", "")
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

    it "prints its usage and exits 2 on another command" $ do
        result <- inTree [] (run "prove")
        result
            `shouldBe` (ExitFailure 2, "", "usage: rules-check (faults | alive) DIR\n")
  where
    inRepo files act = inTree files $ \root -> gitIn root ["init", "--quiet"] *> act root
    modules = ("lib/a.nix", "[ ]") : ("kernel/x.nix", "{ }") : ruleSet ""
    broken = ("deslop/rules/b.yaml", "rules: [] # does-not-load\n")

runWith :: FilePath -> String -> FilePath -> IO (ExitCode, String, String)
runWith bin command root = inTree [("deslop", fakeDeslop)] $ \tools -> do
    let fake = tools </> "deslop"
    setPermissions fake . setOwnerExecutable True =<< getPermissions fake
    env <- getEnvironment
    path <- getEnv "PATH"
    readCreateProcessWithExitCode
        (proc bin [command, root])
            { env =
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
        , "tree: {lib/a.nix: [], kernel/x.nix: []}\nfaults: [{rule: lib-is-low, add: {lib/a.nix: ["
            <> imported
            <> "]}}]\n"
        )
    ,
        ( "deslop/rules/a.yaml"
        , Text.unlines
            [ "id: book"
            , "rules:"
            , "  - id: lib-is-low"
            , "    target: \"lib/**\""
            , "    exclude: [\"kernel/**\"]"
            , "    forbids: [{import: \"kernel/**\"}]"
            ]
        )
    ]

{- | Deslop 0.13.0 as the checks see it: the verdict on stdout, the findings on
stderr behind a colour, and no verdict for a book that does not load. It knows
the rule of 'ruleSet', and a book that wants a module that is not there, where a
target is a folder.
-}
fakeDeslop :: Text
fakeDeslop =
    Text.unlines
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
        , "elif grep -q kernel lib/a.nix; then finding lib-is-low lib/a.nix; fi"
        , "printf 'Checked 2 modules enforcing 1 rule in 1ms\\n'"
        , "exit $red"
        ]
