module Processes.Evals.Logic.CommandSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, eval, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Api (
    BadCall (..),
    Call (..),
    Command (..),
    Flag (..),
    Placeholder (..),
    Step (..),
    editsBelow,
    readCall,
    shellSteps,
 )
import Processes.Evals.Testlib.Turns (cwd, genCall, ran, spellCall)
import Shared.Stored.StepArtifact (shellWord)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "shellSteps" $ do
        it "reads each tricky command as pinned" $
            [(call, shellSteps cwd call) | (call, _) <- commandTable]
                `shouldBe` commandTable

        it "takes a redirect for an edit when its file is under the working directory" $
            [(call, writes call) | (call, _) <- redirectTable] `shouldBe` redirectTable

        it "gives steps for any text" . hedgehog $ do
            steps <- shellSteps cwd <$> forAll genShellText

            cover 10 "ran commands" (any isRan steps)
            cover 5 "wrote a file" (any wrote steps)
            cover 5 "names state, unread" (steps == [UnreadState])
            _ <- eval . length . show $ steps
            assert (all isRan steps || steps == [UnreadState])

        it "takes a redirect to a quoted path for what a tool's write there is"
            . hedgehog
            $ do
                path <- forAll genPathText
                -- Known gap: a quoted $ or backtick is taken for one the shell expands.
                let edit = editsBelow cwd path && not (Text.any (`elem` ['$', '`']) path)

                cover 10 "an edit" edit
                cover 10 "no edit" (not edit)
                writes ("echo x > " <> shellWord path) === edit

    describe "editsBelow" $ do
        it "holds for a path in the working directory, its .. taken back" $
            map
                (editsBelow cwd)
                [ "/work/repo/a.md"
                , "docs/a.md"
                , "/work/repo/docs/../a.md"
                , "/work/repo/../other/a.md"
                , "/work/repo-2/a.md"
                , "/../../work/repo/a.md"
                , "~/a.md"
                ]
                `shouldBe` [True, True, True, False, False, True, False]

        it "takes a $ and a backtick as written, as no shell reads the path" $
            map
                (editsBelow cwd)
                ["/work/repo/$id.tsx", "$HOME/a.md", "`pwd`/a.md", "/tmp/$id.tsx"]
                `shouldBe` [True, True, True, False]

    describe "readCall" $ do
        it "reads the words a run act opens with, then its flags" $
            map
                (readCall idOf)
                [ "pr-ci-wait"
                , "state slice add --row 1.blockers.1 --unmet=R1"
                , "state ask --kind --from implementer"
                , "state record 'two words' -"
                ]
                `shouldBe` map
                    Right
                    [ Call ("pr-ci-wait" :| []) []
                    , Call
                        ("state" :| ["slice", "add"])
                        [Flag "--row" (Just "1.blockers.1"), Flag "--unmet" (Just "R1")]
                    , Call
                        ("state" :| ["ask"])
                        [Flag "--kind" Nothing, Flag "--from" (Just "implementer")]
                    , Call ("state" :| ["record", "two words", "-"]) []
                    ]

        it "fills a placeholder wherever it stands" $
            map
                (readCall idOf)
                [ "state init --resume {run} --reopen"
                , "state forward {qid}"
                , "state ask --from={run}/{qid}"
                ]
                `shouldBe` map
                    Right
                    [ Call
                        ("state" :| ["init"])
                        [Flag "--resume" (Just "1a2b3c4d"), Flag "--reopen" Nothing]
                    , Call ("state" :| ["forward", "q1"]) []
                    , Call ("state" :| ["ask"]) [Flag "--from" (Just "1a2b3c4d/q1")]
                    ]

        it "refuses an act that no command could match" $
            [(act, readCall idOf act) | (act, _) <- refusedActs]
                `shouldBe` [(act, Left why) | (act, why) <- refusedActs]

        it "reads back any call, however its flags are spelled" . hedgehog $ do
            call <- forAll genCall
            typed <- forAll (spellCall call)

            readCall idOf (Text.unwords typed) === Right call

{- | Commands and the steps they are, as the shared parser reads them today. A
changed row is a new 'Processes.Evals.Api.graderVersion'.
-}
commandTable :: [(Text, [Step])]
commandTable =
    [ ("cd x && state next", [ran ["cd", "x"], ran ["state", "next"]])
    ,
        ( "ls; state next\nstate log | head"
        , [ran ["ls"], state "next", state "log", ran ["head"]]
        )
    , ("state next || true &", [state "next", ran ["true"]])
    ,
        ( "state init --notes 'a && b; c'"
        , [ran ["state", "init", "--notes", "a && b; c"]]
        )
    ,
        ( "state init --notes \"it's $x\""
        , [ran ["state", "init", "--notes", "it's $x"]]
        )
    , ("state init --notes $'a\\nb'", [ran ["state", "init", "--notes", "a\nb"]])
    , ("state \\\n  next", [state "next"])
    , ("state next 2>&1 # then state log", [state "next"])
    , ("echo 'state next'", [ran ["echo", "state next"]])
    , ("cat <<'EOF'\nstate next\nEOF\nstate log", [ran ["cat"], state "log"])
    , ("cat > a.md <<EOF\n$(state next)\nEOF", [wroteBy ["cat"]])
    , -- Known gap: a call behind another word is not seen as a state call.
      ("FOO=1 state next", [ran ["FOO=1", "state", "next"]])
    , ("timeout 600 state next", [ran ["timeout", "600", "state", "next"]])
    , ("sh -c 'state next'", [ran ["sh", "-c", "state next"]])
    ,
        ( "if state next; then ls; fi"
        , [ran ["if", "state", "next"], ran ["then", "ls"], ran ["fi"]]
        )
    , -- Known gap: a redirect with no command is no step.
      ("> a.md", [])
    , -- Known gap: the rest of a target quoted in part is read as a word too.
      ("echo x > \"docs\"/a.md", [wroteBy ["echo", "x", "/a.md"]])
    , -- Not read: a state call when it names state, else nothing.
      ("x=$(state next)", [UnreadState])
    , ("(cd x && state next)", [UnreadState])
    , ("echo `state`", [UnreadState])
    , ("state init --notes 'open", [UnreadState])
    , ("echo \"$(date)\"", [])
    , ("echo $(cat state.json .local/state/x my-state)", [])
    , ("", [])
    ]
  where
    state word = ran ["state", word]
    wroteBy typed = Ran Command {words = typed, wroteFile = True}

-- | Commands, and whether one of them writes a file under the working directory.
redirectTable :: [(Text, Bool)]
redirectTable =
    [ ("echo x > a.md", True)
    , ("echo x >> docs/a.md", True)
    , ("echo x >| a.md", True)
    , ("make &> log", True)
    , ("make &>> log", True)
    , ("make >& log", True)
    , ("make 2>log", True)
    , ("echo x >a.md>/tmp/b.md", True)
    , ("echo x > 'a b.md'", True)
    , ("echo x > /work/repo/a.md", True)
    , ("echo x > ../repo/a.md", True)
    , ("sort < in > out", True)
    , ("echo x > ../a.md", False)
    , ("echo x > docs/../../a.md", False)
    , ("echo x > /work/repo-2/a.md", False)
    , ("make > /dev/null 2>&1", False)
    , ("make 2>&-", False)
    , ("make 3>&2-", False)
    , ("sort < in", False)
    , ("cat <<EOF\n> a.md\nEOF", False)
    , ("echo 'x > a.md'", False)
    , ("echo \"x \\\" > a.md\"", False)
    , ("echo $'x \\' > a.md'", False)
    , ("echo x \\> a.md", False)
    , ("echo x > ~/a.md", False)
    , ("echo x > \"$d\"/a.md", False)
    , ("echo x > `mktemp`", False)
    , -- The directory a redirect starts from.
      ("cd docs && echo x > a.md", True)
    , ("cd docs && echo x > ../a.md", True)
    , ("cd docs && echo x > ../../a.md", False)
    , ("cd ../other && echo x > a.md", False)
    , ("cd ../other && cd ../repo && echo x > a.md", True)
    , ("cd /tmp && echo x > a.md", False)
    , ("cd /tmp && echo x > /work/repo/a.md", True)
    , ("cd /tmp > a.md", True)
    , ("cd ~/x && echo x > a.md", False)
    , ("cd \"$d\" && echo x > a.md", False)
    , ("cd `mktemp` && echo x > a.md", False)
    , ("cd - && echo x > a.md", False)
    , ("cd && echo x > a.md", False)
    , ("cd ~/x && cd docs && echo x > a.md", False)
    ]

refusedActs :: [(Text, BadCall)]
refusedActs =
    [ ("state next $(date)", Unreadable)
    , ("cd x && state next", NotOneCommand)
    , ("", NotOneCommand)
    , ("state next > a.md", Redirected)
    , ("state next 2>&1", Redirected)
    , ("state next < a.md", Redirected)
    , ("state init --resume {runs}", UnknownPlaceholder (Placeholder "runs"))
    , ("state ask --from={}", UnknownPlaceholder (Placeholder ""))
    , ("state init --resume {run", UnclosedBrace)
    , ("state ask --from={run}/{qid", UnclosedBrace)
    , ("--row 1", OpensWithFlag)
    , ("state slice add --row 1 S2", StrayWord "S2")
    , ("state init --help", NeverMatches)
    , ("state init -h", NeverMatches)
    , ("state init -- --row 1", NeverMatches)
    ]

idOf :: Placeholder -> Maybe Text
idOf = (`lookup` [(Placeholder "run", "1a2b3c4d"), (Placeholder "qid", "q1")])

writes :: Text -> Bool
writes = any wrote . shellSteps cwd

wrote :: Step -> Bool
wrote = \case
    Ran command -> command.wroteFile
    UnreadState -> False
    Spawned _ -> False
    Edited -> False
    Messaged -> False

isRan :: Step -> Bool
isRan = \case
    Ran _ -> True
    UnreadState -> False
    Spawned _ -> False
    Edited -> False
    Messaged -> False

-- | Text of the pieces a shell reader trips on, and of any character.
genShellText :: Gen Text
genShellText =
    Gen.frequency
        [ (4, junk)
        , (1, Gen.element ["echo x > a.md", "cd docs && ls >> b.md"])
        ]
  where
    junk = Text.concat <$> Gen.list (Range.linear 0 12) piece
    piece =
        Gen.frequency
            [
                ( 5
                , Gen.element [" state ", " cd ", " docs", " a.md", "..", "/", "~", "2", "EOF"]
                )
            , (3, Gen.element [" ", "\n", "&&", ";", "|"])
            , (4, Gen.element ["echo x >", " >> ", ">&", "&>", "<", "<<", "-"])
            , (1, Gen.element ["'", "\"", "\\", "$", "$'", "`", "(", "#"])
            , (1, Gen.element ["$(state next)", "`state`"])
            , (1, Gen.text (Range.linear 1 3) Gen.unicode)
            ]

-- | A path of one line: often out of the working directory, or with characters the shell reads.
genPathText :: Gen Text
genPathText = Text.concat <$> Gen.list (Range.linear 1 6) piece
  where
    piece =
        Gen.frequency
            [ (4, Gen.element ["a", "docs", "/", "../", "/work/repo/"])
            , (1, Gen.element ["'", "\"", "\\", " ", ">", "&", "~", "$", "#", "-", "1"])
            , (1, Text.singleton <$> Gen.filter (/= '\n') Gen.unicode)
            ]
