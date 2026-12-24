{- | @state chief start new@ over the doubles: the JSON it prints and the
worktree it places, a retry, and each refusal, which makes nothing.
-}
module State.Cli.Shell.ChiefStartSpec (spec) where

import Data.Aeson (
    FromJSON,
    Key,
    Value (Null),
    decodeStrict,
    object,
    withObject,
    (.:),
    (.=),
 )
import Data.Aeson.Types (parseMaybe)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Doubles.Git (Checkouts (..))
import Effects.Git (HeadAt (..), LockReason (..))
import Hedgehog (annotateShow, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Cli.Route (Segment (..), segments)
import State.Cli.Shell.World
import State.Protocol.ChiefStart (
    Role (EngineerRole),
    leadOf,
    newPrompt,
    promptText,
 )
import State.Run.Event (Branch (..), SessionId (..), parseVerbatim)
import State.Run.EventGen (genEventRef)
import State.Step.Artifact (Repo (..))
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "state chief start over the doubles" $ do
    before newWorld $ do
        describe "state chief start new" $ do
            it
                "cuts the branch into a locked worktree and prints the start as one JSON line"
                $ \world -> do
                    brief <- briefed world

                    ran <- state world (newOf brief)

                    (ran.code, length ran.out, decodeStrict ran.stdout, ran.err)
                        `shouldBe` ( 0
                                   , 1
                                   , Just
                                        ( object
                                            [ "session" .= firstSession
                                            , "title" .= ("fix it" :: Text)
                                            , "repo" .= ("acme/widget" :: Text)
                                            , "worktree" .= leftover
                                            , "prompt"
                                                .= ( "/engineer\nBase: main\nFuel: low\n\
                                                     \state init --notes /tmp/engineer-acme-widget-fix-a-00010203/"
                                                        <> " --goal 'fix the parser'\n\
                                                           \Your brief, to read before you plan: state artifact show "
                                                        <> brief
                                                   )
                                            , "dead" .= ([] :: [Text])
                                            , "tmux_gone" .= ([] :: [Text])
                                            , "case"
                                                .= object
                                                    ["kind" .= ("launch" :: Text), "branch" .= ("fix/a" :: Text)]
                                            ]
                                        )
                                   , []
                                   )
                    placed <- made world
                    placed
                        `shouldBe` ( [Text.unpack leftover]
                                   , Checkouts
                                        { heads = Map.singleton (Text.unpack leftover) (OnBranch (Branch "fix/a"))
                                        , locks = Map.singleton (Text.unpack leftover) (LockReason "chief")
                                        , branches = [Branch "fix/a"]
                                        }
                                   )

            it "places it under the main checkout from another worktree's directory" $ \world -> do
                brief <- briefed world
                addWorktree world "/other"

                ran <- state world (replacing "--repo" "/other" (newOf brief))

                printed "worktree" ran `shouldBe` Just leftover

            it
                "goes on with a leftover no run started in, naming the session of that start as dead"
                $ \world -> do
                    brief <- briefed world
                    _ <- succeeded =<< state world (newOf brief)
                    _ <- succeeded =<< state world (launchOf "s7")
                    before' <- made world

                    again <- state world (newOf brief)

                    after' <- made world
                    (printed "worktree" again, printed "dead" again, after')
                        `shouldBe` (Just leftover, Just ["s7" :: Text], before')

            it "names the session an earlier chief's run launched there too" $ \world -> do
                brief <- briefed world
                _ <- succeeded =<< state world (newOf brief)
                _ <- succeeded =<< state world (launchOf "s7")
                addWorktree world "/other"
                cdInto world "/other"
                second <- startedIn world ["--flow", "fleet", "--notes", "/second"]
                exported world "STATE_SESSION" "s2"
                takenOverBy world "s2" Null second

                again <- state world (newOf brief)

                printed "dead" again `shouldBe` Just ["s7" :: Text]

            it "refuses a leftover once a run started there" $ \world -> do
                brief <- briefed world
                _ <- succeeded =<< state world (newOf brief)
                cdInto world (Text.unpack leftover)
                run <- startedIn world ["--notes", "/theirs"]
                cdInto world "/work"

                refusedMakingNothing world (newOf brief) $
                    "worktree "
                        <> leftover
                        <> " - run "
                        <> run
                        <> " started there: name another branch"

            it "refuses a leftover once its session started a run elsewhere" $ \world -> do
                brief <- briefed world
                _ <- succeeded =<< state world (newOf brief)
                _ <- succeeded =<< state world (launchOf "s7")
                addWorktree world "/other"
                cdInto world "/other"
                exported world "STATE_SESSION" "s7"
                run <- startedIn world ["--notes", "/theirs"]
                exported world "STATE_SESSION" "s1"
                cdInto world "/work"

                refusedMakingNothing world (newOf brief) $
                    "worktree "
                        <> leftover
                        <> " - run "
                        <> run
                        <> " started there: name another branch"

            it "refuses a caller that is not chief as check does, making nothing" $ \world -> do
                brief <- briefed world
                exported world "STATE_SESSION" "s2"
                before' <- made world

                checked <- refusal world "" ["chief", "check"]
                refused <- refusal world "" (newOf brief)

                after' <- made world
                (refused, after') `shouldBe` (checked, before')

            it "refuses a brief that is no stored artifact" $ \world -> do
                brief <- briefed world
                before' <- made world
                let started = Text.takeWhile (/= ':') brief <> ":1"

                shown <- state world ["artifact", "show", started]
                refused <- state world (newOf started)

                after' <- made world
                ( refused.code
                    , map (Text.replace "state chief" "state artifact") refused.err
                    , after'
                    )
                    `shouldBe` (shown.code, shown.err, before')

            for_
                [
                    ( "a branch in another worktree"
                    , replacing "--branch" "feat"
                    , "--branch feat - it exists, in the worktree /work: name a new one"
                    )
                ,
                    ( "a branch on origin"
                    , replacing "--branch" "main"
                    , "--branch main - it exists, here or on origin: name a new one"
                    )
                ,
                    ( "a branch git refuses"
                    , replacing "--branch" "a b"
                    , "--branch a b - git takes no such branch name"
                    )
                ,
                    ( "a base git refuses"
                    , replacing "--base" "a b"
                    , "--base a b - git takes no such branch name"
                    )
                ,
                    ( "a repository that is not there"
                    , replacing "--repo" "/none"
                    , "--repo /none - no such directory"
                    )
                ,
                    ( "a relative repository"
                    , replacing "--repo" "work"
                    , "--repo work - it is the absolute path of a directory in the repository"
                    )
                ,
                    ( "another role"
                    , replacing "--role" "fleet"
                    , "--role fleet - a role is one of engineer|10x-engineer|architect"
                    )
                ,
                    ( "another Fuel"
                    , replacing "--fuel" "none"
                    , "--fuel none - Fuel is one of low|balanced|max"
                    )
                ,
                    ( "a Fuel for the 10x engineer"
                    , replacing "--role" "10x-engineer"
                    , "--fuel with --role 10x-engineer - its Fuel is always max: leave --fuel out"
                    )
                ,
                    ( "a title tmux would cut"
                    , replacing "--title" "fix;"
                    , "--title fix; - a title is one line, not blank, with no - at its start and no ; at its end"
                    )
                ,
                    ( "a brief that is no artifact's name"
                    , replacing "--brief" "plan.md"
                    , "--brief plan.md - a brief is an artifact, <run>:<seq>, as state artifact printed it"
                    )
                ,
                    ( "a blank goal"
                    , replacing "--goal" " "
                    , "--goal - the goal is the user's words: one character at least that is no space"
                    )
                ]
                $ \(name, with, said) ->
                    it ("refuses " <> name) $ \world -> do
                        brief <- briefed world

                        refusedMakingNothing world (with (newOf brief)) said

            it "refuses a goal that makes the prompt too long" $ \world -> do
                brief <- briefed world
                before' <- made world

                (said, _) <-
                    refusal world "" (replacing "--goal" (Text.replicate 12000 "a") (newOf brief))

                after' <- made world
                said
                    `shouldSatisfy` ("state chief: --goal - the prompt would be 12" `Text.isPrefixOf`)
                after' `shouldBe` before'

            it "refuses a path something is at" $ \world -> do
                brief <- briefed world
                putFile world (Text.unpack leftover) "mine"

                refusedMakingNothing world (newOf brief) $
                    "worktree " <> leftover <> " - something is there already: name another branch"

            it "refuses a repository with no GitHub origin" $ \world -> do
                brief <- briefed world
                modifyIORef' world (\w -> w {origin = Nothing})

                refusedMakingNothing
                    world
                    (newOf brief)
                    "--repo /work - its origin is no GitHub repository"

            it "refuses a repository with no main checkout" $ \world -> do
                brief <- briefed world
                modifyIORef' world (\w -> w {gitDir = Right "/work/widget.git"})

                refusedMakingNothing
                    world
                    (newOf brief)
                    "--repo /work - its repository has no main checkout to place a worktree under"

            it "fails with git's words, exit 1, on a base origin lacks" $ \world -> do
                brief <- briefed world
                before' <- made world

                ran <- state world (replacing "--base" "gone" (newOf brief))

                after' <- made world
                (ran.code, ran.err, after')
                    `shouldBe` ( 1
                               ,
                                   [ "state chief: worktree "
                                        <> leftover
                                        <> " - git fetch origin: fatal: couldn't find remote ref refs/heads/gone"
                                   , "fix: fix what git says, then run the same command again"
                                   ]
                               , before'
                               )

        describe "its help" $
            for_ [["start", "--help"], ["start", "new", "--help"]] $ \asked ->
                it ("prints on stdout, exit 0: " <> Text.unpack (Text.unwords asked)) $ \world -> do
                    ran <- state world ("chief" : asked)

                    ( ran.code
                        , map (Text.isPrefixOf "Usage: state chief start") (take 1 ran.out)
                        , ran.err
                        )
                        `shouldBe` (0, [True], [])

    describe "the engineer's prompt" $
        it "gives_its_shell_the_goal_word_for_word" . hedgehog $ do
            words' <-
                forAll
                    ( Gen.text
                        (Range.linear 0 20)
                        (Gen.choice [Gen.unicode, Gen.element ("\n'\"\\$; " :: String)])
                    )
            brief <- forAll genEventRef
            let goal = "a" <> words'
                prompt =
                    newPrompt
                        (SessionId firstSession)
                        (Repo "acme" "widget")
                        (Branch "main")
                        (Branch "fix/a")
                        (either (error . show) id (leadOf EngineerRole Nothing))
                        brief
                        (fromJust (parseVerbatim goal))
                initLines =
                    [ line
                    | Right text <- [promptText <$> prompt]
                    , line <- Text.lines text
                    , "state init " `Text.isPrefixOf` line
                    ]
            annotateShow initLines
            map (fmap (map (.tokens)) . segments) initLines
                === [ Just
                        [
                            [ "state"
                            , "init"
                            , "--notes"
                            , "/tmp/engineer-acme-widget-fix-a-00010203/"
                            , "--goal"
                            , goal
                            ]
                        ]
                    ]

-- | A call refused, exit 2, with these words after its name, that git made nothing for.
refusedMakingNothing :: IORef World -> [Text] -> Text -> IO ()
refusedMakingNothing world argv said = do
    before' <- made world
    refused <- refusal world "" argv
    refused `shouldBe` ("state chief: " <> said, ["chief start new --help"])
    made world `shouldReturn` before'

-- | The worktrees git has, and what they are on, locked by, and the branches.
made :: IORef World -> IO ([FilePath], Checkouts)
made world = (\w -> (w.others, w.checkouts)) <$> readIORef world

-- | One key of the JSON a start printed.
printed :: (FromJSON a) => Key -> Ran -> Maybe a
printed key ran = decodeStrict ran.stdout >>= parseMaybe (withObject "start" (.: key))

{- | Session @s1@ leading a fleet run in acme/widget with its brief registered:
the brief's @<run>:<seq>@. The next session minted is 'firstSession'.
-}
briefed :: IORef World -> IO Text
briefed world = do
    withOrigin world "https://github.com/acme/widget.git"
    sessionExported world
    run <- startedIn world ["--flow", "fleet"]
    takenOverBy world "s1" Null run
    putFile world "/work/brief.md" "the brief\n"
    said <-
        succeeded
            =<< state world ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    modifyIORef' world (\w -> w {entropy = cycle [0 .. 255]})
    case Text.words (Text.unlines said) of
        "artifact" : brief : _ -> pure brief
        _ -> fail ("no artifact line: " <> show said)

-- | A version 4 UUID of the world's first 16 bytes of entropy.
firstSession :: Text
firstSession = "00010203-0405-4607-8809-0a0b0c0d0e0f"

-- | Where 'newOf' places its worktree.
leftover :: Text
leftover = "/work/.claude/worktrees/chief-fix-a"

newOf :: Text -> [Text]
newOf brief =
    [ "chief"
    , "start"
    , "new"
    , "--repo"
    , "/work"
    , "--base"
    , "main"
    , "--branch"
    , "fix/a"
    ]
        <> ["--role", "engineer", "--title", "fix it", "--brief", brief]
        <> ["--goal", "fix the parser", "--fuel", "low"]

-- | The launch of 'newOf' logged as this session's.
launchOf :: Text -> [Text]
launchOf session =
    [ "chief"
    , "launched"
    , "--repo"
    , "acme/widget"
    , "--worktree"
    , leftover
    , "--branch"
    , "fix/a"
    ]
        <> ["--title", "fix it", "--session", session]
