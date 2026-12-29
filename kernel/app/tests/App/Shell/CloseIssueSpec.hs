{- | @state chief close-issue@ over the doubles: whose word it needs, what
GitHub holds after it, and what it says when GitHub does not follow.
-}
module App.Shell.CloseIssueSpec (spec) where

import App.Testlib.ChiefWorld (deeds)
import App.Testlib.World
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Chief.Data.Stored.Event (Deed (IssueClosed))
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
import Shared.Stored.StepArtifact (Branch (..), Repo (..), Url (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Doubles.Github (
    Entry (..),
    Fault (..),
    OnClose (..),
    Pull (..),
    PullState (..),
    Tracked (..),
    Tracker (..),
    noTracker,
    openIssue,
 )
import Shared.Testlib.Spelled (httpStatus)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state chief close-issue over the doubles" $ before trackedWorld $ do
    for_
        [ (["--reason", "completed"], ("COMPLETED", Nothing))
        , (["--reason", "not_planned"], ("NOT_PLANNED", Nothing))
        , (["--duplicate-of", "7"], ("DUPLICATE", Just 7))
        ]
        $ \(reason, closedAs) ->
            it ("closes with one public line: " <> Text.unpack (Text.unwords reason)) $ \world -> do
                told world "close the stale issues in acme/widget"

                ran <- state world (closing "acme/widget#12" reason)

                issue <- entryAt world 12
                (ran.code, ran.out, issue)
                    `shouldBe` ( 0
                               , ["acme/widget#12 is closed, its reason posted"]
                               , Just (AnIssue open {closedAs = Just closedAs, comments = [line]})
                               )

    for_ [("posted", [], 0), ("refused", [Just forbids], 1)] $ \(comment, faults, code) ->
        it ("logs the close in chief's run, its comment " <> comment) $ \world -> do
            told world "acme/widget"
            tracking world (\t -> t {faults})

            ran <- state world closing12

            did <- deeds world
            (ran.code, did)
                `shouldBe` (code, [IssueClosed (Url "https://github.com/acme/widget/issues/12")])

    it "posts no second line for a closed issue, and succeeds" $ \world -> do
        told world "acme/widget"
        succeeds world closing12
        once <- entryAt world 12

        again <- called world closing12

        twice <- entryAt world 12
        (again, twice)
            `shouldBe` (["acme/widget#12 is already closed: nothing posted"], once)

    describe "whose word it needs" $ do
        it "refuses a repository no instruction names, asking for the user's word" $ \world -> do
            run <- chiefOf world
            succeeds
                world
                ["record", "instructed", "rule", "close issues in acme/widget-old"]

            refused <- refusal world "" closing12

            issue <- entryAt world 12
            (refused, issue)
                `shouldBe` (
                               ( "state chief: repo acme/widget - no instruction in force in run "
                                    <> run
                                    <> " names it: ask the user which repository, record the answer, then run this again"
                               ,
                                   [ "state record instructed permission '<the user's words, which name acme/widget>'"
                                   ]
                               )
                           , Just (AnIssue open)
                           )

        it "refuses once the instruction that named it is replaced" $ \world -> do
            told world "acme/widget"
            seq' <- length <$> loggedEvents world
            succeeds
                world
                ["record", "instructed", "permission", "none", "--replaces", tshow seq']

            (said, _) <- refusal world "" closing12

            Text.takeWhile (/= '-') said `shouldBe` "state chief: repo acme/widget "

        it "takes no word from the autonomous mode's line, which permits answers only" $ \world -> do
            _ <- chiefOf world
            succeeds world ["chief", "autonomous", "on", "go on alone in acme/widget"]

            (said, _) <- refusal world "" closing12

            Text.takeWhile (/= '-') said `shouldBe` "state chief: repo acme/widget "

        it "refuses who is not chief as check does, before it reads GitHub" $ \world -> do
            told world "acme/widget"
            run <- runOf world
            takenOverBy world "s2" Null run
            -- Its tracker gone, a read would be another refusal.
            tracking world (const noTracker)

            checked <- refusal world "" ["chief", "check"]
            refused <- refusal world "" closing12

            refused `shouldBe` checked

    describe "what it refuses to close" $ do
        for_
            [ ("a pull request", entry pull, "it is a pull request, not an issue")
            , ("a missing number", \t -> t {entries = Map.empty}, "it does not exist")
            ,
                ( "a renamed repository"
                , \t ->
                    entry
                        (openIssue gadget)
                        t {repo = gadget, formerly = [widget]}
                , "GitHub shows this account no repository of that name, or it was renamed"
                )
            ,
                ( "an issue that moved"
                , entry (AnIssue open {home = gadget})
                , "it moved to acme/gadget"
                )
            ,
                ( "an archived repository's"
                , \t -> t {archived = True}
                , "its repository is archived, so GitHub takes no change"
                )
            ,
                ( "one the account may not close"
                , entry (AnIssue open {mayClose = False})
                , "this GitHub account may not close it"
                )
            ]
            $ \(what, change, why) -> it what $ \world -> do
                told world "acme/widget"
                tracking world change
                before' <- (.entries) <$> tracker' world

                (said, _) <- refusal world "" closing12

                after' <- (.entries) <$> tracker' world
                (said, after') `shouldBe` ("state chief: acme/widget#12 - " <> why, before')

        for_ [("8", "it is a pull request, not an issue"), ("99", "it does not exist")] $ \(target, why) ->
            it ("a duplicate of a target that is none: " <> Text.unpack target) $ \world -> do
                told world "acme/widget"

                (said, _) <-
                    refusal world "" (closing "acme/widget#12" ["--duplicate-of", target])

                issue <- entryAt world 12
                (said, issue)
                    `shouldBe` ("state chief: acme/widget#" <> target <> " - " <> why, Just (AnIssue open))

    describe "when GitHub does not follow" $ do
        it "posts nothing when GitHub refuses the close" $ \world -> do
            told world "acme/widget"
            tracking world (\t -> t {onClose = RefusesClose "no close today"})

            ran <- state world closing12

            issue <- entryAt world 12
            (ran.code, take 1 ran.err, issue)
                `shouldBe` ( 1
                           , ["state chief: acme/widget#12 - not closed: no close today"]
                           , Just (AnIssue open)
                           )

        for_
            [
                ( "the close"
                , \t -> t {onClose = ClosesUnheard}
                , "it may be closed, no comment posted: gh api graphql: no reply in 10 s"
                , "only if it is closed: else run the close again"
                , []
                )
            ,
                ( "a refused comment"
                , \t -> t {faults = [Just forbids]}
                , "closed, comment not posted: HTTP 403"
                , "posts it"
                , []
                )
            ,
                ( "the comment"
                , \t -> t {faults = [Just LandsUnheard]}
                , "closed, comment perhaps not posted: no reply in time"
                , "only if the issue does not show it yet"
                , [line]
                )
            ]
            $ \(what, change, why, when', posted) ->
                it ("fails with the line to post by hand, unheard or refused: " <> what) $ \world -> do
                    told world "acme/widget"
                    tracking world change

                    ran <- state world closing12

                    issue <- entryAt world 12
                    (ran.code, ran.err, issue)
                        `shouldBe` ( 1
                                   ,
                                       [ "state chief: acme/widget#12 - " <> why
                                       , "fix: gh issue comment 12 --repo acme/widget --body '"
                                            <> line
                                            <> "'  # "
                                            <> when'
                                       ]
                                   , Just (AnIssue open {closedAs = Just ("COMPLETED", Nothing), comments = posted})
                                   )

    describe "its grammar"
        $ for_
            [
                ( closing "acme/widget" done
                , "issue acme/widget - an issue is <owner>/<name>#<number>"
                )
            ,
                ( closing "acme/widget#12" ["--reason", "done"]
                , "--reason done - one of completed|not_planned"
                )
            ,
                ( closing "acme/widget#12" ["--duplicate-of", "x"]
                , "--duplicate-of x - an issue's number, from 1"
                )
            ,
                ( closing "acme/widget#12" ["--duplicate-of", "12"]
                , "--duplicate-of the issue itself, acme/widget#12 - a duplicate names another issue"
                )
            , (closingFor " " "acme/widget#12" done, "--why   - one line, not blank")
            ]
        $ \(argv, said) -> it ("refuses " <> Text.unpack said) $ \world -> do
            told world "acme/widget"

            refused <- refusal world "" argv

            refused `shouldBe` ("state chief: " <> said, ["state chief close-issue --help"])

-- | A world whose GitHub holds acme/widget: issues 12 and 7 open, 8 a pull request.
trackedWorld :: IO (IORef World)
trackedWorld = do
    world <- newWorld
    tracking world $ \t ->
        t
            { repo = widget
            , entries =
                Map.fromList [(7, openIssue widget), (8, pull), (12, openIssue widget)]
            }
    pure world

widget :: Repo
widget = Repo "acme" "widget"

gadget :: Repo
gadget = Repo "acme" "gadget"

open :: Tracked
open = Tracked {closedAs = Nothing, mayClose = True, home = widget, comments = []}

pull :: Entry
pull =
    APullRequest
        Pull
            { state = PullOpen
            , title = "Fix the widget"
            , body = Nothing
            , head = Branch "fix"
            , base = Branch "main"
            , draft = False
            }

-- | GitHub refuses the POST, HTTP 403.
forbids :: Fault
forbids = AnswersWith . Responded $ RestResponse (httpStatus 403) (headers []) "{}"

tracking :: IORef World -> (Tracker -> Tracker) -> IO ()
tracking world change = modifyIORef' world (\w -> w {tracker = change w.tracker})

tracker' :: IORef World -> IO Tracker
tracker' world = (.tracker) <$> readIORef world

entryAt :: IORef World -> Int -> IO (Maybe Entry)
entryAt world number = Map.lookup (fromIntegral number) . (.entries) <$> tracker' world

-- | Issue 12 is this instead.
entry :: Entry -> Tracker -> Tracker
entry new t = t {entries = Map.insert 12 new t.entries}

-- | Session s1 leads as chief, and the user told it this.
told :: IORef World -> Text -> IO ()
told world words' = do
    _ <- chiefOf world
    succeeds world ["record", "instructed", "permission", words']

closing12 :: [Text]
closing12 = closing "acme/widget#12" done

done :: [Text]
done = ["--reason", "completed"]

closing :: Text -> [Text] -> [Text]
closing = closingFor "Fixed in 1.2."

closingFor :: Text -> Text -> [Text] -> [Text]
closingFor why issue reason = ["chief", "close-issue", issue] <> reason <> ["--why", why]

line :: Text
line = "\x1F916 Posted by an AI agent. No human has read it yet. Fixed in 1.2."
