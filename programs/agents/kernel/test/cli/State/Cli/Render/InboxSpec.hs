-- | What a watch prints of each item, and what its help says of each kind.
module State.Cli.Render.InboxSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Render.Inbox (help, wake)
import State.FlowName (FlowName (ArchitectFlow, ReviewFlow))
import State.Golden (golden)
import State.Protocol.Inbox (Item (..), Presence (..), openAt)
import State.Protocol.InboxGen
import State.Protocol.LineageGen
import State.Protocol.Pull (PullState (Conflicting))
import State.Protocol.Snapshot (PullRow (..))
import State.Protocol.Waiting (
    Ending (..),
    OpenQuestion (..),
    OverRun (OverRun),
    Root (..),
 )
import State.Run.Ask (Kind (..), QId (..), Question (..))
import State.Run.Event (SessionId (..))
import State.Run.EventGen (run)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "State.Cli.Render.Inbox" $ do
    it "prints each kind with what chief needs to act on it" $
        golden "inbox/wake.txt" (wakeOf samples)

    it "says in the help what to do about each kind" $
        golden "inbox/help.txt" (Text.unlines help)

    it "offers to close a stopped architect alone, and to revive no stopped run" $
        map
            (offers . stoppedRun)
            [r1, r1 {flow = ArchitectFlow}]
            `shouldBe` [["chief seen"], ["chief seen", "chief archive"]]

    it
        "tells the agent of a PR, revives it once its session is gone, and starts a round once its run is over"
        $ [ offers (PullItem (row Conflicting) {ending} seen)
          | (ending, seen) <-
                [ (Nothing, Idle Nothing)
                , (Just EndFinished, Idle Nothing)
                , (Nothing, NotSeen)
                , (Just EndFinished, NotSeen)
                ]
          ]
            `shouldBe` [ ["chief tell"]
                       , ["chief tell"]
                       , ["chief start revive"]
                       , ["chief start round"]
                       ]

    it "offers no revive of a lost review, which no lead resumes" $
        [offers (LostLead r1 {flow} 3 True) | flow <- [r1.flow, ReviewFlow]]
            `shouldBe` [["chief start revive"], ["chief seen"]]

    it "offers an answer on proof only for a kind proof may answer" $
        [kind | kind <- [minBound ..], "chief answer" `elem` offers (asks kind)]
            `shouldBe` [Pick, Design, Scope, Confirm]
  where
    stoppedRun root = OverItem (OverRun root Nothing EndStopped) 3 NotSeen
    asks kind =
        let open = openQuestion (QId run 3) Nothing
         in QuestionItem open {question = open.question {kind}}

wakeOf :: [Item] -> Text
wakeOf = wake . openAt (at 9) (SessionId "chief") []

-- | The commands an item's first line offers.
offers :: Item -> [Text]
offers item =
    [ command
    | command <-
        [ "chief seen"
        , "chief tell"
        , "chief answer"
        , "chief archive"
        , "chief start revive"
        , "chief start round"
        ]
    , (command <> " ") `Text.isInfixOf` Text.takeWhile (/= '\n') (wakeOf [item])
    ]
