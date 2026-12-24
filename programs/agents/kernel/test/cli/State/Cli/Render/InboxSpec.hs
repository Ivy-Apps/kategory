-- | What a watch prints of each item, and what its help says of each kind.
module State.Cli.Render.InboxSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Render.Inbox (help, wake)
import State.Golden (golden)
import State.Protocol.Inbox (
    Answerer (..),
    Item (..),
    MayRevive (..),
    Presence (..),
    Silence (StillSixHours),
    openAt,
 )
import State.Protocol.InboxGen
import State.Protocol.LineageGen
import State.Protocol.LiveSessions (Activity (Asking))
import State.Protocol.Pull (PullState (ChecksRunning, Conflicting))
import State.Protocol.Snapshot (PullRow (..))
import State.Protocol.Waiting (
    Ending (..),
    OverRun (OverRun),
 )
import State.Run.Ask (QId (..))
import State.Run.Event (SessionId (..))
import State.Run.EventGen (run)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "State.Cli.Render.Inbox" $ do
    it "prints each kind with what chief needs to act on it" $
        golden "inbox/wake.txt" (wakeOf samples)

    it "says in the help what to do about each kind" $
        golden "inbox/help.txt" (Text.unlines help)

    it
        "offers to archive only a run its gate takes, a stopped one on the user's word"
        $ [ offers (item archivable)
          | item <-
                [ OverItem (OverRun r1 Nothing EndStopped) 3 NotSeen
                , QuietItem r1 StillSixHours (at 4) (Idle Nothing)
                ]
          , archivable <- [False, True]
          ]
            `shouldBe` [ ["chief seen"]
                       , ["chief seen", "chief archive"]
                       , ["chief seen", "chief tell"]
                       , ["chief tell", "chief archive"]
                       ]

    it "says how a PR goes on: a message, a revive, a round, or the user" $
        [ (ending, seen, offers (item seen OnChiefsWord), offers (item seen OnUsersWord))
        | ending <- [Nothing, Just EndFinished, Just EndStopped]
        , seen <- [Idle Nothing, NotSeen]
        , item <-
            [PullItem (row Conflicting) {ending}, SlowCheck (row ChecksRunning) {ending}]
        ]
            `shouldBe` [ (ending, seen, launched, other)
                       | (ending, seen, launched, other) <-
                            [ (Nothing, Idle Nothing, ["chief tell"], ["chief tell"])
                            ,
                                ( Nothing
                                , NotSeen
                                , ["chief start revive"]
                                , ["chief seen", "chief start revive"]
                                )
                            ,
                                ( Just EndFinished
                                , Idle Nothing
                                , ["chief start round"]
                                , ["chief start round"]
                                )
                            , (Just EndFinished, NotSeen, ["chief start round"], ["chief start round"])
                            , (Just EndStopped, Idle Nothing, ["chief seen"], ["chief seen"])
                            , (Just EndStopped, NotSeen, ["chief seen"], ["chief seen"])
                            ]
                       , _ <- [PullItem, SlowCheck]
                       ]

    it
        "names the revive of a lost lead on whose word it is, and none the gate refuses"
        $ [ firstLine (LostLead r1 3 may)
          | may <- [OnChiefsWord, OnUsersWord, NoRevive]
          ]
            `shouldBe` [ "the session of an agent you started is gone: chief start revive r1"
                       , "the session of an agent you did not start is gone: show the user, then chief seen a33b4539160b16d1, or on their word revive it: chief start revive r1"
                       , "the session of an agent you did not start is gone: show the user, then chief seen a33b4539160b16d1"
                       ]

    it "offers chief's own answer only where it may give one" $
        [ offers (item answerer)
        | item <-
            [ QuestionItem (openQuestion (QId run 3) Nothing)
            , AgentItem r1 (agent (Asking "Ok?") (Just (at 3)))
            ]
        , answerer <- [ChiefOnProof, UserAlone]
        ]
            `shouldBe` [ ["chief seen", "chief answer"]
                       , ["chief seen"]
                       , ["chief seen", "chief tell"]
                       , ["chief seen"]
                       ]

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
    , (command <> " ") `Text.isInfixOf` firstLine item
    ]

firstLine :: Item -> Text
firstLine item = Text.takeWhile (/= '\n') (wakeOf [item])
