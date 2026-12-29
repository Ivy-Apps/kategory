module SameKernel.CommandSpec (spec) where

import Data.Aeson (Key, Object, Value (..), object, toJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import SameKernel.Command
import SameKernel.Moment (RunId (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Prelude hiding (reads)

spec :: Spec
spec = do
    describe "the command that writes an event again" $ do
        for_ rows $ \(kind, payload, typed) ->
            it (Text.unpack kind <> ": " <> typed) $
                (unwords . toList . (.argv) <$> written kind payload)
                    `shouldBe` Right typed

        it "keeps a text with spaces one argument" $
            ((.argv) <$> written "extend" [("reason", "one more slice")])
                `shouldBe` Right
                    ("state" :| ["record", "extend", "one more slice"])

        for_ handbacks $ \(kind, payload, said) ->
            it (Text.unpack kind <> " is told on stdin") $
                ((.stdin) <$> written kind payload) `shouldBe` Right said

    describe "a payload that lacks a word" $
        for_ needy $ \kind ->
            it (Text.unpack kind <> " lacks a word") $
                written kind [] `shouldBe` Left LacksWord

    it "has no command for an event the kernel writes itself" $
        written "span_started" [("role", "implementer")]
            `shouldBe` Left NoCommand

    describe "what a moment reads" $ do
        it "asks for each report" $
            map fst (drop 8 (reads (RunId "r1") ["runs", "gaps"]))
                `shouldBe` ["report-runs", "report-gaps"]

        it "cuts a brief to a slice" $
            typedBy (partBrief "slice" "implementer" "s1")
                `shouldBe` "state brief implementer --slice s1"

        it "gives a review flow the base it needs" $
            typedBy (firstStep "review")
                `shouldBe` "sh -c state init \"$@\" && state next sh --notes /st/notes --goal g --flow review --base main"

    it "stubs the files a command names, but no folder of the repository" $
        stubsOf
            "/work/repo"
            ( Command
                ( "state"
                    :| ["/notes/plan.md", "/work", "/work/repo", "/work/repo/a", "/a b", "x"]
                )
                ""
            )
            `shouldBe` ["/notes/plan.md", "/work/repo/a"]

    describe "a help text" $ do
        it "lists the events with no argument, also on a line of their own" $
            noArguments recordHelp
                `shouldBe` Set.fromList ["notes.done", "a_long.handed_back"]

        it "lists the reports, but not the review's" $
            reportNames
                "Usage: x\n\nAvailable commands:\n  runs    One row\n          per run\n  review  A PR's\n"
                `shouldBe` ["runs"]

        it "lists the flows" $
            flowsIn
                "Usage: state init (--notes <dir>\n  [--flow engineer|10x]\n  [--goal <goal>])"
                `shouldBe` ["engineer", "10x"]

        it "gives each family of roles once" $
            familiesIn "skeptic researcher\nspike researcher\nfixer fixer\n"
                `shouldBe` ["fixer", "researcher"]

recordHelp :: Text
recordHelp =
    "Usage: state record EVENT\n\nAvailable commands:\n\
    \  notes.done               no arguments\n\
    \  extend                   <why>\n\
    \  a_long.handed_back\n\
    \                           no arguments\n\
    \\nA commit event records HEAD.\n"

type Payload = [(Key, Value)]

written :: Text -> Payload -> Either Rerun Command
written kind payload =
    case rerun recording kind (KeyMap.fromList payload :: Object) of
        Rerun command -> Right command
        other -> Left other
  where
    recording =
        Recording
            { run = RunId "r1"
            , headCommit = "f00d"
            , plain = Set.fromList ["notes.done", "slice.done"]
            }

typedBy :: Named -> String
typedBy = unwords . toList . (.argv) . snd

list :: [Value] -> Value
list = toJSON

-- | Each row of the table: the event, its payload and what a session types.
rows :: [(Text, Payload, String)]
rows =
    [ ("notes.done", [], "state record notes.done")
    , ("slice.done", [("head_sha", "0123")], "state record slice.done")
    , -- The kernel adds to a payload what no word told it.
      ("slice.done", [("tasks", list [])], "state record slice.done")
    , ("epic/slice.done", [], "state record slice.done")
    , ("fuel.set", [("level", "max")], "state record fuel.set max")
    , ("extend", [("reason", "why")], "state record extend why")
    , ("plan.done", [("path", "/n/p")], "state record plan.done /n/p")
    , ("doc.written", [("path", "/n/p")], "state record doc.written /n/p")
    , ("brief.written", [("path", "/n/p")], "state record brief.written /n/p")
    , ("ready.done", [url], "state record ready.done u")
    , ("ready.skipped", [url], "state record ready.skipped u")
    , ("ticket.written", [url], "state record ticket.written u")
    , ("merge.done", [url], "state record merge.done u")
    , ("adjust.done", [("correction", "c")], "state record adjust.done c")
    ,
        ( "draft.done"
        , [url, ("base", "main"), ("branch", "feat")]
        , "state record draft.done u main feat"
        )
    , ("pick.final", picked, "state record pick.final" <> pickedWords)
    , ("pick.loop", picked, "state record pick.loop" <> pickedWords)
    ,
        ( "triage.done"
        , [("verdicts", list [])]
        , "state record triage.done"
        )
    , ("fix.done", [("head_sha", "0123")], "state record fix.done f00d")
    , ("handback.done", [], "state record handback.done")
    ,
        ( "handback.done"
        , [("assessment", "good")]
        , "state record handback.done --assessment good"
        )
    ,
        ( "await_ci.red"
        , [("failing", list ["lint", "test"])]
        , "state record await_ci.red lint test"
        )
    ,
        ( "review_plan.done"
        ,
            [ ("tier", "code")
            , ("groups", list [list ["R1"], list ["R2", "R3"]])
            , ("changes_model", Bool True)
            , ("changes_tests", Bool False)
            , ("sweep_hit", Bool True)
            ]
        , "state record review_plan.done code R1 R2,R3 --changes-model --sweep-hit"
        )
    ,
        ( "gap"
        ,
            [ ("text", "t")
            , ("source", "code")
            , ("gap_kind", "ci")
            , ("severity", "blocker")
            ]
        , "state record gap t --source code --kind ci --severity blocker"
        )
    ,
        ( "instructed"
        , [("instruction_kind", "goal"), ("text", "t")]
        , "state record instructed goal t"
        )
    , ("user_needed", [("text", "t")], "state record user_needed t")
    ,
        ( "user_needed_done"
        , [("need", Number 5)]
        , "state record user_needed r1:5 --done"
        )
    , ("held", [task, url], "state record held t1 u")
    , ("acted", [task, url], "state record acted t1 u")
    , ("spawning", [task], "state record spawning t1")
    , ("resumed", [("child", "c1")], "state record resumed c1")
    , ("gone", [("child", "c1"), ("why", "w")], "state record gone c1 w")
    , ("task_head", [task], "state record task head t1 f00d")
    , ("gap_wont_fix", [gap, reason], "state gap wontfix r1:3 why")
    , ("gap_fixed", [gap, pr], "state gap fixed r1:3 --pr p")
    , ("gap_fix_proposed", [gap, pr], "state gap proposed r1:3 --pr p")
    , ("gap_sourced", [gap, ("source", "code")], "state gap source r1:3 code")
    , ("gap_same", [gap, ("root", "r2:4")], "state gap same r1:3 r2:4")
    ,
        ( "note"
        , [("topic", "x"), ("text", "t"), ("tier", "core")]
        , "state note --topic x --tier core t"
        )
    ,
        ( "note"
        , [("topic", "x"), ("text", "t")]
        , "state note --topic x --tier useful t"
        )
    ,
        ( "artifact"
        ,
            [ ("artifact_kind", "plan")
            , ("location", object [("kind", "file"), ("path", "/n/p")])
            , ("tier", "core")
            ]
        , "state artifact /n/p --kind plan --tier core"
        )
    ,
        ( "artifact"
        , [("artifact_kind", "pr"), ("location", object [url])]
        , "state artifact u --kind pr --tier useful"
        )
    , ("asked", asked [("kind", "self")], "state ask --kind Fact q")
    ,
        ( "asked"
        , asked [("role", "researcher")]
        , "state ask --kind Fact --from researcher q"
        )
    , ("asked", asked [("run", "c1")], "state ask --kind Fact --from c1 q")
    ,
        ( "ruled"
        , [qid, ("answer", "a"), reason, ("cost", "c")]
        , "state rule c1:3 --answer a --why why --cost c"
        )
    ,
        ( "answered"
        , [qid, ("reply", "chose"), ("answer", "a")]
        , "state answer c1:3 a"
        )
    ,
        ( "answered"
        , [qid, ("reply", "other"), ("answer", "a")]
        , "state answer c1:3 --other a"
        )
    , ("parked", [qid, reason], "state answer c1:3 --park why")
    , ("forwarded", [qid], "state forward c1:3")
    ,
        ( "slice_added"
        , [slice, ("deps", list ["s0", "s2"]), ("brief", "b")]
        , "state slice add s1 --after s0,s2 b"
        )
    , ("slice_added", [slice, ("brief", "b")], "state slice add s1 b")
    , ("slice_changed", [slice, ("brief", "b")], "state slice change s1 b")
    , ("slice_dropped", [slice], "state slice drop s1")
    , ("slice_stopped", [slice], "state slice stopped s1")
    , ("slice_spawned", [slice], "state slice spawned s1")
    , ("slice_merged", [slice], "state slice merged s1 f00d")
    ,
        ( "slice_worktree"
        , [slice, ("worktree", "/w")]
        , "state slice worktree s1 /w"
        )
    , ("slice_handed_back", [slice], "state handback implementer --slice s1")
    ,
        ( "worker_handed_back"
        , [("role", "fixer"), ("line", "READY x")]
        , "state handback fixer"
        )
    ,
        ( "reviewer_handed_back"
        , [("reviewer", "tests"), ("shard", "api")]
        , "state handback tests-reviewer --reviewer tests@api"
        )
    ,
        ( "reviewer_handed_back"
        , [("reviewer", "G12")]
        , "state handback requirement-reviewer --reviewer G12"
        )
    ,
        ( "requirement_added"
        , [("source", "plan"), ("text", "t")]
        , "state requirement add --source plan t"
        )
    ,
        ( "requirement_changed"
        , [requirement, ("text", "t")]
        , "state requirement change R1 t"
        )
    , ("requirement_dropped", [requirement], "state requirement drop R1")
    , ("overridden", [("to", "review"), reason], "state override review why")
    , ("voided", [("seq", Number 7), reason], "state void 7 why")
    , ("stop", [("reason", "blocked"), ("detail", "d")], "state stop blocked d")
    ,
        ( "retiered"
        , [("target", Number 12), ("tier", "core")]
        , "state retier 12 --tier core"
        )
    ,
        ( "handover"
        ,
            [ ("reason", "user")
            , ("summary", "s")
            , ("next_steps", list ["a", "b"])
            ]
        , "state handover --reason user --summary s --next a --next b --reviewed"
        )
    ,
        ( "reviewer_spawned"
        , [("reviewer", "tests")]
        , "state reviewer spawned tests"
        )
    ,
        ( "shard"
        ,
            [ ("shard", "api")
            , ("title", "t")
            , ("why", "w")
            , ("assigned", list ["a", "b"])
            , ("context", list ["c"])
            , ("ports", list ["d"])
            ]
        , "state shard add api --title t --why w --assign a --assign b --context c --port d"
        )
    , ("shard_dropped", [("shard", "api")], "state shard drop api")
    ,
        ( "cause_owned"
        , [("cause", "C1"), ("settled", "w")]
        , "state cause C1 --settled --why w"
        )
    ,
        ( "cause_owned"
        , [("cause", "C1"), ("reviewer", "tests"), ("shard", "api")]
        , "state cause C1 --owner tests@api"
        )
    ,
        ( "epic_opened"
        , [epic, ("repo", "o/r"), ("branch", "b")]
        , "state epic open e --repo o/r --branch b"
        )
    , ("epic_ready", [epic, pr], "state epic ready e --pr p")
    , ("epic_merged", [epic], "state epic merged e")
    , ("task_dropped", [task], "state task drop t1")
    , ("wake_armed", [("after_seconds", Number 9)], "state wake arm")
    , ("wake_checked", [("decision", "woke")], "state wake check")
    ]
  where
    url = ("url", "u")
    task = ("task", "t1")
    gap = ("gap", Number 3)
    reason = ("reason", "why")
    pr = ("pr_url", "p")
    qid = ("qid", "c1:3")
    slice = ("slice", "s1")
    requirement = ("requirement", "R1")
    epic = ("epic", "e")
    asked from =
        [("question_kind", "fact"), ("question", "q"), ("from", object from)]
    picked =
        [ ("rows", list ["A", "B"])
        ,
            ( "verdicts"
            , list
                [ object
                    [ ("kind", "keyed")
                    , ("requirement", "R1")
                    , ("outcome", "not_met")
                    ]
                , object [("kind", "legacy"), ("text", "old")]
                ]
            )
        ]
    pickedWords = " --row A --row B --verdict R1=not-met"

handbacks :: [(Text, Payload, ByteString)]
handbacks =
    [ ("slice_handed_back", [("slice", "s1")], "READY f00d\n")
    ,
        ( "worker_handed_back"
        , [("role", "fixer"), ("line", "READY x")]
        , "READY x\n"
        )
    , ("reviewer_handed_back", [("reviewer", "tests")], "READY\n")
    ,
        ( "reviewer_handed_back"
        , [("reviewer", "tests"), ("handback", "FAILED x")]
        , "FAILED x"
        )
    ]

-- | The events of 'rows' whose command cannot do without their payload.
needy :: [Text]
needy =
    Set.toList $
        Set.fromList [kind | (kind, _, _) <- rows]
            `Set.difference` Set.fromList
                [ "notes.done"
                , "slice.done"
                , "epic/slice.done"
                , "pick.final"
                , "pick.loop"
                , "triage.done"
                , "fix.done"
                , "handback.done"
                , "wake_armed"
                , "wake_checked"
                ]
