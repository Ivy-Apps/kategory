module Processes.Relay.View.ProcessFactsSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Process
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Processes.Relay.View.ProcessFacts (readProcStat, readPs)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "Linux's stat file" $ do
        it "gives the parent and the start time" $
            readProcStat (stat "bash" "S" "10") `shouldBe` Observed (running "8391021")

        it "is read past a name with brackets and blanks" $
            readProcStat (stat "a) S 1 (b" "S" "10") `shouldBe` Observed (running "8391021")

        it "is read past any name" . hedgehog $ do
            name <- forAll (Gen.bytes (Range.linear 0 15))

            readProcStat (stat name "S" "10") === Observed (running "8391021")

        it "tells a zombie" $
            readProcStat (stat "bash" "Z" "10")
                `shouldBe` Observed (running "8391021") {standing = Zombie}

        it "gives no parent to the first process" $
            readProcStat (stat "init" "S" "0")
                `shouldBe` Observed (running "8391021") {parent = Nothing}

        it "cannot be read when it is cut short or no such file" $
            for_ ["", "20 (bash", "20 (bash) S 10 20 20", "20 bash S 10"] $ \raw ->
                readProcStat raw `shouldBe` Unreadable

    describe "macOS's ps" $ do
        it "gives the parent and the start time" $
            readPs 0 "   10 Ss   Wed Dec 30 12:00:00 2026    \n" ""
                `shouldBe` Observed (running "Wed Dec 30 12:00:00 2026")

        it "tells a zombie" $
            readPs 0 "   10 Z    Wed Dec 30 12:00:00 2026\n" ""
                `shouldBe` Observed (running "Wed Dec 30 12:00:00 2026") {standing = Zombie}

        it "tells that no process has the id" $
            readPs 1 "" "" `shouldBe` NoProcess

        it "cannot be read when it failed, or a word is missing"
            $ for_
                [ (1, "", "ps: cannot allocate memory\n")
                , (-9, "", "")
                , (0, "", "")
                , (0, "   10 Ss   Dec 30 12:00:00 2026\n", "")
                , (0, "x Ss Wed Dec 30 12:00:00 2026\n", "")
                ]
            $ \(code, output, errors) ->
                readPs code output errors `shouldBe` Unreadable
  where
    running start =
        Facts {parent = Just (knownPid 10), start = StartTime start, standing = Living}

-- | A stat file of proc_pid_stat(5), by the program's name, state and parent.
stat :: ByteString -> ByteString -> ByteString -> ByteString
stat name state parent =
    mconcat
        [ "20 (" <> name <> ") " <> state <> " " <> parent
        , " 20 20 34816 20 4194304 1500 0 0 0 3 1 0 0 20 0 1 0 8391021"
        , " 9000000 1200 18446744073709551615 1 1 0 0 0 0 65536 3670020 1266777851"
        , " 1 0 0 17 3 0 0 0 0 0 0 0 0 0 0 0 0 0\n"
        ]
