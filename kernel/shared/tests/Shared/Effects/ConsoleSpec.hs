module Shared.Effects.ConsoleSpec (spec) where

import Data.Bifunctor (first)
import Effectful (runPureEff)
import Effectful.Exception (try)
import Shared.Effects.Console (StdoutKind (..), err, out, stdoutKind)
import Shared.Testlib.Doubles.Console (
    Stdout (..),
    Streams (..),
    runConsoleCaptured,
 )
import System.IO.Error (isFullError)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Shared.Testlib.Doubles.Console" $ do
    it "tells a pipe from a file" $
        map (fst . captured stdoutKind) [ToPipe, ToFile, ToFullDisk]
            `shouldBe` [Fifo, NotFifo, NotFifo]

    it "fails a write to a full disk, and keeps what stderr took" $ do
        let (tried, streams) = captured (try (out "page") <* err "why") ToFullDisk
        first isFullError tried `shouldBe` Left True
        (streams.stdout, streams.stderr) `shouldBe` ("", "why")
  where
    captured act to = runPureEff (runConsoleCaptured to "" act)
