{- | gitleaks' report to code-point spans. Every secret here is built at
runtime: the repo is public, so none sits in the source.
-}
module Upgrader.GitleaksSpec (spec) where

import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Upgrader.Scrub (Span (..))
import Upgrader.Scrub.Gitleaks (gitleaksArgs, gitleaksSpans)

spec :: Spec
spec = do
    describe "a clean run" $
        it "has no spans" $
            gitleaksSpans "nothing here" ExitSuccess "[]" `shouldBe` Right []

    describe "a text find" $ do
        it "is every occurrence of its secret, in code points" $
            -- "üü " is 3 code points, then the secret, an LF and "and ".
            finds ("üü " <> secret <> "\nand " <> secret) [textFind secret (1, 6) (1, 37)]
                `shouldBe` Right [Span 3 35, Span 40 72]
        it "spans the lines of a multi-line secret" $
            let block = secret <> "\n" <> token 5
             in finds ("key:\n" <> block <> "\ndone") [textFind block (2, 1) (3, 33)]
                    `shouldBe` Right [Span 5 70]
        it "reads null tags as none" $
            finds secret [entry secret Nothing (1, 1) (1, 32)] `shouldBe` Right [Span 0 32]
        it "falls back to its columns when the body lacks the secret" $
            finds ("ab " <> encoded) [textFind secret (1, 4) (1, 35)]
                `shouldBe` Right [Span 3 35]

    describe "a decoded find" $ do
        it "is its columns: bytes, one too high past line 1, end inclusive" $
            -- "üü tok " is 9 bytes, so the encoded text starts at byte column 10.
            finds
                ("first\nsecond\nüü tok " <> encoded <> " end")
                [decodedFind (3, 11) (3, 42)]
                `shouldBe` Right [Span 20 52]
        it "is its columns on line 1, unshifted" $
            finds (encoded <> " x") [decodedFind (1, 1) (1, 32)]
                `shouldBe` Right [Span 0 32]
        it "is its columns even when the decoded secret occurs in the body" $
            finds (decoded <> " " <> encoded) [decodedFind (1, 34) (1, 65)]
                `shouldBe` Right [Span 33 65]

    describe "fails closed" $ do
        it "on a column past the line's end" $
            finds encoded [decodedFind (1, 1) (1, 40)] `shouldSatisfy` isLeft
        it "on a column inside a character" $
            finds ("ü" <> encoded) [decodedFind (1, 2) (1, 33)] `shouldSatisfy` isLeft
        it "on a line past the body's end" $
            finds encoded [decodedFind (2, 2) (2, 33)] `shouldSatisfy` isLeft
        it "with no secret in its error text" $
            finds encoded [decodedFind (1, 1) (1, 40)]
                `shouldSatisfy` either (not . Text.isInfixOf decoded) (const False)
        it "on gitleaks' own error exit" $
            gitleaksSpans "x" (ExitFailure 1) "" `shouldSatisfy` isLeft
        it "on an unreadable report" $
            gitleaksSpans "x" findsExit "not json" `shouldSatisfy` isLeft

    describe "the command" $
        it "reports finds under the exit code its arguments set" $
            gitleaksSpans secret findsExit (report [textFind secret (1, 1) (1, 32)])
                `shouldBe` Right [Span 0 32]
  where
    finds body = gitleaksSpans body findsExit . report
    findsExit = case dropWhile (/= "--exit-code") gitleaksArgs of
        _ : code : _ -> ExitFailure (read code)
        _ -> error "gitleaksArgs sets no --exit-code"
    secret = token 1
    encoded = token 2
    decoded = token 3
    textFind found = entry found (Just [])
    decodedFind = entry decoded (Just ["decoded:base64", "decode-depth:1"])

-- | A report entry with the keys gitleaks 8.30 writes for stdin.
entry :: Text -> Maybe [Text] -> (Int, Int) -> (Int, Int) -> Value
entry found tags (startLine, startColumn) (endLine, endColumn) =
    object
        [ "Description" .= ("Generic API Key" :: Text)
        , "StartLine" .= startLine
        , "EndLine" .= endLine
        , "StartColumn" .= startColumn
        , "EndColumn" .= endColumn
        , "Match" .= found
        , "Secret" .= found
        , "File" .= ("" :: Text)
        , "RuleID" .= ("generic-api-key" :: Text)
        , "Entropy" .= (4.9 :: Double)
        , "Tags" .= tags
        ]

report :: [Value] -> ByteString
report = Lazy.toStrict . encode

-- | 32 letters and digits from a fixed seed: high in entropy, as a key is.
token :: Int -> Text
token seed = Text.pack (take 32 (map pick (drop 1 (iterate step seed))))
  where
    step x = (x * 1103515245 + 12345) `mod` 2147483648
    pick x = alphabet !! ((x `div` 65536) `mod` length alphabet)
    alphabet = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']
