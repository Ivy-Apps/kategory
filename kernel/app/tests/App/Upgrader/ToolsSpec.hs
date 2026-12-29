{- | gitleaks' report to code-point spans, and gh's answer to a visibility.
Every secret here is built at runtime: the repo is public, so none sits in the
source.
-}
module App.Upgrader.ToolsSpec (spec) where

import App.Upgrader.Tools (ghAnswer, gitleaksArgs, gitleaksSpans)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (isLeft)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import Flows.Upgrader.Api (Span (..), Visibility (..))
import Flows.Upgrader.Testlib.ScrubGen (token)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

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
            let block = secret <> "\n" <> token 32 5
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

    describe "gh's answer" $ do
        it "is the repository's visibility" $
            map
                (\v -> ghAnswer ExitSuccess ("{\"visibility\":\"" <> v <> "\"}") "")
                ["PUBLIC", "PRIVATE", "INTERNAL"]
                `shouldBe` map Right [Public, Private, Internal]
        it "is not-found when GitHub resolves no repository" $
            ghAnswer
                (ExitFailure 1)
                ""
                "GraphQL: Could not resolve to a Repository with the name 'zqo/zqn'. (repository)\n"
                `shouldBe` Right NotFound
        it "is an error with gh's first line when gh fails otherwise" $
            ghAnswer
                (ExitFailure 4)
                ""
                "To get started with GitHub CLI, please run:  gh auth login\nmore\n"
                `shouldBe` Left "gh exited 4: To get started with GitHub CLI, please run:  gh auth login"
        it "is an error for a network failure or an answer it cannot read" $
            traverse_
                (\(exit, out, err) -> ghAnswer exit out err `shouldSatisfy` isLeft)
                [
                    ( ExitFailure 1
                    , ""
                    , "Post \"https://api.github.com/graphql\": proxyconnect tcp: refused\n"
                    )
                , (ExitSuccess, "{\"visibility\":\"SECRET\"}", "")
                , (ExitSuccess, "not json", "")
                ]
  where
    finds body = gitleaksSpans body findsExit . report
    findsExit = case dropWhile (/= "--exit-code") gitleaksArgs of
        _ : code : _ -> ExitFailure (read code)
        _ -> error "gitleaksArgs sets no --exit-code"
    secret = token 32 1
    encoded = token 32 2
    decoded = token 32 3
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
