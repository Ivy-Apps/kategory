{- | GitHub through the real interpreter, run on a stub @gh@ in a temp dir:
it records the arguments it got and answers as the test scripts it.
-}
module Effects.GhSpec (spec) where

import Data.Aeson (Value (Null), encode, object, (.=))
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, IOE, runEff)
import Effectful.Exception (try)
import Effects.FileSystem (
    RoFileSystem,
    WrFileSystem,
    createDirectory,
    inDirectory,
    runFileSystemIO,
 )
import Effects.Gh (Gh, GhOutage (..), graphql, prView, runGhWith)
import State.Protocol.Advice (PrRef (..), PrView (..))
import State.Review.Gather (GraphQl (..), gatherQuery, similarPrsQuery)
import State.Step.Artifact (PrAddress (..), Repo (..), Sha (..))
import System.Directory (
    canonicalizePath,
    getPermissions,
    setOwnerExecutable,
    setPermissions,
 )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, around, describe, it, shouldBe)

spec :: Spec
spec = describe "Effects.Gh" $ around (withSystemTempDirectory "state-gh") $ do
    it
        "sends a Gather query as gh api graphql, the number as an integer, and reads the reply"
        $ \dir -> do
            let query = gatherQuery (PrAddress (Repo "acme" "api") 42)
            stubGh dir (answering reply)

            got <- onStub dir (graphql query)

            argv <- argvOf dir
            (got, argv)
                `shouldBe` ( reply
                           ,
                               [ "api"
                               , "graphql"
                               , "-f"
                               , "query=" <> Text.unpack query.document
                               , "-f"
                               , "owner=acme"
                               , "-f"
                               , "name=api"
                               , "-F"
                               , "number=42"
                               ]
                           )

    it "sends each similar commit's sha as a string variable" $ \dir -> do
        let query = similarPrsQuery (Repo "acme" "api") (Sha hexA :| [Sha hexB])
        stubGh dir (answering reply)

        _ <- onStub dir (graphql query)

        argv <- argvOf dir
        drop 4 argv
            `shouldBe` [ "-f"
                       , "owner=acme"
                       , "-f"
                       , "name=api"
                       , "-f"
                       , "c0=" <> Text.unpack hexA
                       , "-f"
                       , "c1=" <> Text.unpack hexB
                       ]

    it "throws an outage with gh's stderr when gh fails" $ \dir -> do
        stubGh dir "echo 'HTTP 502: Bad Gateway' >&2\nexit 1\n"

        got <-
            onStub
                dir
                (try @GhOutage (graphql (gatherQuery (PrAddress (Repo "acme" "api") 42))))

        either (\(GhOutage why) -> Just why) (const Nothing) got
            `shouldBe` Just "gh api graphql: HTTP 502: Bad Gateway\n"

    it "throws an outage when gh's reply is no JSON" $ \dir -> do
        stubGh dir "echo 'not json'\n"

        got <-
            onStub
                dir
                (try @GhOutage (graphql (gatherQuery (PrAddress (Repo "acme" "api") 42))))

        either
            (\(GhOutage why) -> Just (Text.takeWhile (/= ':') (Text.drop 16 why)))
            (const Nothing)
            got
            `shouldBe` Just "a reply that is no JSON"

    it "returns a partial reply, data with errors, though gh exits 1 on it" $ \dir -> do
        stubGh dir (answering partial <> "echo 'gh: Could not resolve' >&2\nexit 1\n")

        got <-
            onStub dir (graphql (gatherQuery (PrAddress (Repo "acme" "api") 42)))

        got `shouldBe` partial

    it "throws an outage with gh's stderr on a request error, which has no data" $ \dir -> do
        stubGh
            dir
            ( answering
                (object ["errors" .= [object ["message" .= ("undefinedField" :: Text)]]])
                <> "echo 'gh: undefinedField' >&2\nexit 1\n"
            )

        got <- outageOf dir

        got `shouldBe` Just "gh api graphql: gh: undefinedField\n"

    it "throws an outage with gh's stderr when data is null" $ \dir -> do
        stubGh
            dir
            ( answering
                (object ["data" .= Null, "errors" .= [object ["message" .= ("down" :: Text)]]])
                <> "echo 'gh: down' >&2\nexit 1\n"
            )

        got <- outageOf dir

        got `shouldBe` Just "gh api graphql: gh: down\n"

    it "runs gh in the directory inDirectory scopes" $ \dir -> do
        let work = dir </> "work"
        stubGh dir "pwd\n"
        runEff . runFileSystemIO $ createDirectory work

        got <- onStub dir (inDirectory work (prView BranchPr))

        -- pwd prints the path with symlinks resolved, as a temp dir may hold one.
        expected <- canonicalizePath work
        got `shouldBe` PrViewPrinted (Text.pack (expected <> "\n"))
  where
    outageOf dir =
        either (\(GhOutage why) -> Just why) (const Nothing)
            <$> onStub
                dir
                (try @GhOutage (graphql (gatherQuery (PrAddress (Repo "acme" "api") 42))))

-- | A reply as GitHub shapes one.
reply :: Value
reply =
    object
        [ "data"
            .= object
                [ "repository"
                    .= object ["pullRequest" .= object ["body" .= ("Adds a limiter." :: Text)]]
                ]
        ]

{- | A partial reply as gh 2.106 printed one: @data@ with the field that
failed null, and the execution error naming it by @path@.
-}
partial :: Value
partial =
    object
        [ "data" .= object ["repository" .= object ["pullRequest" .= Null]]
        , "errors"
            .= [ object
                    [ "type" .= ("NOT_FOUND" :: Text)
                    , "path" .= ["repository", "pullRequest" :: Text]
                    , "message" .= ("Could not resolve" :: Text)
                    ]
               ]
        ]

hexA, hexB :: Text
hexA = Text.replicate 40 "a"
hexB = Text.replicate 40 "b"

-- | A stub body that prints this reply and exits 0.
answering :: Value -> String
answering value = "cat <<'EOF'\n" <> LBS.unpack (encode value) <> "\nEOF\n"

-- | The action, run on the dir's stub @gh@ and the real file system.
onStub ::
    FilePath -> Eff '[Gh, WrFileSystem, RoFileSystem, IOE] a -> IO a
onStub dir = runEff . runFileSystemIO . runGhWith (dir </> "gh")

{- | A @gh@ in the dir that writes its arguments to @argv@, each ended by a
NUL, then runs this body.
-}
stubGh :: FilePath -> String -> IO ()
stubGh dir body = do
    let gh = dir </> "gh"
    writeFile
        gh
        ( "#!/bin/sh\nfor a in \"$@\"; do printf '%s\\0' \"$a\"; done > '" <> dir
            </> "argv" <> "'\n" <> body
        )
    getPermissions gh >>= setPermissions gh . setOwnerExecutable True

argvOf :: FilePath -> IO [String]
argvOf dir = splitNul <$> readFile (dir </> "argv")
  where
    splitNul s = case break (== '\0') s of
        ("", "") -> []
        (arg, rest) -> arg : splitNul (drop 1 rest)
