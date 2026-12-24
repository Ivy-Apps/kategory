{- | GitHub through the real interpreter, run on a stub @gh@ in a temp dir:
it records the arguments it got and answers as the test scripts it.
-}
module Effects.GhSpec (spec) where

import Data.Aeson (Value (Null), encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), fromGregorian)
import Effectful (Eff, IOE, runEff)
import Effectful.Exception (try)
import Effects.FileSystem (
    RoFileSystem,
    WrFileSystem,
    createDirectory,
    inDirectory,
    runFileSystemIO,
 )
import Effects.Gh (
    ApiPath (..),
    Gh,
    GhOutage (..),
    ListResult (..),
    RateLimit (..),
    RestResponse (..),
    RestResult (..),
    graphql,
    header,
    prMerge,
    prView,
    rateLimit,
    restList,
    restPost,
    runGhWith,
 )
import Numeric.Natural (Natural)
import State.Protocol.Advice (PrRef (..), PrView (..))
import State.Review.Gather (GraphQl (..), gatherQuery, similarPrsQuery)
import State.Run.Observation (HttpStatus (statusCode))
import State.Step.Artifact (PrAddress (..), Repo (..), Sha (..), Url (..))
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

    it "POSTs the body on stdin only, pinned to the API version" $ \dir -> do
        stubGh dir (keepingStdin dir <> printing created)

        _ <- onStub dir (restPost reviews (object ["event" .= ("COMMENT" :: Text)]))

        argv <- argvOf dir
        sent <- readFile (dir </> "stdin")
        (argv, sent)
            `shouldBe` (
                           [ "api"
                           , "-i"
                           , "--method"
                           , "POST"
                           , "-H"
                           , "X-GitHub-Api-Version: 2022-11-28"
                           , "repos/acme/api/pulls/42/reviews"
                           , "--input"
                           , "-"
                           ]
                       , "{\"event\":\"COMMENT\"}"
                       )

    it "returns the response gh printed for a created review" $ \dir -> do
        stubGh dir (keepingStdin dir <> printing created)

        got <- onStub dir (restPost reviews (object []))

        responseOf got `shouldBe` Just (201, Nothing, "{\"id\":1}")

    it "returns an HTTP error as a response, though gh exits 1 on it" $ \dir -> do
        stubGh
            dir
            ( keepingStdin dir
                <> printing throttled
                <> "echo 'gh: You have exceeded a secondary rate limit (HTTP 403)' >&2\nexit 1\n"
            )

        got <- onStub dir (restPost reviews (object []))

        responseOf got
            `shouldBe` Just (403, Just "60", "{\"message\":\"secondary rate limit\"}")

    it "fails a POST with gh's stderr when no response came" $ \dir -> do
        stubGh
            dir
            (keepingStdin dir <> "echo 'error connecting to api.github.com' >&2\nexit 1\n")

        got <- onStub dir (restPost reviews (object []))

        got
            `shouldBe` RestFailed
                "gh api repos/acme/api/pulls/42/reviews: error connecting to api.github.com\n"

    it "lists every page, 100 a page, as gh slurps them" $ \dir -> do
        stubGh dir "echo '[[{\"id\":1}],[{\"id\":2}]]'\n"

        got <- onStub dir (restList reviews)

        argv <- argvOf dir
        (argv, got)
            `shouldBe` (
                           [ "api"
                           , "--paginate"
                           , "--slurp"
                           , "-H"
                           , "X-GitHub-Api-Version: 2022-11-28"
                           , "repos/acme/api/pulls/42/reviews?per_page=100"
                           ]
                       , Listed "[[{\"id\":1}],[{\"id\":2}]]\n"
                       )

    it "fails a list with gh's stderr" $ \dir -> do
        stubGh
            dir
            "echo '[{\"message\":\"Not Found\"}]'\necho 'gh: Not Found (HTTP 404)' >&2\nexit 1\n"

        got <- onStub dir (restList reviews)

        got
            `shouldBe` ListFailed "gh api repos/acme/api/pulls/42/reviews: gh: Not Found (HTTP 404)\n"

    it "squashes a PR only at the head it was given, and hands back gh's first line" $ \dir -> do
        stubGh dir "echo 'X not mergeable' >&2\necho 'use --admin' >&2\nexit 1\n"

        said <-
            onStub dir (prMerge (Url "https://github.com/acme/api/pull/42") (Sha hexA))

        argv <- argvOf dir
        (said, argv)
            `shouldBe` ( "X not mergeable"
                       ,
                           [ "pr"
                           , "merge"
                           , "https://github.com/acme/api/pull/42"
                           , "--squash"
                           , "--match-head-commit"
                           , Text.unpack hexA
                           ]
                       )

    it "reads what GraphQL points are left and when they reset, or gh's error" $ \dir -> do
        stubGh
            dir
            "echo '{\"resources\":{\"core\":{\"remaining\":9,\"reset\":1},\"graphql\":{\"remaining\":0,\"reset\":86400}}}'\n"
        known <- onStub dir rateLimit
        stubGh dir "echo 'HTTP 502' >&2\nexit 1\n"
        unknown <- onStub dir rateLimit

        (known, unknown)
            `shouldBe` ( Right (RateLimit 0 (UTCTime (fromGregorian 1970 1 2) 0))
                       , Left "gh api rate_limit: HTTP 502"
                       )
  where
    outageOf dir =
        either (\(GhOutage why) -> Just why) (const Nothing)
            <$> onStub
                dir
                (try @GhOutage (graphql (gatherQuery (PrAddress (Repo "acme" "api") 42))))

reviews :: ApiPath
reviews = ApiPath "repos/acme/api/pulls/42/reviews"

-- | A created review as @gh api -i@ prints it: the status line ended by LF, each field by CRLF.
created :: String
created =
    "HTTP/2.0 201 Created\nContent-Type: application/json; charset=utf-8\r\n\r\n{\"id\":1}"

-- | A secondary rate limit as @gh api -i@ prints it, Go-canonical field names.
throttled :: String
throttled =
    "HTTP/2.0 403 Forbidden\nRetry-After: 60\r\nX-Ratelimit-Remaining: 4990\r\n\r\n\
    \{\"message\":\"secondary rate limit\"}"

-- | A stub body that prints this text as it is, with no line break added.
printing :: String -> String
printing text = "printf '%s' '" <> text <> "'\n"

-- | A stub body that writes its stdin to @stdin@ in the dir.
keepingStdin :: FilePath -> String
keepingStdin dir = "cat > '" <> dir </> "stdin" <> "'\n"

-- | Status, Retry-After and body of a response.
responseOf :: RestResult -> Maybe (Natural, Maybe Text, ByteString)
responseOf = \case
    Responded response ->
        Just
            ( response.status.statusCode
            , header "retry-after" response.headers
            , response.body
            )
    RestTimeout -> Nothing
    RestFailed _ -> Nothing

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
