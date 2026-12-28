-- | How a REST response @gh api -i@ printed reads: status, header fields, body.
module Shared.Effects.GithubRestSpec (spec) where

import Data.Function (on)
import Data.List (nubBy)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Effects.Impl.Github (parseIncluded)
import Shared.Github.Rest (RestResponse (..), header)
import Shared.Stored.HttpStatus (HttpStatus (statusCode))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Shared.Effects.Github.parseIncluded" $ do
    it "reads gh 2.106's 401: status, a Go-canonical field in any case, the body" $ do
        let got = parseIncluded unauthorized

        ( fmap (.status.statusCode) got
            , headerOf "x-github-request-id" got
            , (.body) <$> got
            )
            `shouldBe` ( Just 401
                       , Just "DD44:3AADEB:31267C9:4AAE0B5:6B20C7C8"
                       , Just
                            "{\r\n  \"message\": \"Bad credentials\",\r\n  \"status\": \"401\"\r\n}"
                       )

    it "reads gh 2.106's 200: the rate limit fields and the body" $ do
        let got = parseIncluded ok

        ( fmap (.status.statusCode) got
            , headerOf "X-RateLimit-Remaining" got
            , headerOf "x-ratelimit-reset" got
            , (.body) <$> got
            )
            `shouldBe` ( Just 200
                       , Just "4999"
                       , Just "1797314021"
                       , Just "{\"name\":\"LICENSE\"}"
                       )

    it "joins a repeated field's values in order" $
        headerOf
            "vary"
            (parseIncluded "HTTP/2.0 204 No Content\nVary: Accept\r\nvary: Cookie\r\n\r\n")
            `shouldBe` Just "Accept, Cookie"

    it "reads an empty body as empty" $
        ((.body) <$> parseIncluded "HTTP/2.0 204 No Content\nServer: github.com\r\n\r\n")
            `shouldBe` Just ""

    it "is no response when gh printed none" $
        parseIncluded "" `shouldBe` Nothing

    it "is no response when the status line is not HTTP's" $
        parseIncluded "gh: Bad credentials (HTTP 401)\n\r\n{}" `shouldBe` Nothing

    it "is no response for a status code out of 100 to 599" $
        parseIncluded "HTTP/2.0 600 Nope\n\r\n" `shouldBe` Nothing

    it "is no response when the blank line before the body is missing" $
        parseIncluded "HTTP/2.0 200 OK\nServer: github.com\r\n" `shouldBe` Nothing

    it "is no response for a field line without a colon" $
        parseIncluded "HTTP/2.0 200 OK\nServer github.com\r\n\r\n{}" `shouldBe` Nothing

    it
        "reads back any response as gh prints it, whatever the case of the field names"
        . hedgehog
        $ do
            code <- forAll (Gen.integral (Range.linear 100 599))
            fields <-
                forAll
                    ( nubBy ((==) `on` Text.toLower . fst)
                        <$> Gen.list (Range.linear 0 8) genField
                    )
            payload <- forAll genBody
            cover
                10
                "body with a blank line"
                ("\n\n" `Text.isInfixOf` payload || "\r\n\r\n" `Text.isInfixOf` payload)
            cover 10 "no fields" (null fields)

            let got = parseIncluded (printed code fields payload)

            fmap (.status.statusCode) got === Just code
            fmap (\r -> map (\(name, _) -> header (Text.toUpper name) r.headers) fields) got
                === Just (map (Just . snd) fields)
            fmap (.body) got === Just (encodeUtf8 payload)

-- | The value of this field, when gh printed a response that has it.
headerOf :: Text -> Maybe RestResponse -> Maybe Text
headerOf name got = header name . (.headers) =<< got

-- | A response as gh prints it: the status line ended by LF, each field by CRLF.
printed :: Natural -> [(Text, Text)] -> Text -> Text
printed code fields payload =
    "HTTP/2.0 "
        <> Text.pack (show code)
        <> " Reason\n"
        <> foldMap (\(name, value) -> name <> ": " <> value <> "\r\n") fields
        <> "\r\n"
        <> payload

-- | A field: a token name (RFC 9110 s5.6.2), a value with no line break nor edge whitespace.
genField :: Gen (Text, Text)
genField = (,) <$> name <*> value
  where
    name =
        Gen.text
            (Range.linear 1 20)
            (Gen.element ('-' : ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']))
    value =
        Text.strip
            <$> Gen.text
                (Range.linear 0 30)
                (Gen.filter (`notElem` ("\r\n" :: String)) Gen.unicode)

-- | A body: any text, blank lines and CRLFs included.
genBody :: Gen Text
genBody =
    Text.concat
        <$> Gen.list
            (Range.linear 0 10)
            ( Gen.choice
                [ Gen.text (Range.linear 0 10) Gen.unicode
                , Gen.element ["\n", "\r\n", "\r\n\r\n", "\n\n"]
                ]
            )

-- | gh 2.106's @gh api -i@ output for a bad token, captured, fields trimmed.
unauthorized :: Text
unauthorized =
    "HTTP/2.0 401 Unauthorized\n\
    \Access-Control-Allow-Origin: *\r\n\
    \Content-Type: application/json; charset=utf-8\r\n\
    \X-Github-Media-Type: github.v3; format=json\r\n\
    \X-Github-Request-Id: DD44:3AADEB:31267C9:4AAE0B5:6B20C7C8\r\n\
    \X-Xss-Protection: 0\r\n\
    \\r\n\
    \{\r\n  \"message\": \"Bad credentials\",\r\n  \"status\": \"401\"\r\n}"

-- | gh 2.106's @gh api -i@ output for a GET, captured, fields and body trimmed.
ok :: Text
ok =
    "HTTP/2.0 200 OK\n\
    \Cache-Control: private, max-age=60, s-maxage=60\r\n\
    \Content-Type: application/json; charset=utf-8\r\n\
    \X-Github-Api-Version-Selected: 2022-11-28\r\n\
    \X-Ratelimit-Limit: 5000\r\n\
    \X-Ratelimit-Remaining: 4999\r\n\
    \X-Ratelimit-Reset: 1797314021\r\n\
    \X-Ratelimit-Resource: core\r\n\
    \\r\n\
    \{\"name\":\"LICENSE\"}"
