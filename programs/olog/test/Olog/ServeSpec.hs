module Olog.ServeSpec (spec) where

import Data.Text qualified as Text
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Network.HTTP.Types (
    methodDelete,
    methodGet,
    methodHead,
    methodPost,
    status404,
    status405,
 )
import Olog.Gen (slug)
import Olog.Serve (
    Host (..),
    Port (..),
    Reply (..),
    Route (..),
    Target (..),
    hostText,
    indexHtml,
    indexReply,
    notAllowed,
    notFound,
    parseHost,
    parsePort,
    route,
    svgReply,
 )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "olog serve" $ do
    describe "routes" $ do
        it "GET and HEAD of /olog/ to the index" $
            map (`route` ["olog", ""]) [methodGet, methodHead]
                `shouldBe` replicate 2 (Found Index)

        it "GET and HEAD of /olog/<slug>.svg to its drawing" $
            map (`route` ["olog", "levels.svg"]) [methodGet, methodHead]
                `shouldBe` replicate 2 (Found (Drawing levels))

        it "another method on a known path to 405" $
            [route methodPost ["olog", ""], route methodDelete ["olog", "levels.svg"]]
                `shouldBe` [NotAllowed, NotAllowed]

        it "every other path to 404, traversal and encoded slashes too" $
            map
                (route methodGet)
                [ []
                , ["olog"]
                , ["olog", "levels"]
                , ["olog", "levels.png"]
                , ["olog", "..svg"]
                , ["olog", "...svg"]
                , ["olog", "../x.svg"]
                , ["olog", "a/b.svg"]
                , ["olog", "levels", "olog.svg"]
                , ["other", "levels.svg"]
                ]
                `shouldBe` replicate 10 NotFound

        it "an unknown path with another method to 404, not 405" $
            route methodPost ["x"] `shouldBe` NotFound

    describe "replies" $ do
        it "serves an SVG as image/svg+xml with the CSP" $
            (svgReply "<svg/>").headers
                `shouldBe` [ ("Content-Type", "image/svg+xml")
                           , ("Content-Security-Policy", csp)
                           , ("X-Content-Type-Options", "nosniff")
                           , ("Cache-Control", "no-cache")
                           ]

        it "serves the index as UTF-8 HTML with the CSP" $
            lookup "Content-Type" (indexReply []).headers
                `shouldBe` Just "text/html; charset=utf-8"

        it "the index's CSP is the SVG's" $
            lookup "Content-Security-Policy" (indexReply []).headers
                `shouldBe` Just csp

        it "405 names the allowed methods" $
            (notAllowed.status, notAllowed.headers)
                `shouldBe` (status405, [("Allow", "GET, HEAD")])

        it "404 is not found" $
            notFound.status `shouldBe` status404

    it "the index links each slug in the order given" $
        filter
            ("<li>" `Text.isPrefixOf`)
            (Text.lines (indexHtml (map slug ["a", "b.c"])))
            `shouldBe` [ "<li><a href=\"a.svg\">a</a></li>"
                       , "<li><a href=\"b.c.svg\">b.c</a></li>"
                       ]

    it "reads a port of 0 to 65535" $
        map parsePort ["0", "3098", "65535"]
            `shouldBe` map Just [Port 0, Port 3098, Port 65535]

    it "refuses a port out of range or not a number" $
        map parsePort ["65536", "-1", "x"] `shouldBe` [Nothing, Nothing, Nothing]

    it "reads back every address it writes" $ hedgehog $ do
        let octet = Gen.word8 Range.constantBounded
        host <- forAll (Host <$> ((,,,) <$> octet <*> octet <*> octet <*> octet))
        parseHost (hostText host) === Just host

    it "reads a dotted quad" $
        map parseHost ["0.0.0.0", "100.64.1.2"]
            `shouldBe` map Just [Host (0, 0, 0, 0), Host (100, 64, 1, 2)]

    it "refuses an address not in canonical dotted decimal" $
        map
            parseHost
            [ "256.0.0.1"
            , "1.2.3"
            , "1.2.3.4.5"
            , "01.2.3.4"
            , "1..2.3"
            , " 1.2.3.4"
            , "-1.2.3.4"
            , "::1"
            , "localhost"
            ]
            `shouldBe` replicate 9 Nothing
  where
    csp = "default-src 'none'; style-src 'unsafe-inline'; font-src data:; sandbox"
    levels = slug "levels"
