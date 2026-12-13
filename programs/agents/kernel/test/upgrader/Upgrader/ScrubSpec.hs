{- | The pure scrub: per class a hit and a near miss, then the three
properties. Names, hosts and addresses are built at runtime: the repo is
public, so none appears as a literal.
-}
module Upgrader.ScrubSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (cover, forAll, (===))
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)
import Upgrader.Scrub (
    Class (..),
    Column (..),
    Context (..),
    Hit (..),
    HostName (..),
    Line (..),
    RepoName (..),
    Scrubbed (..),
    UserName (..),
    classId,
    parseDenyFile,
    parseDenyWord,
    renderHit,
    scrub,
 )
import Upgrader.ScrubGen (
    contextOf,
    coveredClasses,
    genCleanBody,
    genDirtyBody,
    genNames,
 )

spec :: Spec
spec = do
    describe "the contract" $ do
        it "names every class by its I2 id" $
            map classId [minBound ..]
                `shouldBe` [ "secret"
                           , "deny-list"
                           , "abs-path"
                           , "user-host"
                           , "email"
                           , "private-repo"
                           , "ip"
                           , "user"
                           , "host"
                           ]
        it "prints a hit as its class, a tab and line:column" $
            renderHit (Hit UserHost (Line 3) (Column 12))
                `shouldBe` "user-host\t3:12"

    describe "the deny file" $ do
        it "takes one trimmed word per line, skipping blanks and comments" $
            scrub
                (withDeny "  Acme Corp \n\n# a comment\nzqcodename\r\n")
                "acme corp and ZQCODENAME"
                `shouldBe` Scrubbed
                    "[redacted:deny-list] and [redacted:deny-list]"
                    [hit DenyList 1 1, hit DenyList 1 15]
        it "may be empty" $
            scrub (withDeny "") "nothing here" `shouldBe` Scrubbed "nothing here" []
        it "builds no word from a blank line or a comment" $
            mapMaybe parseDenyWord ["", "   ", "# acme", "  #acme"] `shouldBe` []

    describe "deny-list" $ do
        it "redacts a word in any case, whole" $
            redactsWhole DenyList (withDeny "acme") "ACME"
        it "takes a word with punctuation, bounded by any non-letter" $
            scrub (withDeny "acme.io") "(acme.io_x)"
                `shouldBe` Scrubbed "([redacted:deny-list]_x)" [hit DenyList 1 2]
        it "leaves the word inside a longer one, camelCase too" $
            leaves (withDeny "acme") "acmeapp AcmeApp"

    describe "abs-path" $ do
        it "redacts a path under a system root, whole" $
            redacts AbsPath "/usr/local/bin/tool"
        it "redacts a path after = or inside brackets" $
            scrub context "PATH=/nix/store/abc-x/bin [x](/tmp/a/b)"
                `shouldBe` Scrubbed
                    "PATH=[redacted:abs-path] [x]([redacted:abs-path])"
                    [hit AbsPath 1 6, hit AbsPath 1 31]
        it "leaves the full stop that ends a sentence" $
            scrub context "see /etc/nix/nix.conf."
                `shouldBe` Scrubbed "see [redacted:abs-path]." [hit AbsPath 1 5]
        it "redacts a home path, a Windows path, a UNC share and a file URI" $
            mapM_
                (redacts AbsPath)
                ["~/notes/a.md", "C:\\Users\\x\\a.txt", "\\\\srv\\share", "file:///var/x"]
        it "leaves web routes, slash commands, URLs and relative paths" $
            leaves
                context
                "/api/v1/orders /10x-engineer https://github.com/usr/bin docs/adr/0001.md /home"

    describe "user-host" $ do
        it "redacts the local user at any host" $
            redacts UserHost (userName <> "@buildbox")
        it "redacts anyone at the local host, dotted or not" $
            mapM_ (redacts UserHost) ["root@" <> hostLabel, "root@" <> hostLabel <> ".lan"]
        it "leaves another machine's user@host and an action's ref" $
            leaves context "root@buildbox actions/checkout@v4 pkg@1.2.3 @scope/pkg"

    describe "email" $ do
        it "redacts an address with a dotted domain" $
            redacts Email "jane.doe+ci@mail.example-corp.io"
        it "redacts a Unicode local part" $
            redacts Email "jörg@mail.de"
        it "redacts an address at a .local machine" $
            redacts Email "x@box.local"
        it "leaves RFC 2606 domains and git's SSH user" $
            leaves context "dev@example.com a@b.test x@y.example git@github.com"
        it "leaves an all-numeric top-level label" $
            leaves context "tool@2.0.1"

    describe "ip" $ do
        it "redacts an IPv4 address" $
            redacts Ip (dotted [10, 20, 30, 40])
        it "redacts an IPv4 address with its port" $
            redacts Ip (dotted [10, 20, 30, 40] <> ":8080")
        it "redacts an IPv6 address, compressed or full" $
            mapM_
                (redacts Ip)
                [ colons ["2400", "cafe", "", "1"]
                , colons ["2a00", "1", "2", "3", "4", "5", "6", "7"]
                ]
        it "redacts a bare four-part version: the false positive we accept" $
            redacts Ip (dotted [1, 2, 3, 4])
        it "leaves the documentation ranges and loopback" $
            leaves context . Text.unwords $
                [ dotted [192, 0, 2, 1]
                , dotted [198, 51, 100, 7]
                , dotted [203, 0, 113, 9]
                , dotted [233, 252, 0, 1]
                , dotted [127, 0, 0, 1]
                , colons ["2001", "db8", "", "1"]
                , colons ["3fff", "", "1"]
                , colons ["", "1"]
                ]
        it "leaves a type signature, a time, a version and a hash" $
            leaves context "x :: Int 12:30:45 v1.2.3.4 1.2.3 46df6d2 1.2.3.4.5"

    describe "user" $ do
        it "redacts a home by tilde and a path through the user's directory" $
            mapM_ (redacts User) ["~" <> userName, "/data/" <> userName <> "/notes"]
        it "leaves the name as a word and in a relative path" $
            leaves context (userName <> " ran profiles/" <> userName <> "/x")

    describe "host" $ do
        it "redacts the host's first label and its full name, in any case" $
            mapM_ (redacts Host) [Text.toUpper hostLabel, hostLabel <> ".lan"]
        it "leaves the name inside a longer word" $
            leaves context (hostLabel <> "x x" <> hostLabel)
        it "never redacts localhost" $
            leaves context {host = HostName "localhost"} "localhost"

    describe "one scan" $ do
        it "takes the longest match: a path through the user's home" $
            redacts AbsPath ("/home/" <> userName <> "/x")
        it "breaks a tie by class order: user@host before email" $
            redacts UserHost (userName <> "@" <> hostLabel <> ".lan")
        it "keeps an existing placeholder, even of a class named like the host" $
            scrub context {host = HostName "host"} "[redacted:host] host"
                `shouldBe` Scrubbed "[redacted:host] [redacted:host]" [hit Host 1 17]
        it "counts lines by LF only, a CR as a column, in input coordinates" $
            scrub context ("a /tmp/a/b\r\n\r" <> hostLabel <> " " <> hostLabel)
                `shouldBe` Scrubbed
                    "a [redacted:abs-path]\r\n\r[redacted:host] [redacted:host]"
                    [hit AbsPath 1 3, hit Host 2 2, hit Host 2 8]

    describe "properties" $ do
        it "P-s1: no class matches the output" $ hedgehog $ do
            names <- forAll genNames
            body <- forAll (genDirtyBody names)
            let ctx = contextOf names
                out = scrub ctx body
            coverClasses out
            (scrub ctx out.body).hits === []
        it "P-s2: scrubbing the output gives it back with no hits" $ hedgehog $ do
            names <- forAll genNames
            body <- forAll (genDirtyBody names)
            let ctx = contextOf names
                out = scrub ctx body
            coverClasses out
            scrub ctx out.body === Scrubbed out.body []
        it "P-s3: a clean body comes back unchanged with no hits" $ hedgehog $ do
            ctx <- contextOf <$> forAll genNames
            body <- forAll genCleanBody
            cover 5 "clean body" (not (Text.null body))
            scrub ctx body === Scrubbed body []
  where
    coverClasses out = do
        cover 5 "clean body" (null out.hits)
        mapM_
            ( \cls ->
                cover
                    5
                    (fromString (Text.unpack (classId cls)))
                    (cls `elem` map (.hitClass) out.hits)
            )
            coveredClasses

-- | The body @see <x> now@ comes back with x replaced whole, as one hit.
redacts :: Class -> Text -> Expectation
redacts cls = redactsWhole cls context

redactsWhole :: Class -> Context -> Text -> Expectation
redactsWhole cls ctx x =
    scrub ctx ("see " <> x <> " now")
        `shouldBe` Scrubbed ("see [redacted:" <> classId cls <> "] now") [hit cls 1 5]

leaves :: Context -> Text -> Expectation
leaves ctx body = scrub ctx body `shouldBe` Scrubbed body []

hit :: Class -> Int -> Int -> Hit
hit cls line column = Hit cls (Line line) (Column column)

withDeny :: Text -> Context
withDeny file = context {deny = parseDenyFile file}

-- | Built at runtime, so no real-looking name sits in the source.
userName, hostLabel :: Text
userName = "zq" <> "dev"
hostLabel = "zq" <> "box"

context :: Context
context =
    Context
        { user = UserName userName
        , host = HostName (hostLabel <> ".lan")
        , target = RepoName ("zqowner/" <> "zqrepo")
        , deny = []
        , visibility = Map.empty
        , secrets = []
        }

dotted :: [Int] -> Text
dotted = Text.intercalate "." . map (Text.pack . show)

colons :: [Text] -> Text
colons = Text.intercalate ":"
