{- | Bodies for the scrub properties: clean prose, repo-relative paths,
versions and hashes, with hits of every class planted among them. Every
local name, address and deny word is built at runtime: the repo is public.
-}
module Upgrader.ScrubGen (
    Names (..),
    contextOf,
    coveredClasses,
    genNames,
    genCleanBody,
    genDirtyBody,
) where

import Data.Char (toUpper)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric (showHex)
import Upgrader.Scrub (
    Class (..),
    Context (..),
    HostName (..),
    RepoName (..),
    UserName (..),
    parseDenyWord,
 )

-- | The local facts a context holds, kept as text so a body can plant them.
data Names = Names
    { user :: Text
    , hostLabel :: Text
    , hostName :: Text
    , deny :: [Text]
    }
    deriving stock (Show)

contextOf :: Names -> Context
contextOf names =
    Context
        { user = UserName names.user
        , host = HostName names.hostName
        , target = RepoName "zqowner/zqrepo"
        , deny = mapMaybe parseDenyWord names.deny
        , visibility = Map.empty
        , secrets = []
        }

{- | The classes the bodies plant. Private-repo and secret hits need gh
answers and gitleaks spans in the context, which 'contextOf' leaves empty.
-}
coveredClasses :: [Class]
coveredClasses = [DenyList, AbsPath, UserHost, Email, Ip, User, Host]

genNames :: Gen Names
genNames = do
    user <- genName
    hostLabel <- genName
    domain <- Gen.element ["", ".lan", ".local"]
    deny <- Gen.list (Range.linear 0 3) genDenyWord
    pure Names {user, hostLabel, hostName = hostLabel <> domain, deny}

genCleanBody :: Gen Text
genCleanBody = genBody genClean

genDirtyBody :: Names -> Gen Text
genDirtyBody names =
    genBody (Gen.frequency [(3, genClean), (2, genPlanted names)])

-- | Fragments, each wrapped as Markdown might and set apart by a separator.
genBody :: Gen Text -> Gen Text
genBody genFragment =
    Text.concat <$> Gen.list (Range.linear 0 12) fragment
  where
    fragment = do
        wrap <- Gen.element [id, around "`" "`", around "(" ")", around "**" "**"]
        text <- genFragment
        separator <- Gen.element [" ", "\n", "\r\n", ", ", ". ", ": ", " - "]
        pure (wrap text <> separator)
    around open close text = open <> text <> close

-- | No clean fragment holds "zq", so a local name never hits by chance.
genClean :: Gen Text
genClean =
    Gen.choice
        [ Gen.element
            [ "the"
            , "build"
            , "fails"
            , "on"
            , "step"
            , "three"
            , "docs/adr/0001.md"
            , "1.2.3"
            , "v4.1.0"
            , "actions/checkout@v4"
            , "pkg@1.2.3"
            , "/api/v1/orders"
            , "/10x-engineer"
            , "dev@example.com"
            , "git@github.com"
            , "x :: Int"
            , "12:30:45"
            , "https://github.com/"
            , "and/or"
            , "100%"
            , "C++"
            , "[redacted:host]"
            ]
        , Gen.text (Range.linear 7 40) Gen.hexit
        , genDocumentationIp
        ]

-- | Addresses RFC 5737, RFC 3849 and RFC 9637 set aside, and loopback.
genDocumentationIp :: Gen Text
genDocumentationIp = do
    octet <- Gen.int (Range.linear 0 255)
    group <- genGroup
    Gen.element
        [ dotted [192, 0, 2, octet]
        , dotted [198, 51, 100, octet]
        , dotted [203, 0, 113, octet]
        , dotted [127, 0, 0, octet]
        , "2001:db8::" <> group
        , "3fff::" <> group
        , "::1"
        ]

genPlanted :: Names -> Gen Text
genPlanted names =
    Gen.choice $
        [genCased =<< Gen.element names.deny | not (null names.deny)]
            <> [ genAbsPath
               , genUserHost names
               , genEmail
               , genIp
               , genUserPath names
               , genCased =<< Gen.element [names.hostLabel, names.hostName]
               ]

genAbsPath :: Gen Text
genAbsPath = do
    root <- Gen.element ["usr", "home", "etc", "nix", "tmp", "var", "Users", "opt"]
    segment <- genSegment
    Gen.element
        [ "/" <> root <> "/" <> segment
        , "~/" <> segment
        , "C:\\Users\\" <> segment
        , "\\\\" <> segment <> "\\share"
        , "file:///" <> root <> "/" <> segment
        ]

genUserHost :: Names -> Gen Text
genUserHost names = do
    other <- Gen.text (Range.linear 1 6) Gen.lower
    Gen.element
        [ names.user <> "@" <> other
        , other <> "@" <> names.hostLabel
        , names.user <> "@" <> names.hostName
        ]

genEmail :: Gen Text
genEmail = do
    local <- Gen.text (Range.linear 1 8) Gen.lower
    extra <- Gen.element ["", ".x", "+ci", "ö"]
    label <- Gen.text (Range.linear 2 8) Gen.lower
    tld <- Gen.element ["com", "io", "org", "dev"]
    pure (local <> extra <> "@" <> label <> "." <> tld)

-- | Outside loopback and every documentation range.
genIp :: Gen Text
genIp = do
    octets <-
        (:) <$> Gen.int (Range.linear 10 126) <*> Gen.list (Range.singleton 3) genOctet
    port <- Gen.element ["", ":443", ":8080"]
    first <- Text.pack . flip showHex "" <$> Gen.int (Range.linear 0x2400 0x2fff)
    groups <- Gen.list (Range.singleton 7) genGroup
    Gen.element
        [ dotted octets <> port
        , Text.intercalate ":" (first : groups)
        , Text.intercalate ":" (first : take 1 groups)
            <> "::"
            <> Text.concat (drop 6 groups)
        ]
  where
    genOctet = Gen.int (Range.linear 0 255)

genUserPath :: Names -> Gen Text
genUserPath names = do
    segment <- genSegment
    Gen.element
        [ "~" <> names.user
        , "~" <> names.user <> "/" <> segment
        , "/data/" <> names.user <> "/" <> segment
        ]

genName :: Gen Text
genName = ("zq" <>) <$> Gen.text (Range.linear 2 8) Gen.lower

-- | A deny word, some with a non-ASCII letter, punctuation or a space.
genDenyWord :: Gen Text
genDenyWord = do
    word <- genName
    umlaut <- Gen.element ["", "ü"]
    suffix <- Gen.element ["", ".io", "-corp", " labs"]
    pure (word <> umlaut <> suffix)

-- | The text with each letter in either case.
genCased :: Text -> Gen Text
genCased = fmap Text.pack . traverse (\c -> Gen.element [c, toUpper c]) . Text.unpack

genSegment :: Gen Text
genSegment = Gen.text (Range.linear 1 8) Gen.alphaNum

genGroup :: Gen Text
genGroup = Text.pack . flip showHex "" <$> Gen.int (Range.linear 0 0xffff)

dotted :: [Int] -> Text
dotted = Text.intercalate "." . map (Text.pack . show)
