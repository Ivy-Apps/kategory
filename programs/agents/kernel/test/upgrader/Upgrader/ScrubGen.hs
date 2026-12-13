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
    repoNamed,
    token,
) where

import Data.Char (toUpper)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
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
    RepoName,
    Span (..),
    UserName (..),
    Visibility (..),
    parseDenyWord,
    parseRepoName,
    repoCandidates,
 )

-- | The local facts a context holds, kept as text so a body can plant them.
data Names = Names
    { user :: Text
    , hostLabel :: Text
    , hostName :: Text
    , deny :: [Text]
    , repos :: [(Text, Visibility)]
    -- ^ @owner/name@ and what gh says of it
    , secrets :: [Text]
    -- ^ what gitleaks finds
    }
    deriving stock (Show)

{- | The facts the shell gathers about this body: gitleaks' find of every
secret, and gh's answer for every repository a scan may ask about. A name
not planted is one gh cannot see.
-}
contextOf :: Names -> Text -> Context
contextOf names body =
    Context
        { user = UserName names.user
        , host = HostName names.hostName
        , target = repoNamed "zqowner/zqrepo"
        , deny = mapMaybe parseDenyWord names.deny
        , visibility = Map.fromSet answer (repoCandidates secrets body)
        , secrets
        }
  where
    secrets =
        [ Span at (at + Text.length found)
        | found <- names.secrets
        , (front, _) <- Text.breakOnAll found body
        , let at = Text.length front
        ]
    answers =
        Map.fromList
            [(name, v) | (repo, v) <- names.repos, Just name <- [parseRepoName repo]]
    answer name = Map.findWithDefault NotFound name answers

-- | A name the test spells right: a typo is a test bug, so it throws.
repoNamed :: Text -> RepoName
repoNamed name =
    fromMaybe (error ("no owner/name: " <> Text.unpack name)) (parseRepoName name)

-- | The classes the bodies plant: every one.
coveredClasses :: [Class]
coveredClasses = [minBound ..]

genNames :: Gen Names
genNames = do
    user <- genName
    hostLabel <- genName
    domain <- Gen.element ["", ".lan", ".local"]
    deny <- Gen.list (Range.linear 0 3) genDenyWord
    repos <- Gen.list (Range.linear 1 3) genRepo
    secrets <- Gen.list (Range.linear 1 2) genSecret
    pure
        Names {user, hostLabel, hostName = hostLabel <> domain, deny, repos, secrets}

genCleanBody :: Gen Text
genCleanBody = genBody genClean

genDirtyBody :: Names -> Gen Text
genDirtyBody names =
    genBody (Gen.frequency [(1, genClean), (1, genPlanted names)])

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

{- | No clean fragment holds "zq" but the target repository, which no class
matches, so a local name never hits by chance.
-}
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
            , "zqowner/zqrepo"
            , "zqowner/zqrepo#12"
            , "https://github.com/zqowner/zqrepo/pull/7"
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
               , genRepoMention =<< Gen.element (map fst names.repos)
               , Gen.element names.secrets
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

{- | A repository gh calls private, internal or public, or one it cannot
see: the last two must stay.
-}
genRepo :: Gen (Text, Visibility)
genRepo = do
    owner <- genName
    name <- (<>) <$> genName <*> Gen.element ["", "-cli", ".js", "_2"]
    visibility <- Gen.element [Private, Private, Internal, Public, NotFound]
    pure (owner <> "/" <> name, visibility)

-- | Each way a body names a repository on GitHub, in any case.
genRepoMention :: Text -> Gen Text
genRepoMention repo = do
    cased <- genCased repo
    Gen.element
        [ cased
        , cased <> "#12"
        , cased <> "@v1.2"
        , "github.com/" <> cased
        , "https://github.com/" <> cased <> "/blob/main/x.md"
        , "https://www.github.com/" <> cased <> ".git"
        , "https://raw.githubusercontent.com/" <> cased <> "/main/x"
        , "https://api.github.com/repos/" <> cased
        , "git@github.com:" <> cased <> ".git"
        , "ssh://git@github.com/" <> cased
        ]

{- | A key as gitleaks finds one: high in entropy, base64 letters, so some
hold a slash and look like a repository.
-}
genSecret :: Gen Text
genSecret =
    ("zq" <>)
        <$> Gen.text
            (Range.linear 24 40)
            (Gen.frequency [(30, Gen.alphaNum), (1, Gen.element ("+/" :: String))])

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

-- | LENGTH letters and digits from a fixed SEED: high in entropy, as a key is.
token :: Int -> Int -> Text
token len seed = Text.pack (take len (map pick (drop 1 (iterate step seed))))
  where
    step x = (x * 1103515245 + 12345) `mod` 2147483648
    pick x = alphabet !! ((x `div` 65536) `mod` length alphabet)
    alphabet = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']
