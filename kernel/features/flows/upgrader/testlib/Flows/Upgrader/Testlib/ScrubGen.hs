{- | Bodies for the scrub properties: clean prose, repo-relative paths,
versions and hashes, with hits of every class planted among them. Every
local name, address and deny word is built at runtime: the repo is public.
-}
module Flows.Upgrader.Testlib.ScrubGen (
    Names (..),
    Dirty (..),
    contextOf,
    coveredClasses,
    dotted,
    genNames,
    genCleanBody,
    genDirtyBody,
    genGluedBody,
    nameBehindSecret,
    repoNamed,
    token,
) where

import Data.Char (toUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Flows.Upgrader.Logic.Scrub (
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
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric (showHex)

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
not planted is a public one, as @actions/checkout@ is.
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
    answer name = Map.findWithDefault Public name answers

-- | A name the test spells right: a typo is a test bug, so it throws.
repoNamed :: Text -> RepoName
repoNamed name =
    fromMaybe (error ("no owner/name: " <> Text.unpack name)) (parseRepoName name)

-- | The classes the bodies plant: every one.
coveredClasses :: [Class]
coveredClasses = [minBound ..]

{- | Names no redacted text hides in a text the scrub keeps, so that a
planted text in the output is a leak and nothing else.
-}
genNames :: Gen Names
genNames = Gen.filter apart $ do
    user <- genName
    hostLabel <- genName
    domain <- Gen.element ["", ".lan", ".local"]
    -- An empty deny file has its unit test; here each body may plant a word.
    deny <- Gen.list (Range.linear 1 3) genDenyWord
    repos <- Gen.list (Range.linear 1 3) genRepo
    secrets <- Gen.list (Range.linear 1 2) genSecret
    pure
        Names {user, hostLabel, hostName = hostLabel <> domain, deny, repos, secrets}
  where
    apart names =
        length (nubOrd (map fst names.repos)) == length names.repos
            && and
                [ not (Text.toLower hidden `Text.isInfixOf` Text.toLower kept)
                | hidden <-
                    names.deny
                        <> [names.hostLabel, names.hostName]
                        <> map fst redacted
                , kept <- "zqowner/zqrepo" : map fst left
                ]
      where
        (redacted, left) = partition (isRedacted . snd) names.repos

-- | gh's answers that redact a repository however a body names it.
isRedacted :: Visibility -> Bool
isRedacted = \case
    Private -> True
    Internal -> True
    Public -> False
    NotFound -> False

{- | A body with hits planted, and each text of them that must not survive
the scrub, in any case.
-}
data Dirty = Dirty {body :: Text, planted :: [Text]}
    deriving stock (Show)

genCleanBody :: Gen Text
genCleanBody = (.body) <$> genBody separators ((,[]) <$> genClean)

genDirtyBody :: Names -> Gen Dirty
genDirtyBody names = genBody separators (genFragment 1 names)

{- | Fragments glued with no separator, so a hit ends where the next one
starts: a body to look for a name the scan asks gh about but
'repoCandidates' missed. Glued fragments hide each other's hits, so this
body plants nothing to check. A name right behind a secret or an address
is the case 'repoCandidates' looks behind a redaction for, so it is
planted often rather than left to chance.
-}
genGluedBody :: Names -> Gen Text
genGluedBody names =
    Text.concat
        <$> Gen.list
            (Range.linear 0 12)
            (Gen.frequency [(4, fst <$> genFragment 3 names), (1, nameBehindHit)])
  where
    nameBehindHit = do
        hit <- Gen.choice [Gen.element names.secrets, genIp]
        (repo, _) <- Gen.element names.repos
        (hit <>) <$> genCased repo

-- | A repository's name, in any case, starts right where a secret ends.
nameBehindSecret :: Names -> Text -> Bool
nameBehindSecret names body =
    or
        [ Text.toLower repo
            `Text.isPrefixOf` Text.toLower (Text.drop (Text.length found) rest)
        | found <- names.secrets
        , (_, rest) <- Text.breakOnAll found body
        , (repo, _) <- names.repos
        ]

-- | A clean fragment or, WEIGHT times as often, a planted hit.
genFragment :: Int -> Names -> Gen (Text, [Text])
genFragment weight names =
    Gen.frequency [(1, (,[]) <$> genClean), (weight, genPlanted names)]

separators :: [Text]
separators = [" ", "\n", "\r\n", ", ", ". ", ": ", " - "]

{- | Fragments, each wrapped as Markdown might and set apart by one of the
separators, with what they planted.
-}
genBody :: [Text] -> Gen (Text, [Text]) -> Gen Dirty
genBody between genOne = do
    fragments <- Gen.list (Range.linear 0 12) fragment
    pure Dirty {body = foldMap fst fragments, planted = foldMap snd fragments}
  where
    fragment = do
        wrap <- Gen.element [id, around "`" "`", around "(" ")", around "**" "**"]
        (text, planted) <- genOne
        separator <- Gen.element between
        pure (wrap text <> separator, planted)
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
            , "git@github.com:zqowner/zqrepo.git"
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

-- | A hit and the texts of it the scrub must remove.
genPlanted :: Names -> Gen (Text, [Text])
genPlanted names =
    Gen.choice $
        [named =<< Gen.element names.deny | not (null names.deny)]
            <> [ glued (whole <$> genAbsPath)
               , whole <$> genUserHost names
               , whole <$> genEmail
               , glued (whole <$> genIp)
               , glued ((,[names.user]) <$> genUserPath names)
               , named =<< Gen.element [names.hostLabel, names.hostName]
               , genRepoMention =<< Gen.element names.repos
               , whole <$> Gen.element names.secrets
               ]
  where
    whole text = (text, [text])
    named word = (,[word]) <$> genCased word

{- | A shape class's hit, sometimes glued to a character before it: shape
classes match whatever precedes them (ruling :197). No letter: a letter
before a drive makes a longer word.
-}
glued :: Gen (Text, [Text]) -> Gen (Text, [Text])
glued genHit = do
    glue <- Gen.element ["", ";", "&", ".", "=", "host:"]
    (text, planted) <- genHit
    pure (glue <> text, planted)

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
    -- The leading address of a host name such as nip.io's.
    suffix <- Gen.element ["", ".nip.io"]
    first <- hex <$> Gen.int (Range.linear 0x2400 0x2fff)
    groups <- Gen.list (Range.singleton 7) genGroup
    (<> suffix)
        <$> Gen.element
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

{- | Each way a body names a repository on GitHub, in any case, and what of
it must go: a private or internal name wherever it stands, and a GitHub
reference to a name gh cannot see.
-}
genRepoMention :: (Text, Visibility) -> Gen (Text, [Text])
genRepoMention (repo, visibility) = do
    cased <- genCased repo
    mention <-
        Gen.element
            [ Left cased
            , Left (cased <> "/pull/3")
            , Right (cased <> "#12")
            , Right (cased <> "@v1.2")
            , Right ("github.com/" <> cased)
            , Right ("https://github.com/" <> cased <> "/blob/main/x.md")
            , Right ("https://www.github.com/" <> cased <> ".git")
            , Right ("https://raw.githubusercontent.com/" <> cased <> "/main/x")
            , Right ("https://api.github.com/repos/" <> cased)
            , Right ("git@github.com:" <> cased <> ".git")
            , Right ("ssh://git@github.com/" <> cased)
            , Right ("git://github.com/" <> cased)
            , Right ("//github.com/" <> cased)
            , Right ("https://zq@github.com/" <> cased)
            , Right ("github:" <> cased)
            , Right ("https://codeload.github.com/" <> cased <> "/tar.gz/main")
            , Right ("https://gist.github.com/" <> cased)
            , Right ("x;github.com/" <> cased)
            ]
    let text = either id id mention
    pure $ case (visibility, mention) of
        (Private, _) -> (text, [repo])
        (Internal, _) -> (text, [repo])
        (NotFound, Right _) -> (text, [text])
        (NotFound, Left _) -> (text, [])
        (Public, _) -> (text, [])

{- | A key as gitleaks finds one: high in entropy, base64 letters, so some
hold a slash and look like a repository.
-}
genSecret :: Gen Text
genSecret =
    ("zq" <>)
        <$> Gen.text
            (Range.linear 24 40)
            (Gen.frequency [(30, Gen.alphaNum), (1, Gen.element ("+/" :: String))])

-- | A path through the user's directory: an absolute or a relative one.
genUserPath :: Names -> Gen Text
genUserPath names = do
    segment <- genSegment
    Gen.element
        [ "~" <> names.user
        , "~" <> names.user <> "/" <> segment
        , "/data/" <> names.user <> "/" <> segment
        , "../../home/" <> names.user <> "/" <> segment
        , "home/" <> names.user
        , "Users\\" <> names.user <> "\\" <> segment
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
genGroup = hex <$> Gen.int (Range.linear 0 0xffff)

hex :: Int -> Text
hex = Text.pack . flip showHex ""

dotted :: [Int] -> Text
dotted = Text.intercalate "." . map (Text.pack . show)

-- | LENGTH letters and digits from a fixed SEED: high in entropy, as a key is.
token :: Int -> Int -> Text
token len = Text.pack . take len . map pick . drop 1 . iterate step
  where
    step x = (x * 1103515245 + 12345) `mod` 2147483648
    pick x = alphabet !! ((x `div` 65536) `mod` length alphabet)
    alphabet = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']
