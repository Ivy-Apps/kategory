{- | The pure scrub: per class a hit and a near miss, then the three
properties. Names, hosts and addresses are built at runtime: the repo is
public, so none appears as a literal.
-}
module Flows.Upgrader.Logic.ScrubSpec (spec) where

import Control.Exception (evaluate)
import Data.Bifunctor (first)
import Data.Either (isLeft)
import Data.Foldable (traverse_)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Flows.Upgrader.Logic.Scrub (
    Class (..),
    Column (..),
    Context (..),
    Hit (..),
    HostName (..),
    Line (..),
    Scrubbed (..),
    Span (..),
    UserName (..),
    Visibility (..),
    classId,
    ghAnswer,
    parseDenyFile,
    parseDenyWord,
    renderHit,
    repoCandidates,
    scrub,
 )
import Flows.Upgrader.Testlib.ScrubGen (
    Dirty (..),
    contextOf,
    coveredClasses,
    dotted,
    genCleanBody,
    genDirtyBody,
    genGluedBody,
    genNames,
    nameBehindSecret,
    repoNamed,
    token,
 )
import Hedgehog (cover, eval, forAll, (===))
import System.Exit (ExitCode (..))
import System.Timeout (timeout)
import Test.Hspec (
    Expectation,
    Spec,
    anyErrorCall,
    describe,
    it,
    shouldBe,
    shouldSatisfy,
    shouldThrow,
 )
import Test.Hspec.Hedgehog (hedgehog)
import Test.Hspec.QuickCheck (modifyMaxSuccess)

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
            traverse_
                (redacts AbsPath)
                ["~/notes/a.md", "C:\\Users\\x\\a.txt", "\\\\srv\\share", "file:///var/x"]
        it "redacts a path glued to a flag" $
            scrub context "cc -I/usr/include/x --prefix=/opt/zq/a"
                `shouldBe` Scrubbed
                    "cc -I[redacted:abs-path] --prefix=[redacted:abs-path]"
                    [hit AbsPath 1 6, hit AbsPath 1 30]
        it "leaves web routes, slash commands, URLs and relative paths" $
            leaves
                context
                "/api/v1/orders /10x-engineer https://github.com/usr/bin docs/adr/0001.md /home"
        it "redacts a path whatever character precedes it" $
            scrub context "x;/tmp/a/b a&/etc/x ../../var/x"
                `shouldBe` Scrubbed
                    "x;[redacted:abs-path] a&[redacted:abs-path] ../..[redacted:abs-path]"
                    [hit AbsPath 1 3, hit AbsPath 1 14, hit AbsPath 1 26]
        it "leaves the path of a URL after its host, and a drive inside a word" $
            leaves context "https://example.com/usr/bin/x see:/api/v1"
        it "redacts a local path after a colon behind a web URL in one token" $
            redactsAfter
                AbsPath
                "NIX_PATH=nixpkgs=https://github.com/zqo/zqn/x.tar.gz:"
                ("/home/" <> userName <> "/.nix-defexpr")
        it "redacts a local path after a comma behind a web URL in one token" $
            redactsAfter AbsPath "url=https://zqa/x,cwd=" ("/home/" <> userName <> "/p")
        it "redacts the path of a vscode URL" $
            redactsAfter AbsPath "vscode://file" ("/home/" <> userName <> "/x")
        it "redacts the path of an smb URL" $
            redactsAfter AbsPath ("smb://" <> server) ("/Users/" <> userName <> "/x")
        it "redacts the path of a scheme-relative or UNC-style URL" $
            redactsAfter AbsPath "//wsl$/Ubuntu" ("/home/" <> userName)

    describe "user-host" $ do
        it "redacts the local user at any host" $
            redacts UserHost (userName <> "@buildbox")
        it "redacts anyone at the local host, dotted or not" $
            traverse_
                (redacts UserHost)
                ["root@" <> hostLabel, "root@" <> hostLabel <> ".lan"]
        it "leaves another machine's user@host and an action's ref" $
            leaves context "root@buildbox actions/checkout@v4 pkg@1.2.3 @scope/pkg"

    describe "email" $ do
        it "redacts an address with a dotted domain" $
            redacts Email "jane.doe+ci@mail.example-corp.io"
        it "redacts a Unicode local part" $
            redacts Email "jörg@mail.de"
        it "redacts an address at a .local machine" $
            redacts Email "x@box.local"
        it "redacts an address in decomposed form (NFD)" $
            redacts Email "jo\x0308rg@mu\x0308ller.de"
        it "redacts a local part of every character WHATWG allows" $
            redacts Email "a!b#c$d%e&f'g*h+i/j=k?l^m_n`o{p|q}r~s-t.u@mail.io"
        it "redacts git's SSH user outside a remote URL" $
            redacts Email "git@mail.io"
        it "leaves RFC 2606 domains and git's SSH remote URLs" $
            leaves context . Text.unwords $
                [ "dev@example.com a@b.test x@y.example"
                , "git@github.com:" <> repo <> ".git"
                , "ssh://git@github.com/" <> repo
                ]
        it "leaves an all-numeric top-level label" $
            leaves context "tool@2.0.1"

    describe "ip" $ do
        it "redacts an IPv4 address" $
            redacts Ip (dotted [10, 20, 30, 40])
        it "redacts an IPv4 address with its port" $
            redacts Ip (dotted [10, 20, 30, 40] <> ":8080")
        it "redacts an IPv6 address, compressed or full" $
            traverse_
                (redacts Ip)
                [ colons ["2400", "cafe", "", "1"]
                , colons ["2a00", "1", "2", "3", "4", "5", "6", "7"]
                ]
        it "redacts an IPv4 address right after a label's colon" $
            scrub context ("host:" <> dotted [10, 20, 30, 40] <> ":22")
                `shouldBe` Scrubbed "host:[redacted:ip]" [hit Ip 1 6]
        it "redacts an IPv6 address right after a label's colon" $
            scrub context ("host:" <> colons ["2400", "cafe", "", "1"] <> " label:" <> v6)
                `shouldBe` Scrubbed "host:[redacted:ip] label:[redacted:ip]" [hit Ip 1 6, hit Ip 1 25]
        it "redacts an address whatever character precedes it" $
            scrub context ("x" <> dotted [10, 20, 30, 40] <> " .x" <> v6)
                `shouldBe` Scrubbed "x[redacted:ip] .x[redacted:ip]" [hit Ip 1 2, hit Ip 1 16]
        it "redacts the leading address of a host name and before an ellipsis" $
            scrub
                context
                (dotted [10, 20, 30, 40] <> ".nip.io " <> dotted [10, 20, 30, 41] <> "...done")
                `shouldBe` Scrubbed
                    "[redacted:ip].nip.io [redacted:ip]...done"
                    [hit Ip 1 1, hit Ip 1 20]
        it
            "redacts a bare four-part version, glued to a v too: the false positive we accept"
            $ scrub context (dotted [1, 2, 3, 4] <> " v" <> dotted [1, 2, 3, 4])
                `shouldBe` Scrubbed "[redacted:ip] v[redacted:ip]" [hit Ip 1 1, hit Ip 1 10]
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
        it "leaves a type signature, a time, a version, a hash and a path in code" $
            leaves context "x :: Int 12:30:45 1.2.3 46df6d2 1.2.3.4.5 std::io Self::default"

    describe "user" $ do
        it "redacts a home by tilde" $
            redacts User ("~" <> userName)
        it "redacts the user's segment of any path, whatever precedes it" $
            let body =
                    Text.unwords
                        [ "/data/" <> userName <> "/notes"
                        , "../../home/" <> userName <> "/x"
                        , "home/" <> userName
                        , "x;Users\\" <> userName <> "\\y"
                        ]
             in scrubAsked context body
                    `shouldBe` Scrubbed
                        ( Text.unwords
                            [ "/data/[redacted:user]/notes"
                            , "../..[redacted:abs-path]"
                            , "home/[redacted:user]"
                            , "x;Users\\[redacted:user]\\y"
                            ]
                        )
                        [hit User 1 7, hit AbsPath 1 24, hit User 1 43, hit User 1 57]
        it "leaves the name as a word, a longer segment and in a URL's path" $
            leaves
                context
                (userName <> " ran /data/" <> userName <> "x https://example.com/" <> userName)
        it "redacts the user's segment in a path of no web URL" $ do
            redactsAfter User ("smb://" <> server <> "/data/") userName
            redactsAfter User "url=https://zqa/x,cwd=data/" userName
        it "scans a long token with no space in seconds" $ do
            -- Sized for the cubic scan (a minute and more), not the
            -- quadratic one that stays (a second).
            let bodies = [Text.replicate 2000 "a-", Text.replicate 800 "http-"]
                leftAlone body = scrub (asked context body) body == Scrubbed body []
            done <- timeout (10 * 1000000) (evaluate (all leftAlone bodies))
            done `shouldBe` Just True

    describe "host" $ do
        it "redacts the host's first label and its full name, in any case" $
            traverse_ (redacts Host) [Text.toUpper hostLabel, hostLabel <> ".lan"]
        it "leaves the name inside a longer word" $
            leaves context (hostLabel <> "x x" <> hostLabel)
        it "never redacts localhost" $
            leaves context {host = HostName "localhost"} "localhost"

    describe "secret" $ do
        it "redacts a gitleaks span across lines as one hit at its start" $
            scrub context {secrets = [Span 4 12]} "see zqa\nzqbc now"
                `shouldBe` Scrubbed "see [redacted:secret] now" [hit Secret 1 5]
        it "redacts the rest of a secret another match cut into" $
            scrub (withDeny "zqword") {secrets = [Span 7 15]} "see zqword-tail now"
                `shouldBe` Scrubbed
                    "see [redacted:deny-list][redacted:secret] now"
                    [hit DenyList 1 5, hit Secret 1 11]
        it "redacts a secret on both sides of a placeholder in it" $
            scrub context {secrets = [Span 4 23]} "see ab[redacted:host]cd now"
                `shouldBe` Scrubbed
                    "see [redacted:secret][redacted:host][redacted:secret] now"
                    [hit Secret 1 5, hit Secret 1 22]

    describe "private-repo" $ do
        it "redacts each way a body names a private repository" $
            traverse_ (redactsMention Private) (bareMentions <> references)
        it "redacts one gh cannot see when a GitHub reference names it" $
            traverse_ (redactsMention NotFound) references
        it "redacts nothing a secret holds when a name runs into it" $
            let body = "see zqorg/" <> secret
                secrets = [Span 10 (10 + Text.length secret)]
             in do
                    repoCandidates secrets body `shouldBe` Set.empty
                    scrub context {secrets} body
                        `shouldBe` Scrubbed ("see zqorg/" <> placeholderOf Secret) [hit Secret 1 11]
        it "redacts an internal one, in any case" $
            scrubRepos [(repo, Internal)] (Text.toUpper repo)
                `shouldBe` Scrubbed (placeholderOf PrivateRepo) [hit PrivateRepo 1 1]
        it "leaves a public repository and one gh cannot see" $ do
            leavesRepos [(repo, Public)] ("see " <> repo <> " and github.com/" <> repo)
            leavesRepos [(repo, NotFound)] ("see " <> repo)
        it "asks about each repository once, in lower case, the target too" $
            repoCandidates
                []
                ("Zqorg/Zqapp zqorg/zqapp#3 git@github.com:zqorg/zqlib.git " <> target)
                `shouldBe` Set.fromList (map repoNamed ["zqorg/zqapp", "zqorg/zqlib", target])
        it "asks about the first two segments of a relative path" $
            repoCandidates [] "docs/adr/0001.md"
                `shouldBe` Set.singleton (repoNamed "docs/adr")
        it "asks nothing about an absolute path, a scoped package or a web route" $
            repoCandidates [] "@scope/pkg /usr/bin github.com/ /api/v1"
                `shouldBe` Set.empty
        it "asks nothing about text inside a secret" $
            repoCandidates [Span 4 9] "key ab/cd" `shouldBe` Set.empty
        it "asks about a name right behind a secret, as the scan sees it" $ do
            let body = "zqkey" <> repo
                secrets = [Span 0 5]
            repoCandidates secrets body `shouldBe` Set.singleton (repoNamed repo)
            scrub
                context
                    { secrets
                    , visibility = Map.singleton (repoNamed repo) Private
                    }
                body
                `shouldBe` Scrubbed
                    (placeholderOf Secret <> placeholderOf PrivateRepo)
                    [hit Secret 1 1, hit PrivateRepo 1 6]
        it "asks about a name right behind an address, as the scan sees it" $ do
            let body = dotted [10, 20, 30, 40] <> repo
            repoCandidates [] body `shouldBe` Set.singleton (repoNamed repo)
            scrubRepos [(repo, Private)] body
                `shouldBe` Scrubbed
                    (placeholderOf Ip <> placeholderOf PrivateRepo)
                    [hit Ip 1 1, hit PrivateRepo 1 12]
        it "asks about a GitHub URL right behind a redaction" $
            let body = "zqword//github.com/" <> repo
             in scrub (reposOf [] body) {deny = parseDenyFile "zqword"} body
                    `shouldBe` Scrubbed
                        ("[redacted:deny-list]//github.com/" <> repo)
                        [hit DenyList 1 1]
        it "redacts a GitHub reference whatever character precedes it" $
            scrubRepos
                [(repo, NotFound)]
                ("x;github.com/" <> repo <> " url=github:" <> repo)
                `shouldBe` Scrubbed
                    "x;[redacted:private-repo] url=[redacted:private-repo]"
                    [hit PrivateRepo 1 3, hit PrivateRepo 1 30]
        it "leaves a longer host than GitHub's and a longer scheme" $
            leavesRepos
                [(repo, NotFound)]
                ("docs.github.com/" <> repo <> " xgithub:" <> repo)
        it "asks nothing about a name an earlier redaction cut short" $
            let body = "zqorg/zqapp-zqword"
             in scrub (reposOf [] body) {deny = parseDenyFile "zqword"} body
                    `shouldBe` Scrubbed "zqorg/zqapp-[redacted:deny-list]" [hit DenyList 1 13]
        it "throws on a name gh was not asked about: a shell bug" $
            evaluate (Text.length (scrub context ("see " <> repo)).body)
                `shouldThrow` anyErrorCall

    describe "the target repository" $ do
        it "is left wherever it appears, whatever would match it" $
            let body =
                    target <> ", https://github.com/ZQOWNER/zqrepo/issues/3 and " <> target <> "#4."
                ctx =
                    (reposOf [(target, Private)] body)
                        { host = HostName "zqowner"
                        , deny = parseDenyFile "zqrepo"
                        }
             in scrub ctx body `shouldBe` Scrubbed body []
        it "is left after a full stop or an underscore that ends a path" $
            leaves context ("zqo/zqa." <> target <> " zqo/zqa_" <> target)
        it "does not hide a longer name that starts like it" $
            scrubRepos [(target <> "-x", Private)] (target <> "-x")
                `shouldBe` Scrubbed (placeholderOf PrivateRepo) [hit PrivateRepo 1 1]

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
        it "P-s1: no class matches the output: no planted hit survives" $ hedgehog $ do
            names <- forAll genNames
            dirty <- forAll (genDirtyBody names)
            let out = scrub (contextOf names dirty.body) dirty.body
                survives hidden = Text.toLower hidden `Text.isInfixOf` Text.toLower out.body
            coverClasses out
            filter survives dirty.planted === []
        it "P-s2: scrubbing the output gives it back with no hits" $ hedgehog $ do
            names <- forAll genNames
            body <- (.body) <$> forAll (genDirtyBody names)
            let out = scrub (contextOf names body) body
            coverClasses out
            scrub (contextOf names out.body) out.body === Scrubbed out.body []
        it "P-s3: a clean body comes back unchanged with no hits" $ hedgehog $ do
            names <- forAll genNames
            body <- forAll genCleanBody
            cover 5 "clean body" (not (Text.null body))
            scrub (contextOf names body) body === Scrubbed body []
        -- A miss needs two fragments glued just so: more cases than the rest.
        modifyMaxSuccess (const 1000) $
            it "the scan asks gh only about names repoCandidates lists" $
                hedgehog $ do
                    names <- forAll genNames
                    body <- forAll (genGluedBody names)
                    -- A name gh was not asked about throws: evaluating the result is the check.
                    let out = scrub (contextOf names body) body
                    cover 5 "a redaction" (not (null out.hits))
                    cover 5 "a name right behind a secret" (nameBehindSecret names body)
                    _ <- eval (Text.length out.body + length out.hits)
                    pure ()
  where
    coverClasses out = do
        cover 5 "clean body" (null out.hits)
        traverse_ (coverClass (map (.hitClass) out.hits)) coveredClasses
    coverClass found cls =
        cover 5 (fromString . Text.unpack . classId $ cls) (cls `elem` found)

-- | The body @see <x> now@ comes back with x replaced whole, as one hit.
redacts :: Class -> Text -> Expectation
redacts cls = redactsWhole cls context

redactsWhole :: Class -> Context -> Text -> Expectation
redactsWhole cls ctx x =
    let body = "see " <> x <> " now"
     in scrubAsked ctx body
            `shouldBe` Scrubbed ("see " <> placeholderOf cls <> " now") [hit cls 1 5]

-- | The body @<prefix><x>@ comes back with x replaced whole, as one hit.
redactsAfter :: Class -> Text -> Text -> Expectation
redactsAfter cls prefix x =
    let body = prefix <> x
     in scrubAsked context body
            `shouldBe` Scrubbed
                (prefix <> placeholderOf cls)
                [hit cls 1 (Text.length prefix + 1)]

leaves :: Context -> Text -> Expectation
leaves ctx body = scrubAsked ctx body `shouldBe` Scrubbed body []

hit :: Class -> Int -> Int -> Hit
hit cls line column = Hit cls (Line line) (Column column)

withDeny :: Text -> Context
withDeny file = context {deny = parseDenyFile file}

-- | Built at runtime, so no real-looking name sits in the source.
userName, hostLabel, server, repo, target :: Text
userName = "zq" <> "dev"
hostLabel = "zq" <> "box"
server = "zq" <> "srv"
repo = "zqorg/" <> "zqapp"
target = "zqowner/" <> "zqrepo"

-- | The scrub of a body after the shell has asked gh about its repositories.
scrubAsked :: Context -> Text -> Scrubbed
scrubAsked ctx body = scrub (asked ctx body) body

{- | The context with gh's answer for every repository the body names, as
the shell asks: a name it holds no answer for is a public one.
-}
asked :: Context -> Text -> Context
asked ctx body =
    ctx
        { visibility =
            Map.union
                ctx.visibility
                (Map.fromSet (const Public) (repoCandidates ctx.secrets body))
        }

reposOf :: [(Text, Visibility)] -> Text -> Context
reposOf answers =
    asked
        context
            { visibility = Map.fromList (map (first repoNamed) answers)
            }

scrubRepos :: [(Text, Visibility)] -> Text -> Scrubbed
scrubRepos answers body = scrub (reposOf answers body) body

leavesRepos :: [(Text, Visibility)] -> Text -> Expectation
leavesRepos answers body = scrubRepos answers body `shouldBe` Scrubbed body []

-- | The body @see <mention> now@ comes back with the repository redacted.
redactsMention :: Visibility -> (Text, Text) -> Expectation
redactsMention visibility (mention, redacted) =
    scrubRepos [(repo, visibility)] ("see " <> mention <> " now")
        `shouldBe` Scrubbed ("see " <> redacted <> " now") [hit PrivateRepo 1 5]

-- | A bare name, and what of it stays once redacted.
bareMentions :: [(Text, Text)]
bareMentions =
    [ (repo, placeholderOf PrivateRepo)
    , (repo <> ".", placeholderOf PrivateRepo <> ".")
    , (repo <> "/pull/3", placeholderOf PrivateRepo <> "/pull/3")
    ]

-- | Each explicit GitHub reference, and what of it stays once redacted.
references :: [(Text, Text)]
references =
    [ (repo <> "#12", placeholderOf PrivateRepo <> "#12")
    , (repo <> "@v4", placeholderOf PrivateRepo <> "@v4")
    , ("github.com/" <> repo, placeholderOf PrivateRepo)
    ,
        ( "https://github.com/" <> repo <> "/blob/main/x.md"
        , placeholderOf PrivateRepo <> "/blob/main/x.md"
        )
    , ("http://www.github.com/" <> repo, placeholderOf PrivateRepo)
    ,
        ( "https://raw.githubusercontent.com/" <> repo <> "/main/x"
        , placeholderOf PrivateRepo <> "/main/x"
        )
    , ("https://api.github.com/repos/" <> repo, placeholderOf PrivateRepo)
    , ("git@github.com:" <> repo <> ".git", placeholderOf PrivateRepo <> ".git")
    , ("ssh://git@github.com/" <> repo, placeholderOf PrivateRepo)
    , ("ssh://git@github.com:22/" <> repo, placeholderOf PrivateRepo)
    , ("git://github.com/" <> repo, placeholderOf PrivateRepo)
    , ("//github.com/" <> repo, placeholderOf PrivateRepo)
    , ("github:" <> repo, placeholderOf PrivateRepo)
    ,
        ( "https://codeload.github.com/" <> repo <> "/tar.gz/main"
        , placeholderOf PrivateRepo <> "/tar.gz/main"
        )
    , ("https://gist.github.com/" <> repo, placeholderOf PrivateRepo)
    , ("https://zq:" <> secret <> "@github.com/" <> repo, placeholderOf PrivateRepo)
    ]

-- | High in entropy, as gitleaks finds a key, and built at runtime.
secret :: Text
secret = token 24 7

placeholderOf :: Class -> Text
placeholderOf cls = "[redacted:" <> classId cls <> "]"

context :: Context
context =
    Context
        { user = UserName userName
        , host = HostName (hostLabel <> ".lan")
        , target = repoNamed target
        , deny = []
        , visibility = Map.empty
        , secrets = []
        }

colons :: [Text] -> Text
colons = Text.intercalate ":"

-- | A full IPv6 address outside every documentation range.
v6 :: Text
v6 = colons ["2a00", "1", "2", "3", "4", "5", "6", "7"]
