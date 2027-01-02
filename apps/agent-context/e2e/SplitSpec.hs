-- | The built @agent-context@'s @split@, over files in a temp dir.
module SplitSpec (spec) where

import Data.Aeson (Key, Value (..), encodeFile, object, (.=))
import Data.Aeson.Key (fromText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.Foldable (for_)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldReturn)
import Testlib (agentContext, captureOf, refuses, toolOf)

spec :: Spec
spec = describe "agent-context's split" $ do
    for_ [claude, opencode, antigravity] $ \client -> describe (Text.unpack client.flavor) $ do
        it "exits 0 and says nothing when each text arrived once" $
            splits [asRole client id, asLead client id id]
                `shouldReturn` (ExitSuccess, "", "")

        for_
            [ ("a lost text", drop 1, "lost role.md")
            , ("a doubled text", (roleText :), "role.md arrived 2 times, not 1")
            ,
                ( "a text twice in one block"
                , const [roleText <> roleText]
                , "role.md arrived more than once in one block"
                )
            , ("an added text of another name", (leadText :), "foreign text lead.md")
            , ("a line of such a text", ("# Lead" :), "foreign line of lead.md: # Lead")
            ,
                ( "a text of another name behind words of the client"
                , ("Hook: # Lead\nPlan.\nSpawn. Now." :)
                , "foreign text lead.md"
                )
            ,
                ( "an altered text"
                , ("# Lead\nPlan it.\nSpawn.\n" :)
                , "foreign line of lead.md: # Lead (and 1 more)"
                )
            ,
                ( "half a held text again"
                , ("Since 2026-12-28." :)
                , "foreign line of role.md: Since 2026-12-28."
                )
            ]
            $ \(what, change, line) ->
                it ("exits 1 on " <> what) $
                    splits [asRole client id, asRole client change]
                        `finds` [client.flavor <> " role/r: " <> line]

        it "exits 1 on a dropped tool of a role" $
            splits [capture client "role/r" [roleText] (map tool (drop 1 client.tools))]
                `finds` [client.flavor <> " role/r: lost the tool " <> firstOf client.tools]

        it "exits 1 on a tool the role's file does not grant" $
            splits [capture client "role/r" [roleText] (map tool ("Nuke" : client.tools))]
                `finds` [client.flavor <> " role/r: foreign tool Nuke"]

        it "exits 1 on a text of another name in a tool's schema" $
            splits
                [ capture client "role/r" [roleText] $
                    toolWith "" leadText (firstOf client.tools) : map tool (drop 1 client.tools)
                ]
                `finds` [client.flavor <> " role/r: foreign text lead.md"]

        for_
            [ ("a lost description of a role", drop 1, id, ["lost roles.nix > r"])
            ,
                ( "a list of roles lost whole"
                , const []
                , id
                , ["lost roles.nix > r", "lost roles.nix > s"]
                )
            ,
                ( "a description of a role twice"
                , \ls -> take 1 ls <> ls
                , id
                , ["roles.nix > r arrived more than once in one block"]
                )
            ,
                ( "a lost description of a skill"
                , id
                , const []
                , ["lost the description in qa/SKILL.md"]
                )
            ,
                ( "a skill only a person starts, in the list"
                , id
                , (<> [client.skillLine "old" "Is old"])
                , ["the description in old/SKILL.md arrived 1 times, not 0"]
                )
            ]
            $ \(what, roles, skills, problems) ->
                it ("exits 1 on " <> what) $
                    splits [asLead client roles skills]
                        `finds` map ((client.flavor <> " lead/plain: ") <>) problems

        it "exits 1 on a name with no capture, and on a flavor with none" $
            splitsWith
                [client, client {flavor = "other"}]
                (expected [fromText client.flavor .= ["skill/old" :: Text]] [])
                [asRole client id, asLead client id id]
                `finds` [ client.flavor <> " role/s: no capture"
                        , client.flavor <> " skill/qa: no capture"
                        , "other: no capture, and notCaptured does not say \"all\" for it"
                        ]

        it "exits 1 on stale names in the expected data" $
            splitsWith
                [client]
                ( expected
                    [ fromText client.flavor
                        .= ["role/away", "role/r", "role/s", "skill/old", "skill/qa" :: Text]
                    , "gone" .= ("all" :: Text)
                    ]
                    ["role/away" .= deviation ["role/r"] []]
                )
                [asRole client id, asLead client id id]
                `finds` [ "notCaptured has role/away of "
                            <> client.flavor
                            <> ", which does not install it"
                        , "notCaptured has role/r of " <> client.flavor <> ", which has its capture"
                        , "notCaptured has gone, which is no flavor of the captured client"
                        , "deviations has role/away, which no captured flavor has"
                        ]

        it "exits 0 on the deviations that happen" $
            splitsDeviating
                client
                [asRole client (<> [leadText]), asLead client (const []) id]
                `shouldReturn` (ExitSuccess, "", "")

        it "exits 1 on a deviation that stopped" $
            splitsDeviating client [asRole client id, asLead client id id]
                `finds` [ client.flavor <> " role/r: lost lead.md"
                        , client.flavor <> " lead/plain: roles.nix > r arrived 1 times, not 0"
                        , client.flavor <> " lead/plain: roles.nix > s arrived 1 times, not 0"
                        ]

    for_
        [ ("a flavor the manifest lacks", asRole claude {flavor = "gone"} id)
        , ("a name the manifest lacks", capture claude "role/gone" [roleText] [])
        , ("a name the flavor does not install", capture claude "role/away" [roleText] [])
        , ("a file that is no capture", object [])
        ]
        $ \(what, value) ->
            it ("exits 2 on " <> what) $ refuses (splits [asRole claude (drop 1), value])

    it "exits 2 on a file that is no expected data" $
        refuses (splitsWith [claude] (object []) [asRole claude id])

    it "exits 2 on a role's file whose tools it cannot read" $
        refuses (splitsOver [claude {roleFront = "tools: "}] [asRole claude id])

-- | What differs between the clients.
data Client = Client
    { flavor :: Text
    , clientName :: Text
    -- ^ What the manifest calls the client. Another flavor of it keeps this.
    , roleFront :: Text
    -- ^ The line of a role's file that grants 'tools'.
    , leadFront :: Text
    -- ^ The lines of the lead's file, for a client whose lists follow it.
    , tools :: [Text]
    -- ^ What a request of a role has.
    , leadTools :: [Text]
    -- ^ The one that spawns first.
    , sends :: Text -> Text
    -- ^ A text of the agent's own file, as the client sends it.
    , roleLine :: Text -> Text -> Text
    , skillLine :: Text -> Text -> Text
    , listsRolesInTool :: Bool
    }

claude :: Client
claude =
    Client
        { flavor = "claude"
        , clientName = "claude"
        , roleFront = "tools: Read, Bash"
        , leadFront = ""
        , tools = ["Read", "Bash", "SubagentHandback"]
        , leadTools = ["Agent", "Skill"]
        , sends = id
        , roleLine = \name about -> "- " <> name <> ": " <> about <> " (Tools: Read, Bash)"
        , skillLine = \name about -> "- " <> name <> ": " <> about
        , listsRolesInTool = False
        }

opencode :: Client
opencode =
    Client
        { flavor = "opencode"
        , clientName = "opencode"
        , roleFront =
            "permission: {\"*\":\"deny\",\"edit\":\"allow\",\"external_directory\":{\"/tmp/**\":\"allow\"},\
            \\"glob\":\"deny\",\"read\":{\"*\":\"allow\",\"*.env\":\"ask\"}}"
        , leadFront = ""
        , tools = ["edit", "read", "write"]
        , leadTools = ["subagent", "skill"]
        , sends = id
        , roleLine = \name about -> "- " <> name <> ": " <> about
        , skillLine = \_ about -> "<description>" <> about <> "</description>"
        , listsRolesInTool = True
        }

antigravity :: Client
antigravity =
    Client
        { flavor = "antigravity"
        , clientName = "antigravity"
        , roleFront = "tools: [\"read_file\",\"send_message\"]\nagents: []\nplugins: []"
        , leadFront =
            "tools: [\"invoke_subagent\"]\nagents: [\"./r.md\",\"./s.md\"]\nplugins: [\"/kit\"]"
        , tools = ["read_file", "send_message", "manage_task"]
        , leadTools = ["invoke_subagent", "send_message", "manage_task"]
        , sends = \text ->
            let (heading, body) = Text.breakOn "\n" text
                title = Text.drop 2 heading
             in "<" <> title <> ">" <> body <> "</" <> title <> ">\n"
        , roleLine = \name about -> "- " <> name <> ": " <> about
        , skillLine = \name about ->
            "- " <> name <> " (~/.claude/skills/" <> name <> "/SKILL.md): " <> about
        , listsRolesInTool = False
        }

roleText, leadText :: Text
roleText = "# Role\nSince 2026-12-28.\n"
leadText = "# Lead\nPlan.\nSpawn.\n"

-- | A good request of @role/r@, with its texts changed.
asRole :: Client -> ([Text] -> [Text]) -> Value
asRole client change =
    capture client "role/r" (map asSent (change [roleText])) (map tool client.tools)
  where
    asSent = Text.replace roleText (client.sends roleText)

-- | A good request of @lead/plain@, with its two lists changed.
asLead :: Client -> ([Text] -> [Text]) -> ([Text] -> [Text]) -> Value
asLead client changeRoles changeSkills =
    capture
        client
        "lead/plain"
        ([client.sends leadText, skills] <> [roles | not client.listsRolesInTool])
        ( toolWith
            (if client.listsRolesInTool then roles else "")
            ""
            (firstOf client.leadTools)
            : map tool (drop 1 client.leadTools)
        )
  where
    roles =
        Text.unlines . ("Agents:" :) . changeRoles $
            [client.roleLine "r" "Does r", client.roleLine "s" "Does s"]
    skills =
        Text.unlines . ("Skills:" :) . changeSkills $ [client.skillLine "qa" "Runs QA"]

capture :: Client -> Text -> [Text] -> [Value] -> Value
capture client name system tools =
    captureOf client.flavor name ["system" .= system, "tools" .= tools]

tool :: Text -> Value
tool = toolWith "" ""

toolWith :: Text -> Text -> Text -> Value
toolWith about field name =
    toolOf name ("Runs\n" <> about) (object ["description" .= field])

firstOf :: [Text] -> Text
firstOf = Text.concat . take 1

finds :: IO (ExitCode, String, String) -> [Text] -> IO ()
finds result problems =
    result `shouldReturn` (ExitFailure 1, Text.unpack (Text.unlines problems), "")

splits :: [Value] -> IO (ExitCode, String, String)
splits = splitsOver [claude, opencode, antigravity]

-- | Of names that all have a capture or a reason, and no deviation.
splitsOver :: [Client] -> [Value] -> IO (ExitCode, String, String)
splitsOver clients captures =
    splitsWith clients (expected (uncaptured clients captures) []) captures

-- | @role/r@ gets the lead's text too, and @lead/plain@ no list of the roles.
splitsDeviating :: Client -> [Value] -> IO (ExitCode, String, String)
splitsDeviating client captures = splitsWith [client] (expected names deviations) captures
  where
    names = uncaptured [client] captures
    deviations =
        [ "role/r" .= deviation ["role/r", "lead/plain"] []
        , "lead/plain" .= deviation ["lead/plain"] ["roles.nix"]
        ]

expected :: [Pair] -> [Pair] -> Value
expected notCaptured deviations =
    object ["notCaptured" .= object notCaptured, "deviations" .= object deviations]

deviation :: [Text] -> [Text] -> Value
deviation receives lacks = object ["receives" .= receives, "lacks" .= lacks]

-- | The installed names with no capture, for each flavor that has some capture.
uncaptured :: [Client] -> [Value] -> [Pair]
uncaptured clients captures =
    [ fromText client.flavor .= filter (`notElem` names) installedNames
    | client <- clients
    , let names = namesOf client
    , not (null names)
    ]
  where
    namesOf client =
        [ name
        | Object fields <- captures
        , KeyMap.lookup "flavor" fields == Just (String client.flavor)
        , Just (String name) <- [KeyMap.lookup "name" fields]
        ]

installedNames :: [Text]
installedNames = ["lead/plain", "role/r", "role/s", "skill/old", "skill/qa"]

splitsWith :: [Client] -> Value -> [Value] -> IO (ExitCode, String, String)
splitsWith clients expectedData captures = withSystemTempDirectory "agent-context" $ \dir -> do
    for_ files $ \(file, text) -> writeFile (dir </> file) (Text.unpack text)
    for_ clients $ \client -> do
        writeAgent (dir </> roleFile client) client.roleFront roleText
        writeAgent (dir </> leadFile client) client.leadFront leadText
    encodeFile (dir </> "manifest.json") (manifest dir clients)
    encodeFile (dir </> "expected.json") expectedData
    let paths = [dir </> show i <> ".json" | i <- [1 .. length captures]]
    for_ (zip paths captures) (uncurry encodeFile)
    agentContext
        ("split" : (dir </> "manifest.json") : (dir </> "expected.json") : paths)
  where
    writeAgent path front text =
        writeFile path . Text.unpack $
            "---\nname: r\n" <> front <> "\n---\n\n" <> text
    files =
        [ ("role.md", roleText)
        , ("lead.md", leadText)
        , ("roles.json", "{\"r\": \"Does r\", \"s\": \"Does s\"}")
        , ("qa.md", "---\ndescription: Runs QA\n---\n\n# QA\n")
        ,
            ( "old.md"
            , "---\ndescription: Is old\ndisable-model-invocation: true\n---\n\n# Old\n"
            )
        ]

roleFile, leadFile :: Client -> FilePath
roleFile client = Text.unpack client.flavor <> "-role.md"
leadFile client = Text.unpack client.flavor <> "-lead.md"

manifest :: FilePath -> [Client] -> Value
manifest dir clients =
    object
        [ "texts"
            .= object
                [ "role.md" .= source "role.md" "markdown"
                , "lead.md" .= source "lead.md" "markdown"
                , "roles.nix" .= source "roles.json" "table"
                , "qa/SKILL.md" .= source "qa.md" "skill"
                , "old/SKILL.md" .= source "old.md" "skill"
                ]
        , "contexts"
            .= object
                [ "role/r" .= ["role.md" :: Text]
                , "role/s" .= ["role.md" :: Text]
                , "role/away" .= ["role.md" :: Text]
                , "lead/plain" .= ["lead.md" :: Text]
                , "skill/qa" .= ["qa/SKILL.md" :: Text]
                , "skill/old" .= ["old/SKILL.md" :: Text]
                ]
        , "installed"
            .= object [fromText client.flavor .= install client | client <- clients]
        ]
  where
    source :: FilePath -> Text -> Value
    source file kind = object ["file" .= (dir </> file), "kind" .= kind]
    install client =
        object
            [ "configDir" .= ("~/.claude" :: Text)
            , "everyAgent" .= ([] :: [Text])
            , "client" .= client.clientName
            , "files"
                .= object
                    [ at (leadFile client) "lead/plain"
                    , at (roleFile client) "role/r"
                    , -- The same file by another path: a path holds one name.
                      at ("." </> roleFile client) "role/s"
                    , at "qa.md" "skill/qa"
                    , at "old.md" "skill/old"
                    ]
            ]
    at :: FilePath -> Text -> (Key, Value)
    at file name = fromString (dir </> file) .= object ["context" .= name]
