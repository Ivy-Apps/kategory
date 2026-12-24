{- | The start of an agent's session for chief (@state chief start@), decided
from plain facts: whether it may start and where, the prompt it starts with,
and the one JSON object the launcher acts on. The shell reads the facts and
places the worktree; the launcher starts the session.
-}
module State.Protocol.ChiefStart (
    Starting (..),
    Case (..),
    startingJson,
    NewAgent (..),
    Role (..),
    roleName,
    roleFlow,
    Lead,
    leadOf,
    parseTitle,
    titleRule,
    chiefWorktree,
    BranchFound (..),
    Launched (..),
    Placing (..),
    NewRefusal (..),
    placeNew,
    maybeLive,
    Prompt,
    promptText,
    PromptTooLong (..),
    maxPromptBytes,
    newPrompt,
) where

import Control.Monad (guard)
import Data.Aeson (Value, object, (.=))
import Data.ByteString qualified as ByteString
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import State.Artifact (AbsPath, absPathText)
import State.Category.Fuel (Fuel, fuelName)
import State.FlowName (LedFlow (..), fixedFuel, ledFlow)
import State.Protocol.Caller (OwnRun (..))
import State.Protocol.Hook (flowSkill, leadSkillName)
import State.Protocol.Relay (engineerDir)
import State.Run.Event (
    AgentLaunch (..),
    NonBlank,
    RunId,
    SessionId (..),
    Verbatim,
    verbatimText,
 )
import State.Run.Id (EventRef, eventRefText)
import State.Step.Artifact (
    Branch,
    Repo,
    branchSlug,
    branchText,
    nonBlankText,
    parseNonBlank,
    repoText,
    shellWord,
 )
import System.FilePath ((</>))

-- | A session the launcher may start, its worktree placed and locked.
data Starting = Starting
    { session :: SessionId
    -- ^ The id the session gets.
    , title :: NonBlank
    , repo :: Repo
    , worktree :: AbsPath
    , prompt :: Prompt
    , dead :: [SessionId]
    -- ^ The sessions that may still hold the work: the launcher starts nothing unless each is over.
    , kind :: Case
    }
    deriving stock (Eq, Show)

-- | What the launcher does for the start beside starting it.
newtype Case
    = -- | A new session on this branch, which the launcher records as launched.
      Launch Branch
    deriving stock (Eq, Show)

-- | The start as the launcher reads it (@programs/claude-code/chief/chief.sh@), every key always there.
startingJson :: Starting -> Value
startingJson start =
    object
        [ "session" .= sessionRaw start.session
        , "title" .= nonBlankText start.title
        , "repo" .= repoText start.repo
        , "worktree" .= absPathText start.worktree
        , "prompt" .= promptText start.prompt
        , "dead" .= map sessionRaw start.dead
        , "tmux_gone" .= tmuxGone
        , "case" .= caseJson
        ]
  where
    sessionRaw (SessionId raw) = raw
    (tmuxGone, caseJson) = case start.kind of
        Launch branch ->
            ( [] :: [Text]
            , object ["kind" .= ("launch" :: Text), "branch" .= branchText branch]
            )

-- | What chief asks for in a new agent, as typed and parsed, its branch names not yet checked by git.
data NewAgent = NewAgent
    { dir :: AbsPath
    -- ^ A directory of the repository it works in.
    , base :: Text
    , branch :: Text
    , lead :: Lead
    , title :: NonBlank
    , brief :: EventRef
    , goal :: Verbatim
    }
    deriving stock (Eq, Show)

-- | A lead chief starts for the user.
data Role = EngineerRole | TenXRole | ArchitectRole
    deriving stock (Eq, Show, Enum, Bounded)

roleFlow :: Role -> LedFlow
roleFlow = \case
    EngineerRole -> Engineer
    TenXRole -> TenX
    ArchitectRole -> Architect

-- | The role by its lead skill's name.
roleName :: Role -> Text
roleName = leadSkillName . flowSkill . roleFlow

-- | A role and the Fuel its run is given, if any. Built by 'leadOf' alone.
data Lead = Lead Role (Maybe Fuel)
    deriving stock (Eq, Show)

-- | The role at this Fuel; or the Fuel its flow is fixed at, which takes no other.
leadOf :: Role -> Maybe Fuel -> Either Fuel Lead
leadOf role fuel = case (fuel, fixedFuel (ledFlow (roleFlow role))) of
    (Just _, Just fixed) -> Left fixed
    _ -> Right (Lead role fuel)

{- | A session's title: one line the launcher can pass on. A leading @-@ would
read as an option, and tmux drops a last @;@.
-}
parseTitle :: Text -> Maybe NonBlank
parseTitle raw = do
    guard (not ("-" `Text.isPrefixOf` raw || ";" `Text.isSuffixOf` raw))
    parseNonBlank raw

-- | What 'parseTitle' accepts, as a refusal names it.
titleRule :: Text
titleRule = "a title is one line, not blank, with no - at its start and no ; at its end"

-- | Where a branch's worktree goes, under the repository's main checkout.
chiefWorktree :: FilePath -> Branch -> FilePath
chiefWorktree mainCheckout branch =
    mainCheckout
        </> ".claude"
        </> "worktrees"
        </> Text.unpack ("chief-" <> branchSlug branch)

-- | Where git finds the branch a new agent asks for.
data BranchFound
    = NoBranch
    | -- | Checked out in the worktree at this path, whose directory may be gone.
      CheckedOutAt AbsPath
    | -- | Here or on origin, in no worktree.
      BranchExists
    deriving stock (Eq, Show)

-- | An agent chief launched before, and the run it started for itself.
data Launched = Launched {launch :: AgentLaunch, own :: OwnRun}
    deriving stock (Eq, Show)

-- | How a new agent's worktree comes to be.
data Placing
    = CutsBranch
    | -- | An earlier start left it and no run started there, so a retry goes on with it.
      ReusesLeftover
    deriving stock (Eq, Show)

data NewRefusal
    = -- | The branch exists, here or on origin, in no worktree.
      BranchTaken
    | -- | The branch is checked out in the worktree at this path.
      BranchHeld AbsPath
    | PathTaken
    | -- | The worktree is an earlier start's, and this run started there.
      RunStartedThere RunId
    | -- | The same, but the run of this session does not read, so one may have started.
      MaybeStartedThere SessionId
    deriving stock (Eq, Show)

{- | How a new agent's branch gets its worktree at this path, by where the
branch is, whether anything is at the path, the run last placed there and
the earlier launches on the branch. An architect's or a 10x's run may be
placed elsewhere, so only its launch tells of it.
-}
placeNew ::
    AbsPath ->
    BranchFound ->
    Bool ->
    Maybe RunId ->
    [Launched] ->
    Either NewRefusal Placing
placeNew path found occupied placed earlier = case (found, occupied) of
    (NoBranch, False) -> Right CutsBranch
    (NoBranch, True) -> Left PathTaken
    (CheckedOutAt at, True) | at == path -> leftover
    (CheckedOutAt at, _) -> Left (BranchHeld at)
    (BranchExists, _) -> Left BranchTaken
  where
    leftover = case (maybeToList placed <> started, unread) of
        (run : _, _) -> Left (RunStartedThere run)
        ([], session : _) -> Left (MaybeStartedThere session)
        ([], []) -> Right ReusesLeftover
    started = [run | Launched {own = OwnRun run} <- earlier]
    unread = [launch.session | Launched {launch, own = OwnRunUnread} <- earlier]

{- | The sessions that may still go on with the work they were launched for:
each that shows no run of its own yet, or whose runs do not read.
-}
maybeLive :: [Launched] -> [SessionId]
maybeLive earlier = [launch.session | Launched {launch, own} <- earlier, open own]
  where
    open = \case
        OwnRun _ -> False
        NoOwnRun -> True
        OwnRunUnread -> True

-- | The first message of a started session, of at most 'maxPromptBytes'.
newtype Prompt = Prompt Text
    deriving stock (Eq, Show)

promptText :: Prompt -> Text
promptText (Prompt text) = text

-- | A prompt over 'maxPromptBytes', and its size in bytes.
newtype PromptTooLong = PromptTooLong Int
    deriving stock (Eq, Show)

-- | tmux refuses a command of about 16 KB, and the rest of it needs room too.
maxPromptBytes :: Int
maxPromptBytes = 12000

{- | A new agent's prompt. An engineer takes its @state init@ line from its
brief, so it gets the whole one: a notes dir no other run has, as it ends in
the session's first characters, and the user's words as the goal. The other
leads' skills fix that line and read the goal from the typed words, so theirs
come first.
-}
newPrompt ::
    SessionId ->
    Repo ->
    Branch ->
    Branch ->
    Lead ->
    EventRef ->
    Verbatim ->
    Either PromptTooLong Prompt
newPrompt (SessionId session) repo base branch (Lead role fuel) brief goal = case role of
    EngineerRole ->
        endingIn brief $
            command :| ["Base: " <> branchText base] <> fuelLine <> [initLine]
    TenXRole -> typed
    ArchitectRole -> typed
  where
    command = "/" <> roleName role
    typed = endingIn brief ((command <> " " <> verbatimText goal) :| fuelLine)
    fuelLine = ["Fuel: " <> fuelName level | level <- maybeToList fuel]
    initLine =
        Text.unwords
            [ "state init --notes"
            , engineerDir ("-" <> Text.take 8 session) branch repo
            , "--goal"
            , shellWord (verbatimText goal)
            ]

{- | These lines, then the one that names the brief. It is last, so the
prompt never ends in the user's words: tmux drops a last @;@.
-}
endingIn :: EventRef -> NonEmpty Text -> Either PromptTooLong Prompt
endingIn brief body
    | size > maxPromptBytes = Left (PromptTooLong size)
    | otherwise = Right (Prompt text)
  where
    size = ByteString.length (encodeUtf8 text)
    text = Text.intercalate "\n" (NonEmpty.toList body <> [briefLine])
    briefLine =
        "Your brief, to read before you plan: state artifact show "
            <> eventRefText brief
