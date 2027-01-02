-- | The user's instructions and the run's stopgaps, as a run prints them.
module Facts.Notes.View.Lines (
    instructions,
    instructionLine,
    editLine,
    aboutText,
    stopgaps,
    artifactLine,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Derived.State (Stopgap (..))
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind,
    instructionKindText,
 )
import Facts.Notes.Data.Stored.Stopgap (StopgapAt (..), stopgapKeyText)
import Numeric.Natural (Natural)
import Shared.Layout (Section, titled)
import Shared.Show (jsonText, quoted)
import Shared.Stored.Artifact (
    Artifact (..),
    FileArtifact (..),
    FileRef (..),
    Size (..),
    digestText,
    fileKindText,
    snapshotted,
    uriText,
    urlKindText,
 )
import Shared.Stored.Codec (ijsonValue)
import Shared.Stored.Id (RunId, TaskRef (..), numberedText)
import Shared.Stored.QId (qidText)
import Shared.Stored.Reply (Reply)
import Shared.Stored.StepArtifact (nonBlankText, taskIdText)
import Shared.Stored.Text (Verbatim, verbatimText)
import Shared.Stored.Words (tshow)

-- | The agent's larger edit of the words above it.
editLine :: Verbatim -> Text
editLine edit = "the agent wrote it as: " <> quoted (verbatimText edit)

{- | These instructions, given newest first, each in the user's own words, by
the bare seq @--replaces@ takes. Words chief relayed on a question name it and
its reply, as other parts of them may answer other runs.
-}
instructions ::
    -- | The words of the instruction at this seq, as the view quotes them.
    (Natural -> Verbatim -> Text) ->
    -- | A reply's words alone.
    (Reply -> Text) ->
    [(Natural, Instruction)] ->
    [Section]
instructions quote replyWords active =
    titled
        ("instructions (" <> tshow (length active) <> ", newest first):")
        [ Text.unwords
            ( [ Text.unwords
                    [tshow n, instructionKindText instruction.kind, quote n instruction.text]
              ]
                <> foldMap (pure . aboutText replyWords) instruction.about
            )
        | (n, instruction) <- active
        ]

-- | An instruction in one line, by the seq that logged it.
instructionLine :: Natural -> InstructionKind -> Verbatim -> Text
instructionLine n kind text =
    Text.unwords [tshow n, instructionKindText kind, quoted (verbatimText text)]

-- | What the user's words are about: the question, and the reply they gave it.
aboutText ::
    -- | A reply's words alone.
    (Reply -> Text) ->
    About ->
    Text
aboutText replyWords about =
    "(the reply to "
        <> qidText about.question
        <> ": "
        <> quoted (replyWords about.reply)
        <> ")"

{- | Each stopgap in force, its line, scope, key, value and reason inline:
what an agent recorded when no typed command fit, and when and why, so a
stale one shows. Nothing the kernel decides reads them.
-}
stopgaps :: RunId -> Map StopgapAt Stopgap -> [Section]
stopgaps run inForce =
    titled
        ( "stopgaps ("
            <> tshow (Map.size inForce)
            <> ", never read by the kernel):"
        )
        [ Text.unwords
            [ numberedText run stopgap.seq
            , maybe "run" (taskIdText . (.task)) at.scope
            , stopgapKeyText at.key
            , jsonText (ijsonValue stopgap.value)
            , "-"
            , nonBlankText stopgap.reason
            ]
        | (at, stopgap) <- Map.toList inForce
        ]

{- | @artifact 7f3a:14 plan sha256:3b9c... 14212 bytes, content stored@, or
@path only@ when its bytes are not kept; a URL's names the URL instead.
-}
artifactLine :: RunId -> Natural -> Artifact -> Text
artifactLine run n artifact =
    "artifact " <> numberedText run n <> " " <> case artifact of
        File file ->
            fileKindText file.kind
                <> " "
                <> digestText file.ref.sha256
                <> " "
                <> tshow file.ref.size.bytes
                <> " bytes, "
                <> (if snapshotted file.kind file.ref.size then "content stored" else "path only")
                <> "\n"
        Url kind uri -> urlKindText kind <> " " <> uriText uri <> "\n"
