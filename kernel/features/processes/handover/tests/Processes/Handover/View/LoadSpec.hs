module Processes.Handover.View.LoadSpec (spec) where

import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Facts.Notes.Api (Instruction (..), InstructionKind (RuleInstruction))
import Processes.Handover.Data.Derived.Packet
import Processes.Handover.View.Load
import Shared.Artifact (sha256Of, sizeOf)
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileKind (Plan, Transcript),
    FileRef (..),
    UrlKind (Issue),
 )
import Shared.Stored.Id (SpanId (..))
import Shared.Testlib.Spelled (absolutePath, uri, verbatim)
import Shared.Testlib.Spelled qualified as Spelled
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "itemLoad" $ do
    it
        "shows a note, a stored file, a span and an instruction by the line that names each"
        $ map
            load
            [ NoteItem 2 (Note "traps" "cold cache")
            , file 3 Plan
            , SpanItem (Span (SpanId 4) (AgentRole "researcher") (Just 9) 8)
            , InstructionItem 5 (Instruction RuleInstruction (verbatim "ask first") Nothing)
            ]
            `shouldBe` map ("state show r7f2:" <>) ["2", "3", "4", "5"]

    it
        "reads a file whose bytes are not stored at its path, and names a URL as it is"
        $ map
            load
            [file 3 Transcript, UrlItem 5 Issue (uri "https://github.com/o/r/issues/7")]
            `shouldBe` ["read /w/a.md", "https://github.com/o/r/issues/7"]
  where
    load = itemLoad Spelled.run
    file n kind =
        FileItem n . FileArtifact kind $
            FileRef (absolutePath "/w/a.md") (sha256Of "a") (sizeOf "a")
