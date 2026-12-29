module Processes.Handover.View.LoadSpec (spec) where

import Engine.Graph.Flow (AgentRole (..))
import Processes.Handover.Data.Derived.Packet
import Processes.Handover.View.Load
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileKind (Plan, Transcript),
    FileRef (..),
    UrlKind (Issue),
    sha256Of,
    sizeOf,
 )
import Shared.Stored.Id (SpanId (..))
import Shared.Testlib.Spelled (absolutePath, uri)
import Shared.Testlib.Spelled qualified as Spelled
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "itemLoad" $ do
    it "shows a note, a stored file and a span by the line that names each" $
        map
            load
            [ NoteItem 2 (Note "traps" "cold cache")
            , file 3 Plan
            , SpanItem (Span (SpanId 4) (AgentRole "researcher") (Just 9) 8)
            ]
            `shouldBe` ["state show r7f2:2", "state show r7f2:3", "state show r7f2:4"]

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
