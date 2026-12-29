-- | Generators of Markdown and of split requests for the specs.
module AgentContext.Gen (genLines, genSections, genRequest) where

import AgentContext.Client (ToolName (..))
import AgentContext.Delivery (
    Owner (..),
    Part (..),
    Request (..),
    Sender (..),
    ToolBlocks (..),
 )
import AgentContext.Lock (Key (..))
import AgentContext.Section (Section (..), SectionName (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

-- | Any mix of lines: fences left open or closed too soon, mixed line ends.
genLines :: Gen Text
genLines = Text.concat <$> Gen.list (Range.linear 0 30) line
  where
    line = (<>) <$> content <*> Gen.element ["\n", "\n", "\r\n", "\r", ""]
    content =
        Gen.frequency
            [ (4, Gen.element ["", "# a", "## b ##", "### c", "    # d", "#"])
            , (1, Gen.element ["```", "````", "~~~", "```sh", "  ```", "``` `"])
            , (1, Gen.text (Range.linear 0 8) Gen.unicode)
            ]

{- | The sections of a well-formed text: their names are known as they are
written, not read back. Each body holds what looks like a heading and is none.
-}
genSections :: Gen [Section]
genSections = do
    start <- Gen.maybe (Section (SectionName "(start)") <$> genBody 1)
    headed <- Gen.list (Range.linear 0 6) genHeaded
    pure (foldr (:) headed start)

-- | With no tool twice.
genRequest :: Gen (Request [Part])
genRequest = do
    texts <-
        Gen.list (Range.linear 0 3) $
            (,) <$> Gen.element ["system", "user message"] <*> genParts
    names <- Gen.subsequence ["Bash", "Read"]
    tools <-
        traverse (\name -> ToolBlocks (ToolName name) <$> genParts <*> genParts) names
    pure Request {texts, tools}

genParts :: Gen [Part]
genParts = Gen.list (Range.linear 0 5) (Part <$> genOwner <*> genLines)
  where
    genOwner =
        Gen.frequency
            [ (3, pure Client)
            , (2, Ours . Key <$> Gen.element ["a.md", "b.md"])
            , (1, SentBy <$> Gen.element [Kernel, Brief])
            ]

genHeaded :: Gen Section
genHeaded = do
    name <- Gen.element ["a", "two words", "C#", "\233 \8594", "(start)", ""]
    marks <- Gen.element ["#", "##"]
    closing <- Gen.element ["", " #", " ####"]
    body <- genBody 0
    pure
        Section
            { name = SectionName name
            , text = marks <> " " <> name <> closing <> "\n" <> body
            }

-- | At least so many blocks, with no heading of a section.
genBody :: Int -> Gen Text
genBody least = Text.concat <$> Gen.list (Range.linear least 5) block
  where
    block =
        Gen.choice
            [ Gen.element ["\n", "prose\n", "### deeper\n", "    # code\n"]
            , genFence
            ]

{- | A closed fence. Inside: headings, and shorter or other fences, whose lines
do not close it.
-}
genFence :: Gen Text
genFence = do
    (mark, other) <- Gen.element [("`", "~"), ("~", "`")]
    size <- Gen.int (Range.linear 3 6)
    let inside =
            [ "# in a fence"
            , "## in a fence"
            , Text.replicate (size - 1) mark
            , Text.replicate size mark <> "sh"
            , Text.replicate size other
            ]
    info <- Gen.element ["", "md"]
    body <- Gen.list (Range.linear 0 6) (Gen.element inside)
    longer <- Gen.int (Range.linear 0 2)
    pure . Text.unlines $
        [Text.replicate size mark <> info]
            <> body
            <> [Text.replicate (size + longer) mark]
