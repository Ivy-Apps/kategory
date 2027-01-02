-- | The lines of @state tidy@: what is read, what is refused, and that no line is lost.
module Facts.Notes.View.TidySpec (spec) where

import Data.Char (isSpace)
import Data.Foldable (for_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Derived.Tidy (BadLine (..), Choice (..), Tidied (..))
import Facts.Notes.Testlib.NotesGen (genSeq)
import Facts.Notes.View.Tidy (
    choiceText,
    hereDocument,
    parseArguments,
    parseTidy,
 )
import Hedgehog (Gen, annotateShow, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Repaired (Repair (given), Repaired (..), repairLine)
import Shared.Stored.Text (Verbatim, knownVerbatim, parseVerbatim, verbatimText)
import Shared.Stored.Tier (Tier (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the lines of state tidy" $ do
    describe "properties" $ do
        it "reads back every batch of changes it prints, with no repair" . hedgehog $ do
            choices <- forAll (Gen.list (Range.linear 0 6) genChoice)
            cover 20 "a text over several lines" (any spansLines choices)

            parseTidy (const Nothing) (Text.unlines (map choiceText choices))
                === Tidied {choices = map unrepaired choices, badLines = []}

        it "loses no line of any input" . hedgehog $ do
            raw <- forAll genInput
            let tidied = parseTidy (const Nothing) raw
            annotateShow tidied
            cover 10 "a change" (not (null tidied.choices))
            cover 10 "a bad line" (not (null tidied.badLines))

            sort
                (foldMap inkedLines (map typed tidied.choices <> map (.given) tidied.badLines))
                === sort (inkedLines raw)

        it "reads the form it names for a repaired line as the same change" . hedgehog $ do
            raw <- forAll genInput
            let found = map (.value) (parseTidy (const Nothing) raw).choices

            map
                (.value)
                (parseTidy (const Nothing) (Text.unlines (map choiceText found))).choices
                === found

        it "reads a note's text the same with its topic copied before it" . hedgehog $ do
            text <-
                forAll (Gen.filter (not . Text.isPrefixOf "scope: " . verbatimText) genWords)
            let copied = Fix 7 Core (knownVerbatim ("scope: " <> verbatimText text))

            map (.value) (parseTidy topics (choiceText copied)).choices
                === [Fix 7 Core text]

        it "reads a change typed as arguments as the one it prints" . hedgehog $ do
            choice <- forAll (Gen.filter spaced genChoice)

            fmap (.value) (parseArguments (const Nothing) (argumentsOf choice))
                === Right choice

    describe "reads"
        $ for_
            [ ("several items to one tier", ["398 399 useful"], [Rank (398 :| [399]) Useful])
            ,
                ( "a text and the change after it"
                , ["412 core \"make it read only\"", "398 archive"]
                , [fixed 412 "make it read only", Rank (pure 398) Archive]
                )
            , ("a merge", ["12 merge 9"], [Merge (pure 12) 9])
            ,
                ( "a change inside a quoted text as text"
                , ["7 core \"run:", "12 archive", "", "then stop\"", "8 useful"]
                , [fixed 7 "run:\n12 archive\n\nthen stop", Rank (pure 8) Useful]
                )
            , ("escaped quotes", ["7 core \"say \\\"yes\\\"\""], [fixed 7 "say \"yes\""])
            , ("an escaped backslash", ["7 core \"C:\\\\\""], [fixed 7 "C:\\"])
            , ("nothing from blank lines", ["", "  "], [])
            ]
        $ \(name, given, expected) ->
            it name $
                parseTidy topics (Text.unlines given)
                    `shouldBe` Tidied {choices = map unrepaired expected, badLines = []}

    describe "repairs, and says what it read"
        $ for_
            [ ("an item named twice", "398 398 useful", "398 useful")
            , ("a seq marked as one", "#12, #14 merge #9", "12 14 merge 9")
            ,
                ( "a backslash that escapes nothing"
                , "7 core \"split on \\d\""
                , "7 core \"split on \\\\d\""
                )
            , ("a copied topic", "7 core \"scope: macOS too\"", "7 core \"macOS too\"")
            ,
                ( "bare quotes in pairs"
                , "9 core \"he said \"yes\" to it\""
                , "9 core \"he said \\\"yes\\\" to it\""
                )
            ,
                ( "a text that opens with a quote"
                , "9 core \"\"yes\" he said\""
                , "9 core \"\\\"yes\\\" he said\""
                )
            ]
        $ \(name, given, form) ->
            it name $ do
                let tidied = parseTidy topics given
                tidied.badLines `shouldBe` []
                [choiceText value | Repaired {value} <- tidied.choices] `shouldBe` [form]
                [repairLine <$> repair | Repaired {repair} <- tidied.choices]
                    `shouldBe` [Just ("read <line> " <> given <> " as " <> form)]

    describe "refuses, applies the lines around, and names a fix"
        $ for_
            [ ("a tier it does not know", "8 later", grammar)
            ,
                ( "a remark or an unquoted text"
                , "8 core keep\nboth lines"
                , "8 core \"keep\nboth lines\""
                )
            , ("a number after the tier", "8 core 9", "8 9 core")
            , ("two changes on a line", "8 core 9 useful", "8 core\n9 useful")
            , ("one text for two items", "8 9 core \"a b\"", "8 core \"a b\"\n9 core \"a b\"")
            , ("a blank text", "8 core \" \"", "8 core")
            , ("a merge with a text", "8 merge 9 \"a\n12 archive\"", "8 merge 9")
            , ("a merge of an item with itself", "8 9 merge 9", "8 merge 9")
            , ("a merge with itself alone", "9 merge 9", grammar)
            ,
                ( "a text that closes one quote short"
                , "8 core \"he said \"yes\""
                , "8 core \"<text>\""
                )
            ,
                ( "a text that goes on after a closing quote"
                , "8 core \"set it to \"\nthen to \"b\""
                , "8 core \"<text>\""
                )
            ,
                ( "a change between bare quotes"
                , "8 core \"a \"b\" c\n12 archive\nd \"e\" f\""
                , "8 core \"<text>\""
                )
            , ("prose", "these are done", grammar)
            ]
        $ \(name, given, fix) ->
            it name $ do
                let tidied =
                        parseTidy topics $
                            Text.unlines ["1 core \"kept\"", given, "3 useful"]
                map (.value) tidied.choices `shouldBe` [fixed 1 "kept", Rank (pure 3) Useful]
                [(bad.given, bad.fix) | bad <- tidied.badLines] `shouldBe` [(given, fix)]

    it "takes no line after a quote that never closes for a change" $ do
        let given = "8 core \"run:\n12 archive\nthen stop"
            tidied = parseTidy topics ("3 useful\n" <> given)
        map (.value) tidied.choices `shouldBe` [Rank (pure 3) Useful]
        [(bad.given, bad.fix) | bad <- tidied.badLines]
            `shouldBe` [(given, "8 core \"<text>\"")]

    describe "typed as arguments" $ do
        it "reads one argument that holds the whole line" $
            fmap (.value) (parseArguments topics (pure "398 399 useful"))
                `shouldBe` Right (Rank (398 :| [399]) Useful)

        for_
            [
                ( "a text the shell split"
                , "412" :| ["core", "make", "it"]
                , "412 core \"make it\""
                )
            , ("a number after the tier", "398" :| ["useful", "399"], "398 399 useful")
            , ("two changes", "398" :| ["useful", "399", "core"], "398 useful\n399 core")
            ,
                ( "two lines in one argument"
                , pure "398 useful\n399 core"
                , "398 useful\n399 core"
                )
            , ("a blank text", "412" :| ["core", ""], "412 core")
            ]
            $ \(name, arguments, body) ->
                it ("does not apply " <> name <> ", and prints the form to use") $
                    either (.fix) (choiceText . (.value)) (parseArguments topics arguments)
                        `shouldBe` hereDocument body

fixed :: Natural -> Text -> Choice
fixed n = Fix n Core . knownVerbatim

-- | Item 7 is a note under @scope@.
topics :: Natural -> Maybe Text
topics n = lookup n [(7, "scope")]

grammar :: Text
grammar =
    "<seq>... core|useful|archive\n<seq> core|useful|archive \"<text>\"\n<seq> merge <seq>"

unrepaired :: Choice -> Repaired Choice
unrepaired value = Repaired {value, repair = Nothing}

-- | A change as it was typed.
typed :: Repaired Choice -> Text
typed Repaired {value, repair} = maybe (choiceText value) (.given) repair

inkedLines :: Text -> [Text]
inkedLines = filter (not . Text.null) . map Text.strip . Text.lines

spansLines :: Choice -> Bool
spansLines = \case
    Fix _ _ text -> Text.any (== '\n') (verbatimText text)
    Rank _ _ -> False
    Merge _ _ -> False

-- | Whether the shell's words still tell a text from a remark: one word alone does not.
spaced :: Choice -> Bool
spaced = \case
    Fix _ _ text -> Text.any isSpace (verbatimText text)
    Rank _ _ -> True
    Merge _ _ -> True

argumentsOf :: Choice -> NonEmpty Text
argumentsOf = \case
    Fix n tier text ->
        Text.pack (show n) :| [Text.toLower (Text.pack (show tier)), verbatimText text]
    choice -> case Text.words (choiceText choice) of
        first : others -> first :| others
        [] -> pure ""

genChoice :: Gen Choice
genChoice =
    Gen.choice
        [ Rank <$> genSeqs <*> Gen.enumBounded
        , Fix <$> genSeq <*> Gen.enumBounded <*> genWords
        , Merge <$> genSeqs <*> Gen.integral (Range.linear 7 400)
        ]
  where
    genSeqs = NonEmpty.nub <$> Gen.nonEmpty (Range.linear 1 4) genSeq

-- | A text rich in what could end it early or be taken for a change.
genWords :: Gen Verbatim
genWords =
    Gen.mapMaybe
        (parseVerbatim . Text.concat)
        (Gen.list (Range.linear 1 8) genPiece)

genInput :: Gen Text
genInput = Text.concat <$> Gen.list (Range.linear 0 16) genPiece

genPiece :: Gen Text
genPiece =
    Gen.frequency
        [
            ( 6
            , Gen.element
                [ "\n"
                , "\n"
                , "\""
                , "\\"
                , "\\\""
                , " "
                , "#"
                , ","
                , "a b"
                , "\r"
                , "12 archive"
                , "STATE_TIDY"
                ]
            )
        ,
            ( 4
            , Gen.element
                [ "\n7 core "
                , "\n7 core \""
                , "\"\n"
                , "\n8 merge 9"
                , "\n3 4 useful\n"
                , "\n5 cor \""
                ]
            )
        , (1, Gen.text (Range.linear 0 5) Gen.unicode)
        ]
