module Olog.D2Spec (spec) where

import Data.Either (isRight)
import Data.Text qualified as Text
import Hedgehog (assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Olog.D2
import Olog.Gen (genBody, withHeader)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the header" $ do
        it "parses alone as an empty olog" $
            parseOlog header `shouldBe` Right Olog {boxes = [], arrows = []}

        it "is required: an empty file is refused at line 1" $
            parseOlog "" `shouldBe` Left (refusalAt 1)

        it "is required exactly, refused at the first line off" $
            parseOlog (Text.replace "pad: 20" "pad: 30" header)
                `shouldBe` Left (refusalAt 5)

    describe "a body" $ do
        it "reads boxes of each shape and both arrow kinds, in order" $
            parseOlog
                ( withHeader
                    [ "direction: up"
                    , "title: \"What is it?\" {class: title; near: top-center}"
                    , "# a comment"
                    , "a: \"a run\" {class: type}"
                    , "u: \"a step\\nor a \\\"stop\\\"\" {class: [type; union]}"
                    , "p: \"a pair\" {class: [type; pullback]; width: 340}"
                    , ""
                    , "a -> u: \"has as next\" {class: aspect}"
                    , "  p -> a: \"✓\" {class: check; style.opacity: 1}"
                    ]
                )
                `shouldBe` Right
                    Olog
                        { boxes = [run, step, pair]
                        , arrows =
                            [ Arrow
                                { line = bodyLine 8
                                , kind = Aspect
                                , source = run.key
                                , target = step.key
                                , label = Label "has as next"
                                }
                            , Arrow
                                { line = bodyLine 9
                                , kind = Fact
                                , source = pair.key
                                , target = run.key
                                , label = Label "✓"
                                }
                            ]
                        }

        it "lets an arrow name a box declared after it" $
            parseOlog
                ( withHeader
                    [ "a -> b: \"has\" {class: aspect}"
                    , "a: \"a run\" {class: type}"
                    , "b: \"a step\" {class: type}"
                    ]
                )
                `shouldSatisfy` isRight

    describe "a refused line" $ do
        let refused line = case parseOlog (withHeader (boxes <> [line])) of
                Left refusal -> refusal.line `shouldBe` bodyLine 3
                Right olog -> fail ("parsed: " <> show olog)
            boxes = ["a: \"a run\" {class: type}", "b: \"a step\" {class: type}"]
        it "is a container" $ refused "c: {"
        it "is a container with a label" $ refused "c: \"a c\" {class: type} {"
        it "is a nested key" $ refused "a.b: \"a part\" {class: type}"
        it "names a D2 keyword as a box" $ refused "icon: \"/etc/passwd\" {class: type}"
        it "names a D2 keyword in capitals as a box" $
            refused "Link: \"https://example.com\" {class: type}"
        it "sets an icon" $ refused "c: \"a c\" {class: type; icon: /etc/passwd}"
        it "is an unquoted label" $ refused "c: a c {class: type}"
        it "is an unterminated label" $ refused "c: \"a c {class: type}"
        it "is an unknown escape" $ refused "c: \"a\\tc\" {class: type}"
        it "has no attributes" $ refused "c: \"a c\""
        it "has no class" $ refused "c: \"a c\" {width: 3}"
        it "has an unknown class" $ refused "c: \"a c\" {class: level}"
        it "has a class with an extra part" $
            refused "c: \"a c\" {class: [type; union; pullback]}"
        it "changes its shape" $ refused "c: \"a c\" {class: type; shape: circle}"
        it "nests an attribute block" $
            refused "c: \"a c\" {class: type; style: {opacity: 1}}"
        it "chains arrows" $ refused "a -> b -> a: \"has\" {class: aspect}"
        it "draws an undirected edge" $ refused "a -- b: \"has\" {class: aspect}"
        it "names an unknown box" $ refused "a -> c: \"has\" {class: aspect}"
        it "ends an arrow at a title" $ do
            let line = "a -> t: \"has\" {class: aspect}"
                title = "t: \"Why?\" {class: title}"
            either
                (\refusal -> Just refusal.line)
                (const Nothing)
                (parseOlog (withHeader [title, line]))
                `shouldBe` Just (bodyLine 2)
        it "gives an arrow a box class" $ refused "a -> b: \"has\" {class: type}"
        it "declares a key twice" $ refused "a: \"a run\" {class: type}"
        it "has an unknown direction" $ refused "direction: sideways"

        it "reports its real line number" $ hedgehog $ do
            before <- forAll genBody
            after <- forAll genBody
            bad <- forAll (Gen.element ["c: {", "x.y: \"z\" {class: type}", "}"])
            spaces <- forAll (Gen.text (Range.linear 0 2) (pure ' '))
            let lines' = before <> [spaces <> bad] <> after
            case parseOlog (withHeader lines') of
                Left refusal ->
                    refusal.line === bodyLine (length before + 1)
                Right _ -> assert False
  where
    run = Box {key = BoxKey "a", label = Label "a run", shape = Plain}
    step =
        Box
            { key = BoxKey "u"
            , label = Label "a step\nor a \"stop\""
            , shape = Union
            }
    pair = Box {key = BoxKey "p", label = Label "a pair", shape = Pullback}

refusalAt :: Int -> Refusal
refusalAt n =
    Refusal
        n
        "differs from the house-style header: start the file with\
        \ what `olog header` prints"

-- | The file line of the body's line @n@, from 1.
bodyLine :: Int -> Int
bodyLine n = length (Text.lines header) + n
