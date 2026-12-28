{- | Whether each pattern of a rule set still names a module: Deslop says
nothing of a rule whose target matches none. It has no such question, so each
pattern becomes the target of a rule that every module breaks: a finding is a
yes.
-}
module App.RulesCheck.Alive (Question, questions, askingBook, aliveProblems) where

import App.RulesCheck.Book (
    DeslopRun (..),
    Pattern (..),
    Rule (..),
    RuleId (..),
 )
import Data.Aeson (Value, object, (.=))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text

data Question = Question {asker :: RuleId, about :: Rule, place :: Place, pattern :: Pattern}

data Place = Target | Forbidden

{- | Each rule's target, and each pattern it forbids that names our own modules:
one of a package, such as @Effectful@, names none here. A ban's target matches
nothing by design, so it is not asked.
-}
questions :: [Rule] -> [Question]
questions rules = zipWith number [0 :: Int ..] (foldMap asked rules)
  where
    number n ask = ask (RuleId ("r" <> Text.pack (show n)))
    asked rule =
        [ \asker -> Question {asker, about = rule, place = Target, pattern = rule.target}
        | not (isBan rule)
        ]
            <> [ \asker -> Question {asker, about = rule, place = Forbidden, pattern}
               | pattern <- rule.forbids
               , isOurs pattern
               ]
    isOurs pattern = isWild (firstPart pattern) || Set.member (firstPart pattern) ourFolders
    ourFolders =
        Set.fromList
            (map firstPart (foldMap (\rule -> rule.target : rule.exclude) rules))

firstPart :: Pattern -> Text
firstPart pattern = Text.takeWhile (/= '/') pattern.text

isWild :: Text -> Bool
isWild part = "*" `Text.isInfixOf` part || "{{" `Text.isInfixOf` part

-- | A rule that wants a module no path can name, so that any module it targets breaks it.
isBan :: Rule -> Bool
isBan rule =
    not (null rule.exists) && not (any (Text.isInfixOf "/" . (.text)) rule.exists)

-- | The book that asks them, for a tree with no other book.
askingBook :: [Question] -> Value
askingBook asked =
    object
        [ "id" .= text "alive"
        , "name" .= text "alive"
        , "description" .= text "asks whether a pattern names a module"
        , "rules" .= map asking asked
        ]
  where
    asking question =
        object
            [ "id" .= question.asker
            , "description" .= text "a pattern"
            , "target" .= target question
            , "exclude" .= exclude question
            , "exists" .= [object ["module" .= text "no-such-module"]]
            , "fix" .= text "none"
            ]
    target question = case question.place of
        Target -> question.pattern
        Forbidden -> Pattern (withoutNames question.pattern.text)
    exclude question = case question.place of
        Target -> question.about.exclude
        Forbidden -> []
    text = id :: Text -> Text

-- | The pattern with a @*@ for each @{{Name}}@: only a rule's own target binds a name.
withoutNames :: Text -> Text
withoutNames text = case Text.splitOn "{{" text of
    [] -> ""
    first : named -> first <> foldMap (("*" <>) . Text.drop 2 . snd . Text.breakOn "}}") named

aliveProblems :: [Question] -> DeslopRun -> [Text]
aliveProblems [] _ = ["there is no rule to ask about"]
aliveProblems asked run = case run of
    NotLoaded printed -> ["the asking rules did not load:\n" <> printed]
    Checked _ red -> map dead (filter ((`Set.notMember` red) . (.asker)) asked)
  where
    dead question =
        question.about.id.text
            <> ": "
            <> placeText question.place
            <> " "
            <> question.pattern.text
            <> " names no module"
    placeText = \case
        Target -> "target"
        Forbidden -> "forbids"
