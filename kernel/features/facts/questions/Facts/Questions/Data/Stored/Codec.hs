-- | How the log and the store spell a question.
module Facts.Questions.Data.Stored.Codec (
    questionKindName,
) where

import Data.Text (Text)
import Facts.Questions.Data.Stored.Question (Kind (..))

-- | A question's kind as the log spells it; the CLI's is 'Facts.Questions.Data.Stored.Question.kindName'.
questionKindName :: Kind -> Text
questionKindName = \case
    Fact -> "fact"
    Pick -> "pick"
    Design -> "design"
    Scope -> "scope"
    Confirm -> "confirm"
    Security -> "security"
    Stuck -> "stuck"
