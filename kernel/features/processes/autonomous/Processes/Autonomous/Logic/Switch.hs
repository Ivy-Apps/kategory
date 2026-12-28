{- | What @chief autonomous on|off@ logs, from the user's instructions in force.
The mode is on while its line is in force. A logged line retires at most one.
-}
module Processes.Autonomous.Logic.Switch (
    InForce,
    Line (..),
    Kind (..),
    Command (..),
    Turn (..),
    Outcome (..),
    Refusal (..),
    switched,
    modeOf,
    rulesOf,
    ending,
    fixesOf,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Numeric.Natural (Natural)
import Shared.Stored.Text (Verbatim)

-- | The user's instructions in force, by the seq that logged each.
type InForce = Map Natural Line

data Line = Line {kind :: Kind, words :: Verbatim}
    deriving stock (Eq, Show)

data Kind
    = TheMode
    | Rule
    | -- | A goal, a scope or a permission: the switch never ends one.
      AnotherKind
    deriving stock (Bounded, Enum, Eq, Show)

-- | The command as typed, with the user's words and the line it is to replace.
data Command = Command {turn :: Turn, words :: Verbatim, replaces :: Maybe Natural}
    deriving stock (Eq, Show)

data Turn = On | Off
    deriving stock (Bounded, Enum, Eq, Show)

-- | What an accepted command does. A line it logs holds the command's words.
data Outcome
    = -- | Logs the mode's line, in place of this one if any.
      LogsMode (Maybe Natural)
    | -- | Logs a rule in place of this line.
      LogsRule Natural
    | -- | Logs nothing: the mode is on.
      AlreadyOn
    | -- | Logs nothing: the mode is off.
      AlreadyOff
    deriving stock (Eq, Show)

-- | Why a command logs nothing. The first number is the line it names.
data Refusal
    = NotInForce Natural
    | -- | The line is in force, and of 'AnotherKind'.
      NotARule Natural
    | -- | @off@ ends the mode's line alone, the second number.
      NotTheMode Natural Natural
    deriving stock (Eq, Show)

switched :: InForce -> Command -> Either Refusal Outcome
switched inForce command = case (command.turn, modeOf inForce) of
    (On, Nothing) -> maybe (Right (LogsMode Nothing)) (turnedOn inForce) command.replaces
    (On, Just _) -> maybe (Right AlreadyOn) (reworded inForce) command.replaces
    (Off, Nothing) -> Right AlreadyOff
    (Off, Just (mode, _)) -> case command.replaces of
        Just named | named /= mode -> Left (NotTheMode named mode)
        _ -> Right (LogsRule mode)

-- | The mode goes on in place of the named line.
turnedOn :: InForce -> Natural -> Either Refusal Outcome
turnedOn inForce named = case kindOf inForce named of
    Nothing -> Left (NotInForce named)
    Just Rule -> Right (LogsMode (Just named))
    Just TheMode -> Right (LogsMode (Just named))
    Just AnotherKind -> Left (NotARule named)

{- | The mode stays on, and the words replace the named line in its own kind. A
line no longer in force is the same command run twice.
-}
reworded :: InForce -> Natural -> Either Refusal Outcome
reworded inForce named = case kindOf inForce named of
    Nothing -> Right AlreadyOn
    Just Rule -> Right (LogsRule named)
    Just TheMode -> Right (LogsMode (Just named))
    Just AnotherKind -> Left (NotARule named)

kindOf :: InForce -> Natural -> Maybe Kind
kindOf inForce named = (.kind) <$> Map.lookup named inForce

-- | The mode's line in force: none while the mode is off.
modeOf :: InForce -> Maybe (Natural, Verbatim)
modeOf = Map.lookupMax . wordsOf TheMode

rulesOf :: InForce -> Map Natural Verbatim
rulesOf = wordsOf Rule

wordsOf :: Kind -> InForce -> Map Natural Verbatim
wordsOf kind = Map.map (.words) . Map.filter ((== kind) . (.kind))

-- | The command that puts these words in place of a line, with the mode on after it.
ending :: Verbatim -> Natural -> Command
ending words' line = Command {turn = On, words = words', replaces = Just line}

-- | The commands to run instead of a refused one: it without @--replaces@, then for @on@ one per rule it can end.
fixesOf :: InForce -> Command -> Refusal -> NonEmpty Command
fixesOf inForce command = \case
    NotInForce _ -> plain :| ends
    NotARule _ -> plain :| ends
    NotTheMode _ _ -> pure plain
  where
    plain = Command {turn = command.turn, words = command.words, replaces = Nothing}
    ends = map (ending command.words) (Map.keys (rulesOf inForce))
