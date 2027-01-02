-- | What a pane holds, told by its programs alone: a tab's label can be renamed.
module Processes.Factory.Logic.Find (seen) where

import Control.Applicative ((<|>))
import Data.Foldable (find)
import Data.List (isInfixOf)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Factory.Data.Derived.Found

{- | Nothing when no agent runs there. The place is the program's own folder. A
server the user opened by hand is found too, as it looks the same.
-}
seen :: Names -> Pane -> Maybe (Seen (Maybe Text))
seen names here = server <|> relayed <|> waiting <|> users
  where
    server = ours Server (const wholeGroup) <$> first' serves
    relayed
        | any relays here.programs = ours Relayed (Single . (.pid)) <$> first' remote
        | otherwise = Nothing
    waiting = ours Waiting (const wholeGroup) <$> first' loops
    users = Users . (.folder) <$> first' isAgent

    first' holds = find holds here.programs
    wholeGroup = Group here.group
    ours kind target program =
        Ours
            Found
                { kind
                , pane = Just here.pane
                , target = target program
                , place = program.folder
                }

    isAgent program = any ((`Set.member` names.agents) . fileName) (take 1 program.argv)
    serves program = isAgent program && take 1 (drop 1 program.argv) == [names.serve]
    remote program = isAgent program && names.remoteFlag `elem` program.argv
    loops program = names.loop `elem` scriptWords program
    relays program = [names.relay, "tab"] `isInfixOf` map fileName program.argv

-- | A script's program is its interpreter, so its own name is the next word.
scriptWords :: Program -> [Text]
scriptWords = map fileName . take 2 . (.argv)

fileName :: Text -> Text
fileName = Text.takeWhileEnd (/= '/')
