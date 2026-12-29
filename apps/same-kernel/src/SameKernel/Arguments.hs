-- | What the command is asked, from its words and its environment.
module SameKernel.Arguments (Arguments (..), parseArguments, storePath) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import Data.Text qualified as Text
import SameKernel.Sandbox (Kernel (..), storeIn)
import System.FilePath (isAbsolute, (</>))

data Arguments = Arguments
    { only :: Maybe Text
    -- ^ The one case to run, and to show.
    , old :: Kernel
    , new :: Kernel
    }

-- | @[--show CASE] OLD NEW@.
parseArguments :: [String] -> Maybe Arguments
parseArguments = \case
    "--show" : name : kernels -> given (Just (Text.pack name)) kernels
    kernels -> given Nothing kernels
  where
    given only = \case
        [old, new]
            | all isAbsolute [old, new] ->
                Just Arguments {only, old = Kernel old, new = Kernel new}
        _ -> Nothing

{- | The store @state@ uses, from @XDG_STATE_HOME@ and @HOME@. As the XDG
standard says, a relative path counts as unset.
-}
storePath :: Maybe FilePath -> Maybe FilePath -> Maybe FilePath
storePath stateHome home =
    storeIn <$> (absolute stateHome <|> (</> ".local/state") <$> absolute home)
  where
    absolute given = given >>= \path -> if isAbsolute path then Just path else Nothing
