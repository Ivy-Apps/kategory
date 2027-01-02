-- | A small world of repositories, so that the sets of a case often overlap.
module Processes.Factory.Testlib.FactoryGen (
    repositoryAt,
    servedAt,
    paneAt,
    genRepositories,
    genServed,
    genFound,
    genCaller,
    genScope,
) where

import Data.Set (Set)
import Data.Set qualified as Set
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Factory.Api
import Processes.Relay.Api (pidOf)
import Shared.Stored.Artifact (absPath)
import Shared.Stored.StepArtifact (parseNonBlank)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (spelled)

repositoryAt :: Int -> Repository
repositoryAt n = Repository (spelled "no path" absPath ("/r" <> show n <> "/.git"))

servedAt :: Int -> Served
servedAt n =
    Served
        { repository = repositoryAt n
        , folder = spelled "no path" absPath ("/r" <> show n)
        }

paneAt :: Int -> PaneId
paneAt = PaneId . spelled "blank" parseNonBlank . tshow

genIndex :: Gen Int
genIndex = Gen.int (Range.constant 0 5)

genRepositories :: Gen (Set Repository)
genRepositories = Gen.set (Range.linear 0 4) (repositoryAt <$> genIndex)

-- | As the saved file holds them: each repository once.
genServed :: Gen [Served]
genServed = map servedAt . Set.toList <$> Gen.set (Range.linear 0 4) genIndex

-- | One pane per program, as 'seen' finds them.
genFound :: Gen [Found (Maybe Repository)]
genFound = Gen.list (Range.linear 0 8) Gen.enumBounded >>= traverse one . zip [1 ..]
  where
    one (n, kind) = do
        place <- Gen.maybe (repositoryAt <$> genIndex)
        pure
            Found
                { kind
                , pane = paneOf kind n
                , target = targetOf kind (fromIntegral n)
                , place
                }
    paneOf kind n = case kind of
        Detached -> Nothing
        _ -> Just (paneAt n)
    targetOf :: Kind -> Natural -> Target
    targetOf kind =
        (if kind `elem` [Server, Waiting] then Group else Single)
            . spelled "no pid" pidOf

genCaller :: Gen Caller
genCaller = Caller . paneAt <$> Gen.int (Range.constant 1 9) <*> genRepositories

genScope :: Gen Scope
genScope = Gen.choice [pure Everything, Only <$> genRepositories]
