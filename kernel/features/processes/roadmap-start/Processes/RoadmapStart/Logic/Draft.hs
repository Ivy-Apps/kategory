{- | Opening an item's empty draft pull request: one commit that changes
nothing, a branch at it, then the pull request. What GitHub shows says which
steps are left, so a run that died, or whose answer was lost, is run again.
-}
module Processes.RoadmapStart.Logic.Draft (
    -- * The branch
    draftBranch,

    -- * What GitHub shows
    Shown (..),
    DefaultBranch (..),
    BranchTip (..),
    Parent (..),
    BranchPull (..),
    PullStage (..),

    -- * What to do
    Step (..),
    Post (..),
    DraftRefusal (..),
    firstStep,
    itemTrailer,
) where

import Data.Functor ((<&>))
import Data.List (find, unsnoc)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (ItemId, Role (..), itemIdText)
import Numeric.Natural (Natural)
import Shared.Stored.StepArtifact (
    Branch,
    PrAddress (..),
    Repo,
    Sha,
    epicOnBranch,
 )

{- | The branch of the item's draft, asked of git by its name. A 10x builds on
an epic's branch alone, so a name that makes none is refused here: no start
would take it.
-}
draftBranch ::
    (Functor f) =>
    (Text -> f (Maybe Branch)) -> Role -> ItemId -> f (Either DraftRefusal Branch)
draftBranch branchNamed role item =
    branchNamed name <&> maybe (Left (NoBranchName name)) Right . (>>= fits)
  where
    name = prefix <> itemIdText item
    (prefix, fits) = case role of
        Engineer -> ("roadmap-", Just)
        TenXEngineer -> ("epic-", \branch -> branch <$ epicOnBranch branch)

-- | A repository, and one branch of it with the pull requests from that name.
data Shown = Shown
    { repo :: Repo
    -- ^ As GitHub names it now, whatever name it was asked by.
    , main :: DefaultBranch
    , tip :: Maybe BranchTip
    -- ^ None when the branch does not exist.
    , pulls :: [BranchPull]
    -- ^ Newest first.
    }
    deriving stock (Eq, Show)

data DefaultBranch = DefaultBranch {name :: Branch, sha :: Sha, tree :: Sha}
    deriving stock (Eq, Show)

-- | The commit a branch is at.
data BranchTip = BranchTip {message :: Text, tree :: Sha, parents :: [Parent]}
    deriving stock (Eq, Show)

newtype Parent = Parent {tree :: Sha}
    deriving stock (Eq, Show)

data BranchPull = BranchPull
    { number :: Natural
    , stage :: PullStage
    , base :: Branch
    , fromFork :: Bool
    -- ^ A fork's branch can have the same name.
    }
    deriving stock (Eq, Show)

data PullStage = PullOpen | PullClosed | PullMerged
    deriving stock (Bounded, Enum, Eq, Show)

data Step
    = Send Post
    | -- | The draft is open: the item gets this pull request.
      LogPull PrAddress
    deriving stock (Eq, Show)

-- | What is made on GitHub, in this order.
data Post
    = MakeCommit
    | -- | At the commit just made, which no read shows: it is on no branch yet.
      CutBranch Sha
    | OpenPull
    deriving stock (Eq, Show)

data DraftRefusal
    = -- | Git takes no branch of this name, or it is no epic's where a 10x needs one.
      NoBranchName Text
    | {- | The branch holds something else than the item's empty commit, and has
      no open pull request to take. The closed one, if any, can be reopened.
      -}
      BranchTaken Branch (Maybe PrAddress)
    deriving stock (Eq, Show)

{- | Where to go on, by what GitHub shows of the item's branch. An open pull
request is taken only from the repository itself to its default branch.
-}
firstStep :: ItemId -> Branch -> Shown -> Either DraftRefusal Step
firstStep item branch shown = case (newest PullOpen, shown.tip) of
    (Just open, _) -> Right (LogPull open)
    (Nothing, Nothing) -> Right (Send MakeCommit)
    (Nothing, Just tip)
        | isEmptyCommitOf item tip -> Right (Send OpenPull)
        | otherwise -> Left (BranchTaken branch (newest PullClosed))
  where
    newest stage = PrAddress shown.repo . (.number) <$> find (isOwn stage) shown.pulls
    isOwn stage pull =
        pull.stage == stage && pull.base == shown.main.name && not pull.fromFork

-- | Whether the commit ends with the item's trailer and changes nothing.
isEmptyCommitOf :: ItemId -> BranchTip -> Bool
isEmptyCommitOf item tip =
    lastLine tip.message == Just (itemTrailer item)
        && tip.parents == [Parent tip.tree]
  where
    lastLine = fmap snd . unsnoc . Text.lines . Text.stripEnd

-- | The git trailer that ends the item's empty commit and tells whose it is.
itemTrailer :: ItemId -> Text
itemTrailer item = "Roadmap-Item: " <> itemIdText item
