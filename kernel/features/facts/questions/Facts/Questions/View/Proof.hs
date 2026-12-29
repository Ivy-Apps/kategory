-- | How a proof of chief's reads: where its quote stands.
module Facts.Questions.View.Proof (proofSourceText) where

import Data.Text (Text)
import Facts.Questions.Data.Stored.Decider (Proof (..), ProofSource (..))
import Shared.Stored.FilePath (lineText, pathText)
import Shared.Stored.Id (numberedText)
import Shared.Stored.StepArtifact (repoText, shortSha)

-- | Where a proof's quote stands: the line of chief's run, or the repo's file at its commit.
proofSourceText :: Proof -> Text
proofSourceText proof = case proof.foundIn of
    InstructedLine n -> instructed n
    PermittedPlan n _ -> instructed n
    RepoFile repo sha path at ->
        repoText repo
            <> "@"
            <> shortSha sha
            <> " "
            <> pathText path
            <> ":"
            <> lineText at
  where
    instructed n = "instructed " <> numberedText proof.chief n
