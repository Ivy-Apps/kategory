{-# OPTIONS_GHC -Wno-missing-signatures #-}

-- | The facts' plan edits as the run logs them, for specs that fold events.
module Run.Testlib.EditEvents (slotsPlanted, slotsPastCap, groupsPlanted, groupsReplanted) where

import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Verifiers qualified as Verifier
import Run.Edits (groupEvent, slotEdits, slotEvent)

slotsPlanted a b c d = map slotEvent (Reviewer.planting a b c d)

slotsPastCap fuel = Reviewer.pastCap fuel . slotEdits

groupsPlanted a b c = map groupEvent (Verifier.planting a b c)

groupsReplanted a b c d e = map groupEvent (Verifier.replanting a b c d e)
