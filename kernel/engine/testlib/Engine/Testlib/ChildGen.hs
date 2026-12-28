-- | Child runs: generators of one, its hand-back and who starts it.
module Engine.Testlib.ChildGen (
    genChild,
    genSaid,
    genStop,
    genPrincipal,
    childOf,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Child (Child (..), Said (..), Stop (..))
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Parent (..),
    Principal (..),
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Shared.Testlib.IdGen (genQId, genRunId, genTaskId, genTaskRef)
import Shared.Testlib.PathGen (genPath)
import Shared.Testlib.Spelled (runId)
import Shared.Testlib.TaskFixtures (refTo)
import Shared.Testlib.TaskGen (genShape)
import Shared.Testlib.TextGen (genOneLine, genText)

-- | A child run of a task, or of none.
genChild :: Gen Child
genChild =
    Child
        <$> genRunId
        <*> Gen.choice [Tasked <$> genTaskRef, pure Untasked]
        <*> genPath

genSaid :: Gen Said
genSaid =
    Gen.choice
        [ Finished <$> genOneLine <*> Gen.enumBounded
        , AsksUp <$> genQId
        , Awaits <$> Gen.enumBounded <*> genOneLine
        , -- No agent hands back chief's close.
          Ended <$> genStop
        ]

-- | Who starts a run: the user, a parent run of any link, or a caller.
genPrincipal :: Gen Principal
genPrincipal =
    Gen.choice
        [ ByUser <$> genShape
        , ByRole
            <$> ( Parent
                    <$> genRunId
                    <*> Gen.choice
                        [InFan <$> Gen.choice [Tasked <$> genTaskId, pure Untasked], pure Direct]
                )
            <*> genShape
            <*> Gen.enumBounded
        , ByCaller <$> genShape
        ]

genStop :: (Bounded reason, Enum reason) => Gen (Stop reason)
genStop = Stop <$> Gen.enumBounded <*> genText

-- | The child run of this id, for this task.
childOf :: Text -> Text -> Child
childOf child task = Child (runId child) (Tasked (refTo task)) (Text.unpack child)
