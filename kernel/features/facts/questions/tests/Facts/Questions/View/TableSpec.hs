module Facts.Questions.View.TableSpec (spec) where

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Store.Table (Insert (..), Value (..))
import Facts.Questions.Data.Stored.Need (Need (..))
import Facts.Questions.View.Table (Reading (..), rows)
import Numeric.Natural (Natural)
import Shared.Stored.Id (TaskRef (..))
import Shared.Stored.StepArtifact (TaskId (..))
import Shared.Testlib.Spelled (run, titled, uri)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Questions.View.Table" $ do
    it "gives user_needs a row per need, by its seq" $
        rowsOf "user_needs" needing
            `shouldBe` [
                           [ ("run_id", SqlText "r7f2")
                           , ("id", SqlInteger 4)
                           , ("text", SqlText "rotate the key")
                           , ("url", SqlText "https://keys.test/1")
                           ]
                       ,
                           [ ("run_id", SqlText "r7f2")
                           , ("id", SqlInteger 9)
                           , ("text", SqlText "pay the bill")
                           , ("url", SqlNull)
                           ]
                       ]
    it "gives user_need_blocks a row per task a need holds up, after every need" $ do
        rowsOf "user_need_blocks" needing
            `shouldBe` [ blocked 4 2 "a"
                       , blocked 4 2 "b"
                       , blocked 9 2 "a"
                       ]
        map (.table) (rows needing)
            `shouldBe` [ "user_needs"
                       , "user_needs"
                       , "user_need_blocks"
                       , "user_need_blocks"
                       , "user_need_blocks"
                       ]
  where
    blocked need breakdown task =
        [ ("run_id", SqlText "r7f2")
        , ("user_need_id", SqlInteger need)
        , ("breakdown_id", SqlInteger breakdown)
        , ("task_id", SqlText task)
        ]

-- | The cells of the reading's rows in this table, in the order they are stored.
rowsOf :: Text -> Reading -> [[(Text, Value)]]
rowsOf table reading = [toList row.values | row <- rows reading, row.table == table]

-- | A run whose user has two things to do, each holding up tasks.
needing :: Reading
needing =
    Reading
        { run
        , lines = []
        , hooked = Map.empty
        , pending = []
        , needs =
            Map.fromList
                [ (9, Need (titled "pay the bill") (tasks ["a"]) Nothing)
                ,
                    ( 4
                    , Need
                        (titled "rotate the key")
                        (tasks ["b", "a"])
                        (Just (uri "https://keys.test/1"))
                    )
                ]
        }
  where
    tasks = Set.fromList . map (\task -> TaskRef (TaskId task) (2 :: Natural))
