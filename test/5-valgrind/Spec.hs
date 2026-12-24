import           SSM.Core.Program               ( Program )
import qualified Test.QuickCheck               as QC
import qualified Test.SSM.Prop                 as T

import           Test.Hspec                     ( describe, hspec )
import           Test.Hspec.QuickCheck          ( prop )

main :: IO ()
main = hspec $
  describe "Random program" $
    prop "runs without Valgrind memory errors"
      (T.propValgrind T.RandomTest :: Program -> QC.Property)
