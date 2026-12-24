import           SSM.Core.Program
import qualified Test.QuickCheck               as QC
import qualified Test.SSM.Prop                 as T

import           Test.Hspec                     ( describe
                                                , hspec
                                                )
import           Test.Hspec.QuickCheck          ( prop )

-- | Hspec entry point for arbitrary quickcheck test.
--
-- To specify the number of random programs to test from the command line,
-- adjust the maxSuccess parameters with the -a or --qc-max-success arguments.
-- For instance, invoking from Cabal:
--
-- > cabal test --test-options='-a 420'
--
main :: IO ()
main = hspec $ do
  describe "Random program" $ do

    prop "compiles and runs according to interpreter"
         (T.propCorrect T.RandomTest :: Program -> QC.Property)
