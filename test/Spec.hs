-- | The test suite entry point.
module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import qualified Test.FSRS.Golden as Golden
import qualified Test.FSRS.Properties as Properties
import qualified Test.FSRS.SchedulerSpec as SchedulerSpec
import qualified Test.FSRS.Unit as Unit

main :: IO ()
main =
  defaultMain $
    testGroup
      "haskell-fsrs"
      [ Unit.tests
      , Golden.tests
      , Properties.tests
      , SchedulerSpec.tests
      ]
