module Main (main) where

import Stuno.MoneySpec qualified as MoneySpec
import Stuno.TypesSpec qualified as TypesSpec
import Stuno.ValidateSpec qualified as ValidateSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  MoneySpec.spec
  TypesSpec.spec
  ValidateSpec.spec
