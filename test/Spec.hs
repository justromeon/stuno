module Main (main) where

import Stuno.MoneySpec qualified as MoneySpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec MoneySpec.spec
