module Main (main) where

import Stuno.CliSpec qualified as CliSpec
import Stuno.MoneySpec qualified as MoneySpec
import Stuno.ReconcileSpec qualified as ReconcileSpec
import Stuno.ReportSpec qualified as ReportSpec
import Stuno.TypesSpec qualified as TypesSpec
import Stuno.ValidateSpec qualified as ValidateSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  MoneySpec.spec
  TypesSpec.spec
  ValidateSpec.spec
  ReconcileSpec.spec
  ReportSpec.spec
  CliSpec.spec
