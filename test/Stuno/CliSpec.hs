module Stuno.CliSpec (spec) where

import Control.Exception (bracket)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.List (isInfixOf)
import Stuno.TestSupport (reconciledBankCsv, reconciledLedgerCsv)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  describe "stuno CLI reconciled execution and flags" $ do
    it "exits 0 and emits deterministic JSON to stdout for a reconciled run, supports --output, --compact, --date-window, --version, and --help" $
      withTempWorkDir "reconciled" $ \tmpDir -> do
        let bankPath = tmpDir </> "bank_actuals.csv"
            ledgerPath = tmpDir </> "portfolio_ledger.csv"
            outPath = tmpDir </> "report.json"
        BS.writeFile bankPath reconciledBankCsv
        BS.writeFile ledgerPath reconciledLedgerCsv

        (codeStdout, stdoutPretty, stderrPretty) <-
          readProcessWithExitCode "stuno" ["--bank", bankPath, "--ledger", ledgerPath] ""
        codeStdout `shouldBe` ExitSuccess
        stderrPretty `shouldBe` ""
        stdoutPretty `shouldSatisfy` isInfixOf "\"status\": \"RECONCILED\""
        stdoutPretty `shouldSatisfy` isInfixOf "\"date_window_days\": 3"
        stdoutPretty `shouldSatisfy` isInfixOf "\"file_name\": \"bank_actuals.csv\""
        stdoutPretty `shouldSatisfy` isInfixOf "\"sha256\": \"5a632549d023a1db33e93a3bd0b8f547a02f4bbf9b7401aea8378523017aa624\""

        (codeFile, stdoutFile, stderrFile) <-
          readProcessWithExitCode
            "stuno"
            ["--bank", bankPath, "--ledger", ledgerPath, "--output", outPath, "--date-window", "5", "--compact"]
            ""
        codeFile `shouldBe` ExitSuccess
        stdoutFile `shouldBe` ""
        stderrFile `shouldBe` ""
        written <- BS8.unpack <$> BS.readFile outPath
        written `shouldSatisfy` (not . elem '\n')
        written `shouldSatisfy` isInfixOf "\"date_window_days\":5"
        written `shouldSatisfy` isInfixOf "\"status\":\"RECONCILED\""

        (codeVer, stdoutVer, stderrVer) <- readProcessWithExitCode "stuno" ["--version"] ""
        codeVer `shouldBe` ExitSuccess
        stderrVer `shouldBe` ""
        stdoutVer `shouldSatisfy` isInfixOf "0.1.0.0"

        (codeHelp, stdoutHelp, stderrHelp) <- readProcessWithExitCode "stuno" ["--help"] ""
        codeHelp `shouldBe` ExitSuccess
        stderrHelp `shouldBe` ""
        stdoutHelp `shouldSatisfy` isInfixOf "--bank"
        stdoutHelp `shouldSatisfy` isInfixOf "--ledger"
        stdoutHelp `shouldSatisfy` isInfixOf "--date-window"
        stdoutHelp `shouldSatisfy` isInfixOf "--compact"

  describe "stuno CLI discrepancy and failure exit codes" $ do
    it "exits 2 and emits DISCREPANCIES_FOUND JSON when unmatched residuals exist" $
      withTempWorkDir "discrepancies" $ \tmpDir -> do
        let bankPath = tmpDir </> "bank_actuals.csv"
            ledgerPath = tmpDir </> "portfolio_ledger.csv"
            outPath = tmpDir </> "discrepancy_report.json"
        BS.writeFile
          bankPath
          ( BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,-250000.00,USD,WIRE-2026-001,Acme Robotics Inc,Series A wire"
              , "BNK-0002,2026-03-11,-50.00,USD,,Wire Bank,fee"
              ]
          )
        BS.writeFile ledgerPath reconciledLedgerCsv

        (code, stdoutStr, stderrStr) <-
          readProcessWithExitCode "stuno" ["--bank", bankPath, "--ledger", ledgerPath, "--output", outPath] ""
        code `shouldBe` ExitFailure 2
        stdoutStr `shouldBe` ""
        stderrStr `shouldBe` ""
        written <- BS8.unpack <$> BS.readFile outPath
        written `shouldSatisfy` isInfixOf "\"status\": \"DISCREPANCIES_FOUND\""
        written `shouldSatisfy` isInfixOf "\"MissingInLedger\": 1"
        written `shouldSatisfy` isInfixOf "\"ExactMatch\": 1"

    it "exits 1 with VALIDATION_FAILED JSON on stderr and never creates or overwrites --output on validation failure" $
      withTempWorkDir "validation-failure" $ \tmpDir -> do
        let bankPath = tmpDir </> "bank_actuals.csv"
            ledgerPath = tmpDir </> "portfolio_ledger.csv"
            missingOutPath = tmpDir </> "should_not_exist.json"
            existingOutPath = tmpDir </> "existing_report.json"
        BS.writeFile
          bankPath
          ( BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,100.005,USD,WIRE-1,Acme,bad precision"
              ]
          )
        BS.writeFile ledgerPath reconciledLedgerCsv
        BS.writeFile existingOutPath "preserved-content"

        (codeNew, stdoutNew, stderrNew) <-
          readProcessWithExitCode "stuno" ["--bank", bankPath, "--ledger", ledgerPath, "--output", missingOutPath] ""
        codeNew `shouldBe` ExitFailure 1
        stdoutNew `shouldBe` ""
        stderrNew `shouldSatisfy` isInfixOf "\"status\": \"VALIDATION_FAILED\""
        stderrNew `shouldSatisfy` isInfixOf "\"code\": \"ExcessDecimalPrecision\""
        existsAfter <- doesFileExist missingOutPath
        existsAfter `shouldBe` False

        (codeExisting, stdoutExisting, stderrExisting) <-
          readProcessWithExitCode "stuno" ["--bank", bankPath, "--ledger", ledgerPath, "--output", existingOutPath] ""
        codeExisting `shouldBe` ExitFailure 1
        stdoutExisting `shouldBe` ""
        stderrExisting `shouldSatisfy` isInfixOf "\"status\": \"VALIDATION_FAILED\""
        BS.readFile existingOutPath >>= (`shouldBe` "preserved-content")

    it "exits 1 with FileReadError accumulated alongside other validation errors on stderr and leaves --output untouched" $
      withTempWorkDir "file-read-error" $ \tmpDir -> do
        let missingBankPath = tmpDir </> "missing_bank.csv"
            emptyLedgerPath = tmpDir </> "empty_ledger.csv"
            outPath = tmpDir </> "untouched.json"
        BS.writeFile emptyLedgerPath ""

        (code, stdoutStr, stderrStr) <-
          readProcessWithExitCode "stuno" ["--bank", missingBankPath, "--ledger", emptyLedgerPath, "--output", outPath] ""
        code `shouldBe` ExitFailure 1
        stdoutStr `shouldBe` ""
        stderrStr `shouldSatisfy` isInfixOf "\"status\": \"VALIDATION_FAILED\""
        stderrStr `shouldSatisfy` isInfixOf "\"code\": \"FileReadError\""
        stderrStr `shouldSatisfy` isInfixOf "\"source_file\": \"missing_bank.csv\""
        stderrStr `shouldSatisfy` isInfixOf "\"code\": \"EmptyFile\""
        stderrStr `shouldSatisfy` isInfixOf "\"source_file\": \"empty_ledger.csv\""
        existsAfter <- doesFileExist outPath
        existsAfter `shouldBe` False

    it "emits non-empty source_file in FileReadError JSON for trailing-slash directory paths" $
      withTempWorkDir "trailing-slash" $ \tmpDir -> do
        let dirPath = tmpDir <> "/"
        (code, stdoutStr, stderrStr) <-
          readProcessWithExitCode "stuno" ["--bank", dirPath, "--ledger", dirPath] ""
        code `shouldBe` ExitFailure 1
        stdoutStr `shouldBe` ""
        stderrStr `shouldSatisfy` isInfixOf "\"code\": \"FileReadError\""
        stderrStr `shouldSatisfy` (not . isInfixOf "\"source_file\": \"\"")
        stderrStr `shouldSatisfy` isInfixOf "\"source_file\": \"stuno-cli-spec-trailing-slash\""

    it "exits 1 on negative or non-decimal --date-window values and missing required flags" $
      withTempWorkDir "usage-errors" $ \tmpDir -> do
        let bankPath = tmpDir </> "bank_actuals.csv"
            ledgerPath = tmpDir </> "portfolio_ledger.csv"
        BS.writeFile bankPath reconciledBankCsv
        BS.writeFile ledgerPath reconciledLedgerCsv

        (codeNeg, stdoutNeg, stderrNeg) <-
          readProcessWithExitCode
            "stuno"
            ["--bank", bankPath, "--ledger", ledgerPath, "--date-window", "-1"]
            ""
        codeNeg `shouldBe` ExitFailure 1
        stdoutNeg `shouldBe` ""
        stderrNeg `shouldSatisfy` isInfixOf "non-negative"

        mapM_
          ( \badWindow -> do
              (codeBad, stdoutBad, stderrBad) <-
                readProcessWithExitCode
                  "stuno"
                  ["--bank", bankPath, "--ledger", ledgerPath, "--date-window", badWindow]
                  ""
              codeBad `shouldBe` ExitFailure 1
              stdoutBad `shouldBe` ""
              stderrBad `shouldSatisfy` isInfixOf "Invalid integer"
          )
          ["0x10", "(3)", "+3", "abc", ""]

        (codeMissing, stdoutMissing, stderrMissing) <-
          readProcessWithExitCode "stuno" ["--bank", bankPath] ""
        codeMissing `shouldBe` ExitFailure 1
        stdoutMissing `shouldBe` ""
        stderrMissing `shouldSatisfy` isInfixOf "--ledger"

    it "exits 1 cleanly when --output cannot be written" $
      withTempWorkDir "unwritable-output" $ \tmpDir -> do
        let bankPath = tmpDir </> "bank_actuals.csv"
            ledgerPath = tmpDir </> "portfolio_ledger.csv"
            badOutPath = tmpDir </> "missing-parent-dir" </> "report.json"
        BS.writeFile bankPath reconciledBankCsv
        BS.writeFile ledgerPath reconciledLedgerCsv

        (code, stdoutStr, stderrStr) <-
          readProcessWithExitCode
            "stuno"
            ["--bank", bankPath, "--ledger", ledgerPath, "--output", badOutPath]
            ""
        code `shouldBe` ExitFailure 1
        stdoutStr `shouldBe` ""
        stderrStr `shouldSatisfy` isInfixOf "Failed to write output file"

withTempWorkDir :: String -> (FilePath -> IO a) -> IO a
withTempWorkDir suffix action =
  bracket acquire removeDirectoryRecursive action
  where
    acquire = do
      baseTmp <- getTemporaryDirectory
      let dir = baseTmp </> ("stuno-cli-spec-" <> suffix)
      createDirectoryIfMissing True dir
      pure dir
