module Stuno.ReportSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.List (isInfixOf, nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorian)
import Stuno
  ( CsvInput (..)
  , JsonFormat (..)
  , RawInputs (..)
  , ReconciliationReport (..)
  , ReconciliationStatus (..)
  , defaultReconcileConfig
  , encodeReconciliationReport
  , encodeValidationReport
  , fileReadError
  , reconcileCsvInputs
  )
import Stuno.Domain.Money
  ( Currency (..)
  , Money
  , addMoney
  , formatMoney
  , parseNonZeroMoney
  , subMoney
  , zeroMoney
  )
import Stuno.Domain.Types
  ( BankActual (..)
  , EntryType (..)
  , LedgerEntry (..)
  , bankCurrency
  , defaultBankSourceFile
  , defaultLedgerSourceFile
  , ledgerCurrency
  , sourceFileBasename
  , unBankTxId
  , unLedgerEntryId
  , unSourceFile
  )
import Stuno.Reconcile
  ( Classification (..)
  , MissingInBankRecord (..)
  , MissingInLedgerRecord (..)
  , ReconciliationItem (..)
  , reconcile
  )
import Stuno.Report
  ( CurrencySummary (..)
  , InputFileMetadata (..)
  , LineageTotal (..)
  , ReconciliationSummary (..)
  , ReportInputsMetadata (..)
  , ReportMetadata (..)
  , ValidationReportStatus (..)
  , buildReconciliationReport
  , buildValidationReport
  , validationReportErrorCount
  , validationReportStatus
  )
import Stuno.TestSupport
  ( expectBankTxId
  , expectFundId
  , expectLedgerEntryId
  , expectRight
  , expectRowNumber
  , expectSourceFile
  , genReconcileDataset
  , reconciledBankCsv
  , reconciledLedgerCsv
  )
import Stuno.Validate (ValidatedInputs (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (forAll, property, shuffle)

spec :: Spec
spec = do
  describe "Pure reconciliation pipeline and deterministic JSON report" $ do
    it "emits byte-for-byte deterministic pretty and compact JSON with SHA-256 metadata for a reconciled ExactMatch" $ do
      bankFile <- expectSourceFile "/tmp/export/bank_actuals.csv"
      ledgerFile <- expectSourceFile "/tmp/export/portfolio_ledger.csv"
      let inputs =
            RawInputs
              { rawBankInput = CsvInput bankFile reconciledBankCsv
              , rawLedgerInput = CsvInput ledgerFile reconciledLedgerCsv
              }
      case reconcileCsvInputs defaultReconcileConfig inputs of
        Left errReport -> expectationFailure ("expected reconciled report, got validation errors: " <> show errReport)
        Right report -> do
          summaryStatus (reportSummary report) `shouldBe` Reconciled
          encodeReconciliationReport PrettyJson report `shouldBe` BL.fromStrict expectedPrettyJson
          encodeReconciliationReport CompactJson report `shouldBe` BL.fromStrict expectedCompactJson

    it "separates multi-currency totals, sorts lineage IDs, and reports DISCREPANCIES_FOUND for residuals" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let bankCsv :: ByteString
          bankCsv =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0002,2026-03-11,-50.00,USD,,Vendor B,"
              , "BNK-0001,2026-03-10,-100.00,USD,WIRE-1,Vendor A,exact"
              , "BNK-0003,2026-03-12,500000,JPY,,LP Japan,capital call"
              ]
          ledgerCsv :: ByteString
          ledgerCsv =
            BS8.unlines
              [ "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type"
              , "LDG-0002,2026-03-11,25.50,USD,,FUND-I,Vendor C,Refund"
              , "LDG-0003,2026-03-12,-1200.00,EUR,,FUND-I,Euro Co,Expense"
              , "LDG-0001,2026-03-10,-100.00,USD,wire-1,FUND-I,Vendor A,Expense"
              ]
          inputs =
            RawInputs
              { rawBankInput = CsvInput bankFile bankCsv
              , rawLedgerInput = CsvInput ledgerFile ledgerCsv
              }
      case reconcileCsvInputs defaultReconcileConfig inputs of
        Left errReport -> expectationFailure ("expected report, got validation error: " <> show errReport)
        Right report -> do
          let summary = reportSummary report
          summaryStatus summary `shouldBe` DiscrepanciesFound
          summaryReconciledItemCount summary `shouldBe` 1
          summaryDiscrepancyItemCount summary `shouldBe` 4
          summaryTotalBankRecords summary `shouldBe` 3
          summaryTotalLedgerRecords summary `shouldBe` 3
          summaryCountsByClassification summary
            `shouldBe` Map.fromList
              [ (ExactMatch, 1)
              , (MatchedWithDateDrift, 0)
              , (MatchedByFallback, 0)
              , (NettedReversal, 0)
              , (AmountMismatch, 0)
              , (CurrencyMismatch, 0)
              , (DateOutOfWindow, 0)
              , (AmbiguousMatch, 0)
              , (MissingInLedger, 2)
              , (MissingInBank, 2)
              ]
          Map.keys (summaryByCurrency summary) `shouldBe` [EUR, JPY, USD]
          let formatTotal t =
                ( formatMoney (lineageTotalAmount t)
                , map unBankTxId (lineageTotalBankIds t)
                , map unLedgerEntryId (lineageTotalLedgerIds t)
                )
          case Map.lookup USD (summaryByCurrency summary) of
            Nothing -> expectationFailure "expected USD summary"
            Just usd -> do
              formatTotal (currencyBankTotal usd) `shouldBe` ("-150.00", ["BNK-0001", "BNK-0002"], [])
              formatTotal (currencyLedgerTotal usd) `shouldBe` ("-74.50", [], ["LDG-0001", "LDG-0002"])
              formatTotal (currencyMatchedTotal usd) `shouldBe` ("-100.00", ["BNK-0001"], ["LDG-0001"])
              formatTotal (currencyDiscrepancyBankTotal usd) `shouldBe` ("-50.00", ["BNK-0002"], [])
              formatTotal (currencyDiscrepancyLedgerTotal usd) `shouldBe` ("25.50", [], ["LDG-0002"])
              formatTotal (currencyNetVariance usd) `shouldBe` ("-75.50", ["BNK-0001", "BNK-0002"], ["LDG-0001", "LDG-0002"])
          case Map.lookup JPY (summaryByCurrency summary) of
            Nothing -> expectationFailure "expected JPY summary"
            Just jpy -> do
              formatTotal (currencyBankTotal jpy) `shouldBe` ("500000", ["BNK-0003"], [])
              formatTotal (currencyLedgerTotal jpy) `shouldBe` ("0", [], [])
              formatTotal (currencyMatchedTotal jpy) `shouldBe` ("0", [], [])
              formatTotal (currencyDiscrepancyBankTotal jpy) `shouldBe` ("500000", ["BNK-0003"], [])
              formatTotal (currencyDiscrepancyLedgerTotal jpy) `shouldBe` ("0", [], [])
              formatTotal (currencyNetVariance jpy) `shouldBe` ("500000", ["BNK-0003"], [])
          case Map.lookup EUR (summaryByCurrency summary) of
            Nothing -> expectationFailure "expected EUR summary"
            Just eur -> do
              formatTotal (currencyBankTotal eur) `shouldBe` ("0.00", [], [])
              formatTotal (currencyLedgerTotal eur) `shouldBe` ("-1200.00", [], ["LDG-0003"])
              formatTotal (currencyDiscrepancyLedgerTotal eur) `shouldBe` ("-1200.00", [], ["LDG-0003"])
              formatTotal (currencyNetVariance eur) `shouldBe` ("1200.00", [], ["LDG-0003"])

    it "fails closed with ValidationReport when inputs fail boundary validation" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let badBankCsv =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,0.00,USD,W1,Acme,"
              ]
          validLedgerCsv =
            "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type\n"
          inputs =
            RawInputs
              { rawBankInput = CsvInput bankFile badBankCsv
              , rawLedgerInput = CsvInput ledgerFile validLedgerCsv
              }
      case reconcileCsvInputs defaultReconcileConfig inputs of
        Right _ -> expectationFailure "expected Left ValidationReport"
        Left errReport -> do
          validationReportStatus errReport `shouldBe` ValidationFailed
          validationReportErrorCount errReport `shouldBe` 1

    it "reconciles header-only CSV files cleanly as RECONCILED with empty items and currencies" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let inputs =
            RawInputs
              { rawBankInput = CsvInput bankFile "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo\n"
              , rawLedgerInput = CsvInput ledgerFile "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type\n"
              }
      case reconcileCsvInputs defaultReconcileConfig inputs of
        Left errReport -> expectationFailure ("expected reconciled empty report, got: " <> show errReport)
        Right report -> do
          summaryStatus (reportSummary report) `shouldBe` Reconciled
          reportItems report `shouldBe` []
          summaryByCurrency (reportSummary report) `shouldBe` Map.empty

  describe "Canonical ordering and basename normalization edge cases" $ do
    it "sorts ValidationReport errors by serialized source_file basename rather than raw directory prefix" $ do
      pathZ <- expectSourceFile "/a/z.csv"
      pathA <- expectSourceFile "/z/a.csv"
      let report = buildValidationReport (fileReadError pathZ "err z" :| [fileReadError pathA "err a"])
          rendered = BS8.unpack (BL.toStrict (encodeValidationReport report))
          idxA = substringIndex "\"source_file\": \"a.csv\"" rendered
          idxZ = substringIndex "\"source_file\": \"z.csv\"" rendered
      case (idxA, idxZ) of
        (Just aPos, Just zPos) -> aPos `shouldSatisfy` (< zPos)
        _ -> expectationFailure ("expected both basenames in JSON: " <> rendered)

    it "never emits empty source_file or file_name for trailing-slash or root paths" $ do
      slashDir <- expectSourceFile "/tmp/export/"
      multiSlash <- expectSourceFile "/tmp/export///"
      rootPath <- expectSourceFile "/"
      sourceFileBasename slashDir `shouldBe` "export"
      sourceFileBasename multiSlash `shouldBe` "export"
      sourceFileBasename rootPath `shouldBe` "/"
      let errReport = buildValidationReport (fileReadError slashDir "is a directory" :| [fileReadError rootPath "is a directory"])
          renderedErr = BS8.unpack (BL.toStrict (encodeValidationReport errReport))
      renderedErr `shouldSatisfy` (not . isInfixOf "\"source_file\": \"\"")
      renderedErr `shouldSatisfy` isInfixOf "\"source_file\": \"export\""
      renderedErr `shouldSatisfy` isInfixOf "\"source_file\": \"/\""
      let rawInputs =
            RawInputs
              { rawBankInput = CsvInput slashDir "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo\n"
              , rawLedgerInput = CsvInput rootPath "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type\n"
              }
          report = buildReconciliationReport defaultReconcileConfig rawInputs (ValidatedInputs [] []) []
          inputsMeta = reportInputs (reportMetadata report)
      unSourceFile (inputFileName (bankInputMetadata inputsMeta)) `shouldBe` "export"
      unSourceFile (inputFileName (ledgerInputMetadata inputsMeta)) `shouldBe` "/"

    it "canonically sorts unsorted reconciliation_items passed directly to buildReconciliationReport" $ do
      b1Id <- expectBankTxId "BNK-0001"
      b2Id <- expectBankTxId "BNK-0002"
      l1Id <- expectLedgerEntryId "LDG-0001"
      fundId <- expectFundId "FUND-I"
      row2 <- expectRowNumber 2
      row3 <- expectRowNumber 3
      amt <- expectRight (parseNonZeroMoney USD "-100.00")
      let b1 = BankActual b1Id (fromGregorian 2026 3 10) amt Nothing "Acme" Nothing row2 defaultBankSourceFile
          b2 = BankActual b2Id (fromGregorian 2026 3 10) amt Nothing "Beta" Nothing row3 defaultBankSourceFile
          l1 = LedgerEntry l1Id (fromGregorian 2026 3 10) amt Nothing fundId "Acme" Expense row2 defaultLedgerSourceFile
          unsortedItems =
            [ MissingInBankItem (MissingInBankRecord l1)
            , MissingInLedgerItem (MissingInLedgerRecord b2)
            , MissingInLedgerItem (MissingInLedgerRecord b1)
            ]
          rawInputs = RawInputs (CsvInput defaultBankSourceFile "") (CsvInput defaultLedgerSourceFile "")
          report = buildReconciliationReport defaultReconcileConfig rawInputs (ValidatedInputs [b1, b2] [l1]) unsortedItems
      reportItems report
        `shouldBe` [ MissingInLedgerItem (MissingInLedgerRecord b1)
                   , MissingInLedgerItem (MissingInLedgerRecord b2)
                   , MissingInBankItem (MissingInBankRecord l1)
                   ]

  describe "Summary accounting and lineage invariants (QuickCheck)" $ do
    it "conserves totals per currency and satisfies all accounting identities" $
      property $
        forAll genReconcileDataset $ \(banks, ledgers) ->
          let report = buildReportForDataset banks ledgers
              summary = reportSummary report
           in all (checkCurrencyConservation banks ledgers) (Map.toList (summaryByCurrency summary))

    it "produces sorted duplicate-free lineage IDs that reconstruct every summary amount exactly" $
      property $
        forAll genReconcileDataset $ \(banks, ledgers) ->
          let report = buildReportForDataset banks ledgers
              summary = reportSummary report
           in all (checkCurrencyLineage banks ledgers) (Map.toList (summaryByCurrency summary))

    it "produces identical ReconciliationSummary and items under input row permutations" $
      property $
        forAll genReconcileDataset $ \(banks, ledgers) ->
          forAll ((,) <$> shuffle banks <*> shuffle ledgers) $ \(permBanks, permLedgers) ->
            let baseReport = buildReportForDataset banks ledgers
                permReport = buildReportForDataset permBanks permLedgers
             in reportItems permReport == reportItems baseReport
                  && reportSummary permReport == reportSummary baseReport

buildReportForDataset :: [BankActual] -> [LedgerEntry] -> ReconciliationReport
buildReportForDataset banks ledgers =
  let items = reconcile defaultReconcileConfig banks ledgers
      rawInputs = RawInputs (CsvInput defaultBankSourceFile "") (CsvInput defaultLedgerSourceFile "")
   in buildReconciliationReport defaultReconcileConfig rawInputs (ValidatedInputs banks ledgers) items

checkCurrencyConservation :: [BankActual] -> [LedgerEntry] -> (Currency, CurrencySummary) -> Bool
checkCurrencyConservation banks ledgers (currency, cs) =
  let expectedBank = sumMoneyStrict currency [bankAmount b | b <- banks, bankCurrency b == currency]
      expectedLedger = sumMoneyStrict currency [ledgerAmount l | l <- ledgers, ledgerCurrency l == currency]
      bankTotal = lineageTotalAmount (currencyBankTotal cs)
      ledgerTotal = lineageTotalAmount (currencyLedgerTotal cs)
      matchedTotal = lineageTotalAmount (currencyMatchedTotal cs)
      discBank = lineageTotalAmount (currencyDiscrepancyBankTotal cs)
      discLedger = lineageTotalAmount (currencyDiscrepancyLedgerTotal cs)
      nettedBank = lineageTotalAmount (currencyNettedReversalBankTotal cs)
      nettedLedger = lineageTotalAmount (currencyNettedReversalLedgerTotal cs)
      netVar = lineageTotalAmount (currencyNetVariance cs)
   in expectedBank == Right bankTotal
        && expectedLedger == Right ledgerTotal
        && subMoney bankTotal ledgerTotal == Right netVar
        && sumMoneyStrict currency [matchedTotal, discBank, nettedBank] == Right bankTotal
        && sumMoneyStrict currency [matchedTotal, discLedger, nettedLedger] == Right ledgerTotal

checkCurrencyLineage :: [BankActual] -> [LedgerEntry] -> (Currency, CurrencySummary) -> Bool
checkCurrencyLineage banks ledgers (currency, cs) =
  let bankMap = Map.fromList [(bankTxId b, bankAmount b) | b <- banks, bankCurrency b == currency]
      ledgerMap = Map.fromList [(ledgerEntryId l, ledgerAmount l) | l <- ledgers, ledgerCurrency l == currency]
      checkBankOnly total =
        isSortedUnique (lineageTotalBankIds total)
          && null (lineageTotalLedgerIds total)
          && lookupSum currency bankMap (lineageTotalBankIds total) == Just (lineageTotalAmount total)
      checkLedgerOnly total =
        null (lineageTotalBankIds total)
          && isSortedUnique (lineageTotalLedgerIds total)
          && lookupSum currency ledgerMap (lineageTotalLedgerIds total) == Just (lineageTotalAmount total)
      matched = currencyMatchedTotal cs
      checkMatched =
        isSortedUnique (lineageTotalBankIds matched)
          && isSortedUnique (lineageTotalLedgerIds matched)
          && lookupSum currency bankMap (lineageTotalBankIds matched) == Just (lineageTotalAmount matched)
          && lookupSum currency ledgerMap (lineageTotalLedgerIds matched) == Just (lineageTotalAmount matched)
      netVar = currencyNetVariance cs
      checkNetVar =
        isSortedUnique (lineageTotalBankIds netVar)
          && isSortedUnique (lineageTotalLedgerIds netVar)
          && case (lookupSum currency bankMap (lineageTotalBankIds netVar), lookupSum currency ledgerMap (lineageTotalLedgerIds netVar)) of
            (Just bSum, Just lSum) -> subMoney bSum lSum == Right (lineageTotalAmount netVar)
            _ -> False
   in checkBankOnly (currencyBankTotal cs)
        && checkLedgerOnly (currencyLedgerTotal cs)
        && checkBankOnly (currencyDiscrepancyBankTotal cs)
        && checkLedgerOnly (currencyDiscrepancyLedgerTotal cs)
        && checkBankOnly (currencyNettedReversalBankTotal cs)
        && checkLedgerOnly (currencyNettedReversalLedgerTotal cs)
        && checkMatched
        && checkNetVar

lookupSum :: Ord k => Currency -> Map.Map k Money -> [k] -> Maybe Money
lookupSum currency mp ids = do
  amounts <- traverse (`Map.lookup` mp) ids
  either (\_ -> Nothing) Just (sumMoneyStrict currency amounts)

sumMoneyStrict :: Currency -> [Money] -> Either String Money
sumMoneyStrict currency =
  foldl' step (Right (zeroMoney currency))
  where
    step (Left err) _ = Left err
    step (Right acc) m = either (Left . show) Right (addMoney acc m)

isSortedUnique :: Ord a => [a] -> Bool
isSortedUnique xs = sort xs == xs && length (nub xs) == length xs

substringIndex :: String -> String -> Maybe Int
substringIndex needle haystack =
  let (before, rest) = T.breakOn (T.pack needle) (T.pack haystack)
   in if T.null rest then Nothing else Just (T.length before)

expectedPrettyJson :: ByteString
expectedPrettyJson =
  BS8.intercalate
    "\n"
    [ "{"
    , "  \"metadata\": {"
    , "    \"config\": {"
    , "      \"date_window_days\": 3"
    , "    },"
    , "    \"inputs\": {"
    , "      \"bank_actuals\": {"
    , "        \"file_name\": \"bank_actuals.csv\","
    , "        \"record_count\": 1,"
    , "        \"sha256\": \"5a632549d023a1db33e93a3bd0b8f547a02f4bbf9b7401aea8378523017aa624\""
    , "      },"
    , "      \"portfolio_ledger\": {"
    , "        \"file_name\": \"portfolio_ledger.csv\","
    , "        \"record_count\": 1,"
    , "        \"sha256\": \"4ac37d8aaa053d757da4d156dac18acd172bda2531696e4434cf2d3f648503e2\""
    , "      }"
    , "    },"
    , "    \"schema_version\": \"1.0.0\","
    , "    \"tool\": \"stuno\","
    , "    \"tool_version\": \"0.1.0.0\""
    , "  },"
    , "  \"reconciliation_items\": ["
    , "    {"
    , "      \"classification\": \"ExactMatch\","
    , "      \"details\": {"
    , "        \"amount_delta\": null,"
    , "        \"currency\": \"USD\","
    , "        \"date_drift_days\": 0,"
    , "        \"reason\": \"Matched on wire_ref, currency, exact amount, and exact date\","
    , "        \"side\": null,"
    , "        \"sign_inverted\": null"
    , "      },"
    , "      \"lineage\": {"
    , "        \"bank_records\": ["
    , "          {"
    , "            \"amount\": \"-250000.00\","
    , "            \"counterparty\": \"Acme Robotics Inc\","
    , "            \"currency\": \"USD\","
    , "            \"date\": \"2026-03-10\","
    , "            \"memo\": \"Series A wire\","
    , "            \"record_id\": \"BNK-0001\","
    , "            \"row_number\": 2,"
    , "            \"source_file\": \"bank_actuals.csv\","
    , "            \"wire_ref\": \"WIRE-2026-001\""
    , "          }"
    , "        ],"
    , "        \"ledger_records\": ["
    , "          {"
    , "            \"amount\": \"-250000.00\","
    , "            \"currency\": \"USD\","
    , "            \"date\": \"2026-03-10\","
    , "            \"entity\": \"Acme Robotics Inc\","
    , "            \"entry_type\": \"Investment\","
    , "            \"fund_id\": \"FUND-I\","
    , "            \"record_id\": \"LDG-0001\","
    , "            \"row_number\": 2,"
    , "            \"source_file\": \"portfolio_ledger.csv\","
    , "            \"wire_ref\": \"WIRE-2026-001\""
    , "          }"
    , "        ]"
    , "      },"
    , "      \"rule_applied\": \"pass_1_exact_ref\""
    , "    }"
    , "  ],"
    , "  \"summary\": {"
    , "    \"by_currency\": {"
    , "      \"USD\": {"
    , "        \"bank_total\": {"
    , "          \"amount\": \"-250000.00\","
    , "          \"bank_record_ids\": ["
    , "            \"BNK-0001\""
    , "          ],"
    , "          \"ledger_record_ids\": []"
    , "        },"
    , "        \"discrepancy_bank_total\": {"
    , "          \"amount\": \"0.00\","
    , "          \"bank_record_ids\": [],"
    , "          \"ledger_record_ids\": []"
    , "        },"
    , "        \"discrepancy_ledger_total\": {"
    , "          \"amount\": \"0.00\","
    , "          \"bank_record_ids\": [],"
    , "          \"ledger_record_ids\": []"
    , "        },"
    , "        \"ledger_total\": {"
    , "          \"amount\": \"-250000.00\","
    , "          \"bank_record_ids\": [],"
    , "          \"ledger_record_ids\": ["
    , "            \"LDG-0001\""
    , "          ]"
    , "        },"
    , "        \"matched_total\": {"
    , "          \"amount\": \"-250000.00\","
    , "          \"bank_record_ids\": ["
    , "            \"BNK-0001\""
    , "          ],"
    , "          \"ledger_record_ids\": ["
    , "            \"LDG-0001\""
    , "          ]"
    , "        },"
    , "        \"net_variance\": {"
    , "          \"amount\": \"0.00\","
    , "          \"bank_record_ids\": ["
    , "            \"BNK-0001\""
    , "          ],"
    , "          \"ledger_record_ids\": ["
    , "            \"LDG-0001\""
    , "          ]"
    , "        },"
    , "        \"netted_reversal_bank_total\": {"
    , "          \"amount\": \"0.00\","
    , "          \"bank_record_ids\": [],"
    , "          \"ledger_record_ids\": []"
    , "        },"
    , "        \"netted_reversal_ledger_total\": {"
    , "          \"amount\": \"0.00\","
    , "          \"bank_record_ids\": [],"
    , "          \"ledger_record_ids\": []"
    , "        }"
    , "      }"
    , "    },"
    , "    \"counts_by_classification\": {"
    , "      \"AmbiguousMatch\": 0,"
    , "      \"AmountMismatch\": 0,"
    , "      \"CurrencyMismatch\": 0,"
    , "      \"DateOutOfWindow\": 0,"
    , "      \"ExactMatch\": 1,"
    , "      \"MatchedByFallback\": 0,"
    , "      \"MatchedWithDateDrift\": 0,"
    , "      \"MissingInBank\": 0,"
    , "      \"MissingInLedger\": 0,"
    , "      \"NettedReversal\": 0"
    , "    },"
    , "    \"discrepancy_item_count\": 0,"
    , "    \"reconciled_item_count\": 1,"
    , "    \"status\": \"RECONCILED\","
    , "    \"total_bank_records\": 1,"
    , "    \"total_ledger_records\": 1"
    , "  }"
    , "}"
    ]

expectedCompactJson :: ByteString
expectedCompactJson =
  mconcat
    [ "{\"metadata\":{\"config\":{\"date_window_days\":3},\"inputs\":{\"bank_actuals\":{\"file_name\":\"bank_actuals.csv\",\"record_count\":1,\"sha256\":\"5a632549d023a1db33e93a3bd0b8f547a02f4bbf9b7401aea8378523017aa624\"},\"portfolio_ledger\":{\"file_name\":\"portfolio_ledger.csv\",\"record_count\":1,\"sha256\":\"4ac37d8aaa053d757da4d156dac18acd172bda2531696e4434cf2d3f648503e2\"}},\"schema_version\":\"1.0.0\",\"tool\":\"stuno\",\"tool_version\":\"0.1.0.0\"},"
    , "\"reconciliation_items\":[{\"classification\":\"ExactMatch\",\"details\":{\"amount_delta\":null,\"currency\":\"USD\",\"date_drift_days\":0,\"reason\":\"Matched on wire_ref, currency, exact amount, and exact date\",\"side\":null,\"sign_inverted\":null},\"lineage\":{\"bank_records\":[{\"amount\":\"-250000.00\",\"counterparty\":\"Acme Robotics Inc\",\"currency\":\"USD\",\"date\":\"2026-03-10\",\"memo\":\"Series A wire\",\"record_id\":\"BNK-0001\",\"row_number\":2,\"source_file\":\"bank_actuals.csv\",\"wire_ref\":\"WIRE-2026-001\"}],\"ledger_records\":[{\"amount\":\"-250000.00\",\"currency\":\"USD\",\"date\":\"2026-03-10\",\"entity\":\"Acme Robotics Inc\",\"entry_type\":\"Investment\",\"fund_id\":\"FUND-I\",\"record_id\":\"LDG-0001\",\"row_number\":2,\"source_file\":\"portfolio_ledger.csv\",\"wire_ref\":\"WIRE-2026-001\"}]},\"rule_applied\":\"pass_1_exact_ref\"}],"
    , "\"summary\":{\"by_currency\":{\"USD\":{\"bank_total\":{\"amount\":\"-250000.00\",\"bank_record_ids\":[\"BNK-0001\"],\"ledger_record_ids\":[]},\"discrepancy_bank_total\":{\"amount\":\"0.00\",\"bank_record_ids\":[],\"ledger_record_ids\":[]},\"discrepancy_ledger_total\":{\"amount\":\"0.00\",\"bank_record_ids\":[],\"ledger_record_ids\":[]},\"ledger_total\":{\"amount\":\"-250000.00\",\"bank_record_ids\":[],\"ledger_record_ids\":[\"LDG-0001\"]},\"matched_total\":{\"amount\":\"-250000.00\",\"bank_record_ids\":[\"BNK-0001\"],\"ledger_record_ids\":[\"LDG-0001\"]},\"net_variance\":{\"amount\":\"0.00\",\"bank_record_ids\":[\"BNK-0001\"],\"ledger_record_ids\":[\"LDG-0001\"]},\"netted_reversal_bank_total\":{\"amount\":\"0.00\",\"bank_record_ids\":[],\"ledger_record_ids\":[]},\"netted_reversal_ledger_total\":{\"amount\":\"0.00\",\"bank_record_ids\":[],\"ledger_record_ids\":[]}}},\"counts_by_classification\":{\"AmbiguousMatch\":0,\"AmountMismatch\":0,\"CurrencyMismatch\":0,\"DateOutOfWindow\":0,\"ExactMatch\":1,\"MatchedByFallback\":0,\"MatchedWithDateDrift\":0,\"MissingInBank\":0,\"MissingInLedger\":0,\"NettedReversal\":0},\"discrepancy_item_count\":0,\"reconciled_item_count\":1,\"status\":\"RECONCILED\",\"total_bank_records\":1,\"total_ledger_records\":1}}"
    ]
