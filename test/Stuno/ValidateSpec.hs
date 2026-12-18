module Stuno.ValidateSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Time.Calendar (fromGregorian)
import Stuno.Domain.Money (Currency (..), parseNonZeroMoney)
import Stuno.Domain.Types
  ( BankActual (..)
  , BankTxId
  , CsvField (..)
  , EntryType (..)
  , FundId
  , LedgerEntry (..)
  , LedgerEntryId
  , RowNumber
  , SourceFile
  , WireRef
  , bankCurrency
  , headerRowNumber
  , ledgerCurrency
  , mkBankTxId
  , mkFundId
  , mkLedgerEntryId
  , mkRowNumber
  , mkSourceFile
  , mkWireRef
  )
import Stuno.Report
  ( ValidationReportStatus (..)
  , buildValidationReport
  , encodeValidationReport
  , validationReportErrorCount
  , validationReportErrors
  , validationReportStatus
  )
import Stuno.Validate
  ( CsvInput (..)
  , FieldErrorCode (..)
  , FieldErrorInfo (..)
  , FileErrorCode (..)
  , FileErrorInfo (..)
  , RawInputs (..)
  , ValidatedInputs (..)
  , ValidationError (..)
  , ValidationErrorCode (..)
  , ValidationErrorDetail (..)
  , validateInputs
  , validationErrorCode
  , validationErrorField
  , validationErrorMessage
  , validationErrorRawValue
  , validationErrorRowNumber
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.QuickCheck (forAll, property, shuffle)

spec :: Spec
spec = do
  describe "Valid CSV ingestion" $ do
    it "decodes both CSV schemas by header name, ignores extra columns, trims fields, handles optional blanks, and decouples sign from EntryType" $ do
      let bankCsv :: ByteString
          bankCsv =
            BS8.unlines
              [ "extra_bank_col,memo,counterparty,wire_ref,currency,amount,value_date,bank_tx_id"
              , "ignored-1,  Series A wire  ,  Acme Robotics Inc  ,  WIRE-2026-001  , usd , -250000.00 , 2026-03-10 ,  BNK-0001  "
              , "ignored-2,   ,  LP Investor One  ,   , jpy , 500000 , 2026-03-11 , BNK-0002"
              ]
          ledgerCsv :: ByteString
          ledgerCsv =
            BS8.unlines
              [ "entry_type,entity,fund_id,wire_ref,currency,amount,effective_date,ledger_entry_id,extra_ledger_col"
              , "  expense , Acme Robotics Inc ,  FUND-I  , WIRE-2026-001 , USD , 250000 , 2026-03-10 , LDG-0001 , ignored-a"
              , "CapitalCall, LP Investor One , FUND-II ,   , JPY , -500000 , 2026-03-11 , LDG-0002 , ignored-b"
              ]
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      tx1 <- expectBankTxId "BNK-0001"
      tx2 <- expectBankTxId "BNK-0002"
      ldg1 <- expectLedgerEntryId "LDG-0001"
      ldg2 <- expectLedgerEntryId "LDG-0002"
      fund1 <- expectFundId "FUND-I"
      fund2 <- expectFundId "FUND-II"
      wire1 <- expectWireRef "WIRE-2026-001"
      row2 <- expectRowNumber 2
      row3 <- expectRowNumber 3
      expectedBankAmt1 <- expectRight (parseNonZeroMoney USD "-250000.00")
      expectedBankAmt2 <- expectRight (parseNonZeroMoney JPY "500000")
      expectedLedgerAmt1 <- expectRight (parseNonZeroMoney USD "250000.00")
      expectedLedgerAmt2 <- expectRight (parseNonZeroMoney JPY "-500000")
      let result = runValidation bankFile bankCsv ledgerFile ledgerCsv
      case result of
        Left errs -> expectationFailure ("expected valid inputs, got errors: " <> show errs)
        Right validated -> do
          validatedBankActuals validated
            `shouldBe` [ BankActual
                           { bankTxId = tx1
                           , bankValueDate = fromGregorian 2026 3 10
                           , bankAmount = expectedBankAmt1
                           , bankWireRef = Just wire1
                           , bankCounterparty = "Acme Robotics Inc"
                           , bankMemo = Just "Series A wire"
                           , bankRowNumber = row2
                           , bankSourceFile = bankFile
                           }
                       , BankActual
                           { bankTxId = tx2
                           , bankValueDate = fromGregorian 2026 3 11
                           , bankAmount = expectedBankAmt2
                           , bankWireRef = Nothing
                           , bankCounterparty = "LP Investor One"
                           , bankMemo = Nothing
                           , bankRowNumber = row3
                           , bankSourceFile = bankFile
                           }
                       ]
          map bankCurrency (validatedBankActuals validated) `shouldBe` [USD, JPY]
          validatedLedgerEntries validated
            `shouldBe` [ LedgerEntry
                           { ledgerEntryId = ldg1
                           , ledgerEffectiveDate = fromGregorian 2026 3 10
                           , ledgerAmount = expectedLedgerAmt1
                           , ledgerWireRef = Just wire1
                           , ledgerFundId = fund1
                           , ledgerEntity = "Acme Robotics Inc"
                           , ledgerEntryType = Expense
                           , ledgerRowNumber = row2
                           , ledgerSourceFile = ledgerFile
                           }
                       , LedgerEntry
                           { ledgerEntryId = ldg2
                           , ledgerEffectiveDate = fromGregorian 2026 3 11
                           , ledgerAmount = expectedLedgerAmt2
                           , ledgerWireRef = Nothing
                           , ledgerFundId = fund2
                           , ledgerEntity = "LP Investor One"
                           , ledgerEntryType = CapitalCall
                           , ledgerRowNumber = row3
                           , ledgerSourceFile = ledgerFile
                           }
                       ]
          map ledgerCurrency (validatedLedgerEntries validated) `shouldBe` [USD, JPY]

    it "treats header-only CSV files with or without trailing newline as valid empty record sets" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let bankWithNewline = "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo\n"
          ledgerWithNewline = "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type\n"
          bankNoNewline = "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
          ledgerNoNewline = "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type"
      runValidation bankFile bankWithNewline ledgerFile ledgerWithNewline
        `shouldBe` Right (ValidatedInputs [] [])
      runValidation bankFile bankNoNewline ledgerFile ledgerNoNewline
        `shouldBe` Right (ValidatedInputs [] [])

  describe "Structural CSV validation" $ do
    it "accumulates EmptyFile and MissingRequiredHeader errors across both files including without trailing newline" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let emptyBank = ""
          missingHeadersLedger = "ledger_entry_id,effective_date,amount,currency,wire_ref,entity"
      case runValidation bankFile emptyBank ledgerFile missingHeadersLedger of
        Right _ -> expectationFailure "expected structural validation errors"
        Left errs ->
          map errorSummary (NE.toList errs)
            `shouldBe` [ (bankFile, Nothing, Nothing, FileErrorCode EmptyFile)
                       , (ledgerFile, Just headerRowNumber, Just FundIdField, MissingRequiredHeader)
                       , (ledgerFile, Just headerRowNumber, Just EntryTypeField, MissingRequiredHeader)
                       ]

    it "rejects unclosed quotes with CsvParseError" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let malformedBank =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "\"BNK-0001,2026-03-10,-100.00,USD,WIRE-1,Acme,unclosed quote"
              ]
          validLedger = "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type\n"
      case runValidation bankFile malformedBank ledgerFile validLedger of
        Right _ -> expectationFailure "expected CsvParseError"
        Left errs ->
          map errorSummary (NE.toList errs)
            `shouldBe` [(bankFile, Nothing, Nothing, FileErrorCode CsvParseError)]

    it "rejects truncated and oversized rows with CsvParseError instead of silently succeeding or shifting columns" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let validLedger = "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type\n"
          truncatedOptionalCol =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,-100.00,USD,WIRE-1,Acme"
              ]
          truncatedRequiredCols =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,-100.00"
              ]
          oversizedRow =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,-100.00,USD,WIRE-1,Acme, Inc.,Series A wire"
              ]
      mapM_
        ( \badBank ->
            case runValidation bankFile badBank ledgerFile validLedger of
              Right _ -> expectationFailure ("expected CsvParseError for: " <> show badBank)
              Left errs ->
                map errorSummary (NE.toList errs)
                  `shouldBe` [(bankFile, Nothing, Nothing, FileErrorCode CsvParseError)]
        )
        [truncatedOptionalCol, truncatedRequiredCols, oversizedRow]

    it "rejects invalid UTF-8 bytes in headers or data rows with CsvParseError" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let invalidUtf8Header = "bank_tx_id,value_date,amount,currency,wire_ref,counterparty," <> BS.pack [0xFF, 0xFE] <> "\n"
          invalidUtf8Row =
            "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo\n"
              <> "BNK-0001,2026-03-10,-100.00,USD,WIRE-1,"
              <> BS.pack [0x80, 0xFF]
              <> ",memo\n"
          validLedger = "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type\n"
      mapM_
        ( \badBank ->
            case runValidation bankFile badBank ledgerFile validLedger of
              Right _ -> expectationFailure "expected CsvParseError for invalid UTF-8"
              Left errs ->
                map errorSummary (NE.toList errs)
                  `shouldBe` [(bankFile, Nothing, Nothing, FileErrorCode CsvParseError)]
        )
        [invalidUtf8Header, invalidUtf8Row]

  describe "Applicative field error accumulation" $ do
    it "accumulates all field errors across multiple rows and both files without short-circuiting" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      row2 <- expectRowNumber 2
      row3 <- expectRowNumber 3
      row4 <- expectRowNumber 4
      row5 <- expectRowNumber 5
      let bankCsv =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , ",2026-02-29,100.005,USD,W1,   ,"
              , "BNK-0002,2024-02-29,0.00,USD,W2,Acme,leap day valid date"
              , "BNK-0003,2026-03-10,1e5,BTC,W3,Acme,"
              , "BNK-0004,2026-03-10,100.5,JPY,W4,Acme,"
              ]
          ledgerCsv =
            BS8.unlines
              [ "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type"
              , "LDG-0001,2026-13-01,-0.00,EUR,W1, , ,Dividend"
              , "LDG-0002,03/10/2026,abc,USD,W2,FUND-I,Acme,Investment"
              ]
      case runValidation bankFile bankCsv ledgerFile ledgerCsv of
        Right _ -> expectationFailure "expected accumulated field errors"
        Left errs ->
          map errorSummary (NE.toList errs)
            `shouldBe` [ (bankFile, Just row2, Just BankTxIdField, FieldErrorCode EmptyRequiredField)
                       , (bankFile, Just row2, Just ValueDateField, FieldErrorCode InvalidDate)
                       , (bankFile, Just row2, Just AmountField, FieldErrorCode ExcessDecimalPrecision)
                       , (bankFile, Just row2, Just CounterpartyField, FieldErrorCode EmptyRequiredField)
                       , (bankFile, Just row3, Just AmountField, FieldErrorCode ZeroAmount)
                       , (bankFile, Just row4, Just CurrencyField, FieldErrorCode InvalidCurrency)
                       , (bankFile, Just row4, Just AmountField, FieldErrorCode InvalidAmountFormat)
                       , (bankFile, Just row5, Just AmountField, FieldErrorCode ExcessDecimalPrecision)
                       , (ledgerFile, Just row2, Just EffectiveDateField, FieldErrorCode InvalidDate)
                       , (ledgerFile, Just row2, Just AmountField, FieldErrorCode ZeroAmount)
                       , (ledgerFile, Just row2, Just FundIdField, FieldErrorCode EmptyRequiredField)
                       , (ledgerFile, Just row2, Just EntityField, FieldErrorCode EmptyRequiredField)
                       , (ledgerFile, Just row2, Just EntryTypeField, FieldErrorCode InvalidEntryType)
                       , (ledgerFile, Just row3, Just EffectiveDateField, FieldErrorCode InvalidDate)
                       , (ledgerFile, Just row3, Just AmountField, FieldErrorCode InvalidAmountFormat)
                       ]

  describe "Primary record ID uniqueness and duplicate wire_ref handling" $ do
    it "reports DuplicateRecordId with offending ID and all 1-based row numbers while accumulating other field errors" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      row4 <- expectRowNumber 4
      row5 <- expectRowNumber 5
      row7 <- expectRowNumber 7
      let bankCsv =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,-100.00,USD,WIRE-1,Acme,first"
              , "BNK-0002,2026-03-10,-200.00,USD,WIRE-2,Beta,unique"
              , "  BNK-0001  ,2026-03-11,-100.00,USD,WIRE-1,Acme,second"
              , "BNK-0001,2026-03-12,100.005,USD,WIRE-1,Acme,third with bad amount"
              ]
          ledgerCsv =
            BS8.unlines
              [ "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type"
              , "LDG-0001,2026-03-10,-100.00,USD,WIRE-1,FUND-I,Acme,Investment"
              , "LDG-0010,2026-03-10,-200.00,USD,WIRE-2,FUND-I,Beta,Investment"
              , "LDG-0003,2026-03-11,-300.00,USD,WIRE-3,FUND-I,Gamma,Expense"
              , "LDG-0004,2026-03-11,-400.00,USD,WIRE-4,FUND-I,Delta,Expense"
              , "LDG-0005,2026-03-11,-500.00,USD,WIRE-5,FUND-I,Epsilon,Expense"
              , "LDG-0010,2026-03-12,-200.00,USD,WIRE-2,FUND-I,Beta,Investment"
              ]
      case runValidation bankFile bankCsv ledgerFile ledgerCsv of
        Right _ -> expectationFailure "expected DuplicateRecordId and ExcessDecimalPrecision errors"
        Left errs -> do
          let errList = NE.toList errs
          map errorSummary errList
            `shouldBe` [ (bankFile, Just row5, Just AmountField, FieldErrorCode ExcessDecimalPrecision)
                       , (bankFile, Just row4, Just BankTxIdField, FieldErrorCode DuplicateRecordId)
                       , (ledgerFile, Just row7, Just LedgerEntryIdField, FieldErrorCode DuplicateRecordId)
                       ]
          let dupErrors = filter ((== FieldErrorCode DuplicateRecordId) . validationErrorCode) errList
          map (\e -> (validationErrorRawValue e, validationErrorMessage e)) dupErrors
            `shouldBe` [ (Just "BNK-0001", "Duplicate bank_tx_id 'BNK-0001' found on rows 2, 4, 5")
                       , (Just "LDG-0010", "Duplicate ledger_entry_id 'LDG-0010' found on rows 3, 7")
                       ]

    it "allows duplicate wire_ref values within the same file" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let bankCsv =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,-100.00,USD,WIRE-DUP,Acme,wire 1"
              , "BNK-0002,2026-03-10,-100.00,USD,WIRE-DUP,Acme,wire 2"
              ]
          ledgerCsv =
            BS8.unlines
              [ "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type"
              , "LDG-0001,2026-03-10,-100.00,USD,WIRE-DUP,FUND-I,Acme,Investment"
              , "LDG-0002,2026-03-10,-100.00,USD,WIRE-DUP,FUND-I,Acme,Investment"
              ]
      case runValidation bankFile bankCsv ledgerFile ledgerCsv of
        Left errs -> expectationFailure ("duplicate wire_ref should be allowed, got: " <> show errs)
        Right validated -> do
          length (validatedBankActuals validated) `shouldBe` 2
          length (validatedLedgerEntries validated) `shouldBe` 2

  describe "Validation error JSON report" $ do
    it "serializes VALIDATION_FAILED JSON with lexicographically sorted keys and canonically sorted errors" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      row4 <- expectRowNumber 4
      row7 <- expectRowNumber 7
      let ledgerDupError =
            ValidationError
              { validationErrorSourceFile = ledgerFile
              , validationErrorDetail =
                  FieldValidationError
                    FieldErrorInfo
                      { fieldErrorRowNumber = row7
                      , fieldErrorField = LedgerEntryIdField
                      , fieldErrorCode = DuplicateRecordId
                      , fieldErrorMessage = "Duplicate ledger_entry_id 'LDG-0010' found on rows 3, 7"
                      , fieldErrorRawValue = "LDG-0010"
                      }
              }
          bankPrecisionError =
            ValidationError
              { validationErrorSourceFile = bankFile
              , validationErrorDetail =
                  FieldValidationError
                    FieldErrorInfo
                      { fieldErrorRowNumber = row4
                      , fieldErrorField = AmountField
                      , fieldErrorCode = ExcessDecimalPrecision
                      , fieldErrorMessage = "Amount '100.005' exceeds 2 decimal places allowed for USD"
                      , fieldErrorRawValue = "100.005"
                      }
              }
          report = buildValidationReport (ledgerDupError :| [bankPrecisionError])
      validationReportStatus report `shouldBe` ValidationFailed
      validationReportErrorCount report `shouldBe` 2
      encodeValidationReport report `shouldBe` BL.fromStrict expectedSpecValidationJson

    it "sorts errors canonically by (source_file, row_number, field, error_code) and encodes nullable fields" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      row2 <- expectRowNumber 2
      let e1 =
            ValidationError
              { validationErrorSourceFile = bankFile
              , validationErrorDetail =
                  FieldValidationError
                    FieldErrorInfo
                      { fieldErrorRowNumber = row2
                      , fieldErrorField = ValueDateField
                      , fieldErrorCode = InvalidDate
                      , fieldErrorMessage = "Invalid ISO-8601 date 'bad' (expected YYYY-MM-DD)"
                      , fieldErrorRawValue = "bad"
                      }
              }
          e2 =
            ValidationError
              { validationErrorSourceFile = bankFile
              , validationErrorDetail =
                  FieldValidationError
                    FieldErrorInfo
                      { fieldErrorRowNumber = row2
                      , fieldErrorField = AmountField
                      , fieldErrorCode = ZeroAmount
                      , fieldErrorMessage = "Amount '0.00' must be non-zero"
                      , fieldErrorRawValue = "0.00"
                      }
              }
          e3 =
            ValidationError
              { validationErrorSourceFile = bankFile
              , validationErrorDetail =
                  FieldValidationError
                    FieldErrorInfo
                      { fieldErrorRowNumber = row2
                      , fieldErrorField = AmountField
                      , fieldErrorCode = ExcessDecimalPrecision
                      , fieldErrorMessage = "Amount '1.005' exceeds 2 decimal places allowed for USD"
                      , fieldErrorRawValue = "1.005"
                      }
              }
          e4 =
            ValidationError
              { validationErrorSourceFile = bankFile
              , validationErrorDetail =
                  FileValidationError
                    FileErrorInfo
                      { fileErrorCode = EmptyFile
                      , fileErrorMessage = "Input CSV file is empty (0 bytes)"
                      }
              }
          report = buildValidationReport (e1 :| [e2, e3, e4])
      NE.toList (validationReportErrors report) `shouldBe` [e4, e3, e2, e1]
      validationReportErrorCount report `shouldBe` 4
      encodeValidationReport report
        `shouldBe` BL.fromStrict
          ( BS8.intercalate
              "\n"
              [ "{"
              , "  \"error_count\": 4,"
              , "  \"errors\": ["
              , "    {"
              , "      \"code\": \"EmptyFile\","
              , "      \"field\": null,"
              , "      \"message\": \"Input CSV file is empty (0 bytes)\","
              , "      \"raw_value\": null,"
              , "      \"row_number\": null,"
              , "      \"source_file\": \"bank_actuals.csv\""
              , "    },"
              , "    {"
              , "      \"code\": \"ExcessDecimalPrecision\","
              , "      \"field\": \"amount\","
              , "      \"message\": \"Amount '1.005' exceeds 2 decimal places allowed for USD\","
              , "      \"raw_value\": \"1.005\","
              , "      \"row_number\": 2,"
              , "      \"source_file\": \"bank_actuals.csv\""
              , "    },"
              , "    {"
              , "      \"code\": \"ZeroAmount\","
              , "      \"field\": \"amount\","
              , "      \"message\": \"Amount '0.00' must be non-zero\","
              , "      \"raw_value\": \"0.00\","
              , "      \"row_number\": 2,"
              , "      \"source_file\": \"bank_actuals.csv\""
              , "    },"
              , "    {"
              , "      \"code\": \"InvalidDate\","
              , "      \"field\": \"value_date\","
              , "      \"message\": \"Invalid ISO-8601 date 'bad' (expected YYYY-MM-DD)\","
              , "      \"raw_value\": \"bad\","
              , "      \"row_number\": 2,"
              , "      \"source_file\": \"bank_actuals.csv\""
              , "    }"
              , "  ],"
              , "  \"schema_version\": \"1.0.0\","
              , "  \"status\": \"VALIDATION_FAILED\","
              , "  \"tool\": \"stuno\","
              , "  \"tool_version\": \"0.1.0.0\""
              , "}"
              ]
          )

    it "is permutation-invariant across any ordering of validation errors" $
      case (,,,)
        <$> mkSourceFile "bank_actuals.csv"
        <*> mkSourceFile "portfolio_ledger.csv"
        <*> mkRowNumber 2
        <*> mkRowNumber 4 of
        Nothing -> property False
        Just (bankFile, ledgerFile, row2, row4) ->
          let sampleErrors =
                [ ValidationError bankFile (FileValidationError (FileErrorInfo EmptyFile "empty"))
                , ValidationError bankFile (FieldValidationError (FieldErrorInfo row2 ValueDateField InvalidDate "bad date" "bad"))
                , ValidationError bankFile (FieldValidationError (FieldErrorInfo row2 AmountField ZeroAmount "zero" "0.00"))
                , ValidationError bankFile (FieldValidationError (FieldErrorInfo row2 AmountField ExcessDecimalPrecision "precision" "1.005"))
                , ValidationError ledgerFile (FieldValidationError (FieldErrorInfo row4 LedgerEntryIdField DuplicateRecordId "dup" "LDG-1"))
                ]
              baseline = encodeValidationReport (buildValidationReport (NE.fromList sampleErrors))
           in property $
                forAll (shuffle sampleErrors) $ \permuted ->
                  let report = buildValidationReport (NE.fromList permuted)
                   in encodeValidationReport report == baseline
                        && validationReportErrorCount report == length permuted

    it "handles RFC 4180 escaped quotes and Unicode whitespace trimming in raw CSVs" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      tx1 <- expectBankTxId "BNK-0001"
      let bankCsv =
            TE.encodeUtf8
              ( mconcat
                  [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo\n"
                  , "\x00A0\&BNK-0001\x2003,2026-03-10,-100.00,USD,\x00A0\x2003,\"Acme \"\"Global\"\" Inc\",\x00A0\n"
                  ]
              )
          ledgerCsv =
            "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type\n"
      case runValidation bankFile bankCsv ledgerFile ledgerCsv of
        Left errs -> expectationFailure ("expected valid Unicode/quoted CSV, got: " <> show errs)
        Right validated -> do
          map bankTxId (validatedBankActuals validated) `shouldBe` [tx1]
          map bankCounterparty (validatedBankActuals validated) `shouldBe` ["Acme \"Global\" Inc"]
          map bankWireRef (validatedBankActuals validated) `shouldBe` [Nothing]
          map bankMemo (validatedBankActuals validated) `shouldBe` [Nothing]

    it "produces the exact SPEC VALIDATION_FAILED JSON end-to-end from raw CSV inputs" $ do
      bankFile <- expectSourceFile "bank_actuals.csv"
      ledgerFile <- expectSourceFile "portfolio_ledger.csv"
      let bankCsv =
            BS8.unlines
              [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
              , "BNK-0001,2026-03-10,-100.00,USD,W1,Acme,row 2"
              , "BNK-0002,2026-03-10,-200.00,USD,W2,Beta,row 3"
              , "BNK-0003,2026-03-10,100.005,USD,W3,Gamma,row 4"
              ]
          ledgerCsv =
            BS8.unlines
              [ "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type"
              , "LDG-0001,2026-03-10,-100.00,USD,W1,FUND-I,Acme,Investment"
              , "LDG-0010,2026-03-10,-200.00,USD,W2,FUND-I,Beta,Investment"
              , "LDG-0003,2026-03-10,-300.00,USD,W3,FUND-I,Gamma,Expense"
              , "LDG-0004,2026-03-10,-400.00,USD,W4,FUND-I,Delta,Expense"
              , "LDG-0005,2026-03-10,-500.00,USD,W5,FUND-I,Epsilon,Expense"
              , "LDG-0010,2026-03-11,-200.00,USD,W2,FUND-I,Beta,Investment"
              ]
      case runValidation bankFile bankCsv ledgerFile ledgerCsv of
        Right _ -> expectationFailure "expected validation failure"
        Left errs ->
          encodeValidationReport (buildValidationReport errs)
            `shouldBe` BL.fromStrict expectedSpecValidationJson

expectedSpecValidationJson :: ByteString
expectedSpecValidationJson =
  BS8.intercalate
    "\n"
    [ "{"
    , "  \"error_count\": 2,"
    , "  \"errors\": ["
    , "    {"
    , "      \"code\": \"ExcessDecimalPrecision\","
    , "      \"field\": \"amount\","
    , "      \"message\": \"Amount '100.005' exceeds 2 decimal places allowed for USD\","
    , "      \"raw_value\": \"100.005\","
    , "      \"row_number\": 4,"
    , "      \"source_file\": \"bank_actuals.csv\""
    , "    },"
    , "    {"
    , "      \"code\": \"DuplicateRecordId\","
    , "      \"field\": \"ledger_entry_id\","
    , "      \"message\": \"Duplicate ledger_entry_id 'LDG-0010' found on rows 3, 7\","
    , "      \"raw_value\": \"LDG-0010\","
    , "      \"row_number\": 7,"
    , "      \"source_file\": \"portfolio_ledger.csv\""
    , "    }"
    , "  ],"
    , "  \"schema_version\": \"1.0.0\","
    , "  \"status\": \"VALIDATION_FAILED\","
    , "  \"tool\": \"stuno\","
    , "  \"tool_version\": \"0.1.0.0\""
    , "}"
    ]

runValidation
  :: SourceFile
  -> ByteString
  -> SourceFile
  -> ByteString
  -> Either (NonEmpty ValidationError) ValidatedInputs
runValidation bankFile bankBytes ledgerFile ledgerBytes =
  validateInputs
    RawInputs
      { rawBankInput = CsvInput bankFile bankBytes
      , rawLedgerInput = CsvInput ledgerFile ledgerBytes
      }

errorSummary :: ValidationError -> (SourceFile, Maybe RowNumber, Maybe CsvField, ValidationErrorCode)
errorSummary err =
  ( validationErrorSourceFile err
  , validationErrorRowNumber err
  , validationErrorField err
  , validationErrorCode err
  )

expectRight :: Show e => Either e a -> IO a
expectRight (Right a) = pure a
expectRight (Left err) = do
  expectationFailure ("unexpected Left: " <> show err)
  fail (show err)

expectJust :: String -> Maybe a -> IO a
expectJust _ (Just a) = pure a
expectJust label Nothing = do
  expectationFailure ("unexpected Nothing for " <> label)
  fail label

expectSourceFile :: Text -> IO SourceFile
expectSourceFile = expectJust "SourceFile" . mkSourceFile

expectBankTxId :: Text -> IO BankTxId
expectBankTxId = expectJust "BankTxId" . mkBankTxId

expectLedgerEntryId :: Text -> IO LedgerEntryId
expectLedgerEntryId = expectJust "LedgerEntryId" . mkLedgerEntryId

expectFundId :: Text -> IO FundId
expectFundId = expectJust "FundId" . mkFundId

expectWireRef :: Text -> IO WireRef
expectWireRef = expectJust "WireRef" . mkWireRef

expectRowNumber :: Int -> IO RowNumber
expectRowNumber = expectJust "RowNumber" . mkRowNumber
