module Stuno.Report
  ( JsonFormat (..)
  , ValidationReport
  , ValidationReportStatus (..)
  , buildValidationReport
  , validationReportErrors
  , validationReportErrorCount
  , validationReportStatus
  , validationReportSchemaVersion
  , validationReportTool
  , validationReportToolVersion
  , encodeValidationReport
  , encodeValidationReportWith
  , formatValidationReportStatus
  , ReconciliationStatus (..)
  , formatReconciliationStatus
  , Sha256Hex
  , unSha256Hex
  , computeSha256Hex
  , InputFileMetadata (..)
  , ReportInputsMetadata (..)
  , ReportMetadata (..)
  , LineageTotal (..)
  , CurrencySummary (..)
  , ReconciliationSummary (..)
  , ReconciliationReport (..)
  , buildReconciliationReport
  , encodeReconciliationReport
  , schemaVersion
  , toolName
  , toolVersion
  ) where

import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.ByteString.Lazy (ByteString)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Calendar (showGregorian)
import Stuno.Domain.Money (Currency, Money, formatCurrency, formatMoney)
import Stuno.Domain.Types
  ( BankActual (..)
  , LedgerEntry (..)
  , RowNumber
  , bankCurrency
  , formatCsvField
  , formatEntryType
  , ledgerCurrency
  , sourceFileBasename
  , unBankTxId
  , unFundId
  , unLedgerEntryId
  , unRowNumber
  , unWireRef
  )
import Stuno.Reconcile
  ( ExactMatchRecord (..)
  , MissingInBankRecord (..)
  , MissingInLedgerRecord (..)
  , ReconcileConfig (..)
  , ReconciliationItem (..)
  , formatClassification
  , formatRuleApplied
  , itemBankRecords
  , itemClassification
  , itemLedgerRecords
  , itemRuleApplied
  )
import Stuno.Report.Json (JsonFormat (..), encodeDeterministicJson)
import Stuno.Report.Summary
  ( CurrencySummary (..)
  , InputFileMetadata (..)
  , LineageTotal (..)
  , ReconciliationReport (..)
  , ReconciliationStatus (..)
  , ReconciliationSummary (..)
  , ReportInputsMetadata (..)
  , ReportMetadata (..)
  , Sha256Hex
  , buildReconciliationReport
  , computeSha256Hex
  , formatReconciliationStatus
  , schemaVersion
  , toolName
  , toolVersion
  , unSha256Hex
  )
import Stuno.Validate
  ( ValidationError (..)
  , formatErrorCode
  , validationErrorCode
  , validationErrorField
  , validationErrorMessage
  , validationErrorRawValue
  , validationErrorRowNumber
  )

data ValidationReportStatus
  = ValidationFailed
  deriving stock (Eq, Show)

formatValidationReportStatus :: ValidationReportStatus -> Text
formatValidationReportStatus ValidationFailed = "VALIDATION_FAILED"

data ValidationReport = ValidationReport
  { validationReportErrors :: NonEmpty ValidationError
  , validationReportSchemaVersion :: Text
  , validationReportStatus :: ValidationReportStatus
  , validationReportTool :: Text
  , validationReportToolVersion :: Text
  }
  deriving stock (Eq, Show)

validationReportErrorCount :: ValidationReport -> Int
validationReportErrorCount = NE.length . validationReportErrors

buildValidationReport :: NonEmpty ValidationError -> ValidationReport
buildValidationReport errs =
  ValidationReport
    { validationReportErrors = NE.sortWith canonicalErrorKey errs
    , validationReportSchemaVersion = schemaVersion
    , validationReportStatus = ValidationFailed
    , validationReportTool = toolName
    , validationReportToolVersion = toolVersion
    }

canonicalErrorKey
  :: ValidationError
  -> (Text, Maybe RowNumber, Maybe Text, Text, Text, Maybe Text)
canonicalErrorKey err =
  ( sourceFileBasename (validationErrorSourceFile err)
  , validationErrorRowNumber err
  , fmap formatCsvField (validationErrorField err)
  , formatErrorCode (validationErrorCode err)
  , validationErrorMessage err
  , validationErrorRawValue err
  )

encodeValidationError :: ValidationError -> Value
encodeValidationError err =
  object
    [ "code" .= formatErrorCode (validationErrorCode err)
    , "field" .= fmap formatCsvField (validationErrorField err)
    , "message" .= validationErrorMessage err
    , "raw_value" .= validationErrorRawValue err
    , "row_number" .= fmap unRowNumber (validationErrorRowNumber err)
    , "source_file" .= sourceFileBasename (validationErrorSourceFile err)
    ]

instance ToJSON ValidationReport where
  toJSON report =
    object
      [ "error_count" .= validationReportErrorCount report
      , "errors" .= map encodeValidationError (NE.toList (validationReportErrors report))
      , "schema_version" .= validationReportSchemaVersion report
      , "status" .= formatValidationReportStatus (validationReportStatus report)
      , "tool" .= validationReportTool report
      , "tool_version" .= validationReportToolVersion report
      ]

encodeValidationReport :: ValidationReport -> ByteString
encodeValidationReport = encodeValidationReportWith PrettyJson

encodeValidationReportWith :: JsonFormat -> ValidationReport -> ByteString
encodeValidationReportWith format = encodeDeterministicJson format . toJSON

data ItemDetailsJson = ItemDetailsJson
  { detailAmountDelta :: Maybe Money
  , detailCurrency :: Maybe Currency
  , detailDateDriftDays :: Maybe Int
  , detailReason :: Text
  , detailSide :: Maybe Text
  , detailSignInverted :: Maybe Bool
  }

defaultItemDetails :: Currency -> Text -> ItemDetailsJson
defaultItemDetails currency reason =
  ItemDetailsJson
    { detailAmountDelta = Nothing
    , detailCurrency = Just currency
    , detailDateDriftDays = Nothing
    , detailReason = reason
    , detailSide = Nothing
    , detailSignInverted = Nothing
    }

encodeItemDetailsJson :: ItemDetailsJson -> Value
encodeItemDetailsJson details =
  object
    [ "amount_delta" .= fmap formatMoney (detailAmountDelta details)
    , "currency" .= fmap formatCurrency (detailCurrency details)
    , "date_drift_days" .= detailDateDriftDays details
    , "reason" .= detailReason details
    , "side" .= detailSide details
    , "sign_inverted" .= detailSignInverted details
    ]

encodeItemDetails :: ReconciliationItem -> Value
encodeItemDetails item =
  encodeItemDetailsJson $
    case item of
      ExactMatchItem rec ->
        (defaultItemDetails (bankCurrency (exactMatchBank rec)) "Matched on wire_ref, currency, exact amount, and exact date")
          { detailDateDriftDays = Just 0
          }
      MissingInLedgerItem rec ->
        defaultItemDetails (bankCurrency (missingInLedgerBank rec)) "Bank transaction has no matching ledger entry"
      MissingInBankItem rec ->
        defaultItemDetails (ledgerCurrency (missingInBankLedger rec)) "Ledger entry has no matching bank transaction"

encodeInputFileMetadata :: InputFileMetadata -> Value
encodeInputFileMetadata info =
  object
    [ "file_name" .= sourceFileBasename (inputFileName info)
    , "record_count" .= inputRecordCount info
    , "sha256" .= unSha256Hex (inputSha256 info)
    ]

encodeReportMetadata :: ReportMetadata -> Value
encodeReportMetadata metadata =
  object
    [ "config" .= object ["date_window_days" .= configDateWindowDays (reportConfig metadata)]
    , "inputs"
        .= object
          [ "bank_actuals" .= encodeInputFileMetadata (bankInputMetadata (reportInputs metadata))
          , "portfolio_ledger" .= encodeInputFileMetadata (ledgerInputMetadata (reportInputs metadata))
          ]
    , "schema_version" .= reportSchemaVersion metadata
    , "tool" .= reportTool metadata
    , "tool_version" .= reportToolVersion metadata
    ]

encodeBankRecord :: BankActual -> Value
encodeBankRecord b =
  object
    [ "amount" .= formatMoney (bankAmount b)
    , "counterparty" .= bankCounterparty b
    , "currency" .= formatCurrency (bankCurrency b)
    , "date" .= showGregorian (bankValueDate b)
    , "memo" .= bankMemo b
    , "record_id" .= unBankTxId (bankTxId b)
    , "row_number" .= unRowNumber (bankRowNumber b)
    , "source_file" .= sourceFileBasename (bankSourceFile b)
    , "wire_ref" .= fmap unWireRef (bankWireRef b)
    ]

encodeLedgerRecord :: LedgerEntry -> Value
encodeLedgerRecord l =
  object
    [ "amount" .= formatMoney (ledgerAmount l)
    , "currency" .= formatCurrency (ledgerCurrency l)
    , "date" .= showGregorian (ledgerEffectiveDate l)
    , "entity" .= ledgerEntity l
    , "entry_type" .= formatEntryType (ledgerEntryType l)
    , "fund_id" .= unFundId (ledgerFundId l)
    , "record_id" .= unLedgerEntryId (ledgerEntryId l)
    , "row_number" .= unRowNumber (ledgerRowNumber l)
    , "source_file" .= sourceFileBasename (ledgerSourceFile l)
    , "wire_ref" .= fmap unWireRef (ledgerWireRef l)
    ]

encodeReconciliationItem :: ReconciliationItem -> Value
encodeReconciliationItem item =
  object
    [ "classification" .= formatClassification (itemClassification item)
    , "details" .= encodeItemDetails item
    , "lineage"
        .= object
          [ "bank_records" .= map encodeBankRecord (sortOn bankTxId (itemBankRecords item))
          , "ledger_records" .= map encodeLedgerRecord (sortOn ledgerEntryId (itemLedgerRecords item))
          ]
    , "rule_applied" .= formatRuleApplied (itemRuleApplied item)
    ]

encodeLineageTotal :: LineageTotal -> Value
encodeLineageTotal total =
  object
    [ "amount" .= formatMoney (lineageTotalAmount total)
    , "bank_record_ids" .= map unBankTxId (lineageTotalBankIds total)
    , "ledger_record_ids" .= map unLedgerEntryId (lineageTotalLedgerIds total)
    ]

encodeCurrencySummary :: CurrencySummary -> Value
encodeCurrencySummary summary =
  object
    [ "bank_total" .= encodeLineageTotal (currencyBankTotal summary)
    , "discrepancy_bank_total" .= encodeLineageTotal (currencyDiscrepancyBankTotal summary)
    , "discrepancy_ledger_total" .= encodeLineageTotal (currencyDiscrepancyLedgerTotal summary)
    , "ledger_total" .= encodeLineageTotal (currencyLedgerTotal summary)
    , "matched_total" .= encodeLineageTotal (currencyMatchedTotal summary)
    , "net_variance" .= encodeLineageTotal (currencyNetVariance summary)
    , "netted_reversal_bank_total" .= encodeLineageTotal (currencyNettedReversalBankTotal summary)
    , "netted_reversal_ledger_total" .= encodeLineageTotal (currencyNettedReversalLedgerTotal summary)
    ]

encodeReconciliationSummary :: ReconciliationSummary -> Value
encodeReconciliationSummary summary =
  object
    [ "by_currency"
        .= object
          [ Key.fromText (formatCurrency currency) .= encodeCurrencySummary currencySummary
          | (currency, currencySummary) <- Map.toAscList (summaryByCurrency summary)
          ]
    , "counts_by_classification"
        .= object
          [ Key.fromText (formatClassification classification) .= count
          | (classification, count) <- Map.toList (summaryCountsByClassification summary)
          ]
    , "discrepancy_item_count" .= summaryDiscrepancyItemCount summary
    , "reconciled_item_count" .= summaryReconciledItemCount summary
    , "status" .= formatReconciliationStatus (summaryStatus summary)
    , "total_bank_records" .= summaryTotalBankRecords summary
    , "total_ledger_records" .= summaryTotalLedgerRecords summary
    ]

encodeReconciliationReportValue :: ReconciliationReport -> Value
encodeReconciliationReportValue report =
  object
    [ "metadata" .= encodeReportMetadata (reportMetadata report)
    , "reconciliation_items" .= map encodeReconciliationItem (reportItems report)
    , "summary" .= encodeReconciliationSummary (reportSummary report)
    ]

encodeReconciliationReport :: JsonFormat -> ReconciliationReport -> ByteString
encodeReconciliationReport format = encodeDeterministicJson format . encodeReconciliationReportValue
