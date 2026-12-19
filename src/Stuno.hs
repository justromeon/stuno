module Stuno
  ( reconcileCsvInputs
  , reconcileReadInputs
  , ReconcileConfig (..)
  , defaultReconcileConfig
  , RawInputs (..)
  , ReadInputs (..)
  , CsvInput (..)
  , ValidationError
  , fileReadError
  , JsonFormat (..)
  , ReconciliationReport (..)
  , ReconciliationSummary (..)
  , ReconciliationStatus (..)
  , ValidationReport
  , encodeReconciliationReport
  , encodeValidationReport
  , encodeValidationReportWith
  , toolName
  , toolVersion
  ) where

import Stuno.Reconcile (ReconcileConfig (..), defaultReconcileConfig, reconcile)
import Stuno.Report
  ( JsonFormat (..)
  , ReconciliationReport (..)
  , ReconciliationStatus (..)
  , ReconciliationSummary (..)
  , ValidationReport
  , buildReconciliationReport
  , buildValidationReport
  , encodeReconciliationReport
  , encodeValidationReport
  , encodeValidationReportWith
  , toolName
  , toolVersion
  )
import Stuno.Validate
  ( CsvInput (..)
  , RawInputs (..)
  , ReadInputs (..)
  , ValidatedInputs (..)
  , ValidationError
  , fileReadError
  , validateInputs
  , validateReadInputs
  )

reconcileCsvInputs
  :: ReconcileConfig
  -> RawInputs
  -> Either ValidationReport ReconciliationReport
reconcileCsvInputs config inputs =
  case validateInputs inputs of
    Left errs -> Left (buildValidationReport errs)
    Right validated -> Right (buildReport config inputs validated)

reconcileReadInputs
  :: ReconcileConfig
  -> ReadInputs
  -> Either ValidationReport ReconciliationReport
reconcileReadInputs config inputs =
  case validateReadInputs inputs of
    Left errs -> Left (buildValidationReport errs)
    Right (rawInputs, validated) -> Right (buildReport config rawInputs validated)

buildReport
  :: ReconcileConfig
  -> RawInputs
  -> ValidatedInputs
  -> ReconciliationReport
buildReport config inputs validated =
  let items =
        reconcile
          config
          (validatedBankActuals validated)
          (validatedLedgerEntries validated)
   in buildReconciliationReport config inputs validated items
