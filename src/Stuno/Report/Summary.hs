module Stuno.Report.Summary
  ( ReconciliationStatus (..)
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
  , schemaVersion
  , toolName
  , toolVersion
  ) where

import Crypto.Hash.SHA256 qualified as SHA256
import Data.Bits (shiftR, (.&.))
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import Stuno.Domain.Money
  ( Currency
  , CurrencyCashFlow (..)
  , Money
  , partitionCurrencyCashFlow
  , selectCurrency
  , zeroMoney
  )
import Stuno.Domain.Types
  ( BankActual (..)
  , BankTxId
  , LedgerEntry (..)
  , LedgerEntryId
  , SourceFile
  , bankCurrency
  , ledgerCurrency
  , normalizeSourceFileBasename
  )
import Stuno.Reconcile
  ( Classification (..)
  , ClassificationCategory (..)
  , ReconcileConfig (..)
  , ReconciliationItem (..)
  , classificationCategory
  , itemBankRecords
  , itemClassification
  , itemLedgerRecords
  , itemMatchedPair
  , sortReconciliationItems
  )
import Stuno.Validate
  ( CsvInput (..)
  , RawInputs (..)
  , ValidatedInputs (..)
  )

schemaVersion :: Text
schemaVersion = "1.0.0"

toolName :: Text
toolName = "stuno"

toolVersion :: Text
toolVersion = "0.1.0.0"

data ReconciliationStatus
  = Reconciled
  | DiscrepanciesFound
  deriving stock (Eq, Show)

formatReconciliationStatus :: ReconciliationStatus -> Text
formatReconciliationStatus status =
  case status of
    Reconciled -> "RECONCILED"
    DiscrepanciesFound -> "DISCREPANCIES_FOUND"

newtype Sha256Hex = Sha256Hex { unSha256Hex :: Text }
  deriving stock (Eq, Ord, Show)

computeSha256Hex :: BS.ByteString -> Sha256Hex
computeSha256Hex bytes =
  Sha256Hex (T.pack (concatMap byteToHex (BS.unpack (SHA256.hash bytes))))

byteToHex :: Word8 -> String
byteToHex byte =
  [ hexDigit (byte `shiftR` 4)
  , hexDigit (byte .&. 0x0f)
  ]

hexDigit :: Word8 -> Char
hexDigit nibble
  | nibble < 10 = toEnum (fromEnum '0' + fromIntegral nibble)
  | otherwise = toEnum (fromEnum 'a' + fromIntegral (nibble - 10))

data InputFileMetadata = InputFileMetadata
  { inputFileName :: SourceFile
  , inputRecordCount :: Int
  , inputSha256 :: Sha256Hex
  }
  deriving stock (Eq, Show)

data ReportInputsMetadata = ReportInputsMetadata
  { bankInputMetadata :: InputFileMetadata
  , ledgerInputMetadata :: InputFileMetadata
  }
  deriving stock (Eq, Show)

data ReportMetadata = ReportMetadata
  { reportConfig :: ReconcileConfig
  , reportInputs :: ReportInputsMetadata
  , reportSchemaVersion :: Text
  , reportTool :: Text
  , reportToolVersion :: Text
  }
  deriving stock (Eq, Show)

data LineageTotal = LineageTotal
  { lineageTotalAmount :: Money
  , lineageTotalBankIds :: [BankTxId]
  , lineageTotalLedgerIds :: [LedgerEntryId]
  }
  deriving stock (Eq, Show)

data CurrencySummary = CurrencySummary
  { currencyBankTotal :: LineageTotal
  , currencyDiscrepancyBankTotal :: LineageTotal
  , currencyDiscrepancyLedgerTotal :: LineageTotal
  , currencyLedgerTotal :: LineageTotal
  , currencyMatchedTotal :: LineageTotal
  , currencyNetVariance :: LineageTotal
  , currencyNettedReversalBankTotal :: LineageTotal
  , currencyNettedReversalLedgerTotal :: LineageTotal
  }
  deriving stock (Eq, Show)

data ReconciliationSummary = ReconciliationSummary
  { summaryByCurrency :: Map Currency CurrencySummary
  , summaryCountsByClassification :: Map Classification Int
  , summaryDiscrepancyItemCount :: Int
  , summaryReconciledItemCount :: Int
  , summaryStatus :: ReconciliationStatus
  , summaryTotalBankRecords :: Int
  , summaryTotalLedgerRecords :: Int
  }
  deriving stock (Eq, Show)

data ReconciliationReport = ReconciliationReport
  { reportMetadata :: ReportMetadata
  , reportItems :: [ReconciliationItem]
  , reportSummary :: ReconciliationSummary
  }
  deriving stock (Eq, Show)

buildReconciliationReport
  :: ReconcileConfig
  -> RawInputs
  -> ValidatedInputs
  -> [ReconciliationItem]
  -> ReconciliationReport
buildReconciliationReport config rawInputs validated items =
  ReconciliationReport
    { reportMetadata = metadata
    , reportItems = sortedItems
    , reportSummary = summary
    }
  where
    sortedItems = sortReconciliationItems items
    bankRecords = validatedBankActuals validated
    ledgerRecords = validatedLedgerEntries validated
    metadata =
      ReportMetadata
        { reportConfig = config
        , reportInputs =
            ReportInputsMetadata
              { bankInputMetadata = mkInputFileMetadata (rawBankInput rawInputs) (length bankRecords)
              , ledgerInputMetadata = mkInputFileMetadata (rawLedgerInput rawInputs) (length ledgerRecords)
              }
        , reportSchemaVersion = schemaVersion
        , reportTool = toolName
        , reportToolVersion = toolVersion
        }
    counts = buildClassificationCounts sortedItems
    reconciledCount = countByCategory ReconciledCategory sortedItems
    discrepancyCount = countByCategory DiscrepancyCategory sortedItems
    status =
      if discrepancyCount == 0
        then Reconciled
        else DiscrepanciesFound
    currencies =
      Set.toAscList $
        Set.fromList (map bankCurrency bankRecords)
          <> Set.fromList (map ledgerCurrency ledgerRecords)
    byCurrency =
      Map.fromList
        [ (currency, buildCurrencySummary currency bankRecords ledgerRecords sortedItems)
        | currency <- currencies
        ]
    summary =
      ReconciliationSummary
        { summaryByCurrency = byCurrency
        , summaryCountsByClassification = counts
        , summaryDiscrepancyItemCount = discrepancyCount
        , summaryReconciledItemCount = reconciledCount
        , summaryStatus = status
        , summaryTotalBankRecords = length bankRecords
        , summaryTotalLedgerRecords = length ledgerRecords
        }

mkInputFileMetadata :: CsvInput -> Int -> InputFileMetadata
mkInputFileMetadata input count =
  InputFileMetadata
    { inputFileName = normalizeSourceFileBasename (csvInputSourceFile input)
    , inputRecordCount = count
    , inputSha256 = computeSha256Hex (csvInputBytes input)
    }

buildClassificationCounts :: [ReconciliationItem] -> Map Classification Int
buildClassificationCounts items =
  foldl'
    (\acc item -> Map.adjust (+ 1) (itemClassification item) acc)
    initialCounts
    items
  where
    initialCounts = Map.fromList [(c, 0) | c <- [minBound .. maxBound]]

countByCategory :: ClassificationCategory -> [ReconciliationItem] -> Int
countByCategory target items =
  length [() | item <- items, classificationCategory (itemClassification item) == target]

buildCurrencySummary
  :: Currency
  -> [BankActual]
  -> [LedgerEntry]
  -> [ReconciliationItem]
  -> CurrencySummary
buildCurrencySummary currency bankRecords ledgerRecords items =
  CurrencySummary
    { currencyBankTotal = mkBankLineageTotal (cashFlowBankTotal cashFlow) (cashFlowBankItems cashFlow)
    , currencyDiscrepancyBankTotal = mkBankLineageTotal discrepancyBankAmount discrepancyBanksInCurrency
    , currencyDiscrepancyLedgerTotal = mkLedgerLineageTotal discrepancyLedgerAmount discrepancyLedgersInCurrency
    , currencyLedgerTotal = mkLedgerLineageTotal (cashFlowLedgerTotal cashFlow) (cashFlowLedgerItems cashFlow)
    , currencyMatchedTotal = matchedTotal
    , currencyNetVariance = netVariance
    , currencyNettedReversalBankTotal = emptyTotal
    , currencyNettedReversalLedgerTotal = emptyTotal
    }
  where
    cashFlow = partitionCurrencyCashFlow currency bankAmount bankRecords ledgerAmount ledgerRecords
    sortedBankIds = sort (map bankTxId (cashFlowBankItems cashFlow))
    sortedLedgerIds = sort (map ledgerEntryId (cashFlowLedgerItems cashFlow))
    (matchedPairsInCurrency, matchedAmount) =
      selectCurrency currency (bankAmount . fst) (mapMaybe itemMatchedPair items)
    matchedTotal =
      LineageTotal
        { lineageTotalAmount = matchedAmount
        , lineageTotalBankIds = sort (map (bankTxId . fst) matchedPairsInCurrency)
        , lineageTotalLedgerIds = sort (map (ledgerEntryId . snd) matchedPairsInCurrency)
        }
    discrepancyItems =
      filter (\item -> classificationCategory (itemClassification item) == DiscrepancyCategory) items
    (discrepancyBanksInCurrency, discrepancyBankAmount) =
      selectCurrency currency bankAmount (concatMap itemBankRecords discrepancyItems)
    (discrepancyLedgersInCurrency, discrepancyLedgerAmount) =
      selectCurrency currency ledgerAmount (concatMap itemLedgerRecords discrepancyItems)
    netVariance =
      LineageTotal
        { lineageTotalAmount = cashFlowNetVariance cashFlow
        , lineageTotalBankIds = sortedBankIds
        , lineageTotalLedgerIds = sortedLedgerIds
        }
    emptyTotal =
      LineageTotal
        { lineageTotalAmount = zeroMoney currency
        , lineageTotalBankIds = []
        , lineageTotalLedgerIds = []
        }

mkBankLineageTotal :: Money -> [BankActual] -> LineageTotal
mkBankLineageTotal amount records =
  LineageTotal
    { lineageTotalAmount = amount
    , lineageTotalBankIds = sort (map bankTxId records)
    , lineageTotalLedgerIds = []
    }

mkLedgerLineageTotal :: Money -> [LedgerEntry] -> LineageTotal
mkLedgerLineageTotal amount records =
  LineageTotal
    { lineageTotalAmount = amount
    , lineageTotalBankIds = []
    , lineageTotalLedgerIds = sort (map ledgerEntryId records)
    }
