module Stuno.Domain.Types
  ( BankTxId
  , mkBankTxId
  , unBankTxId
  , LedgerEntryId
  , mkLedgerEntryId
  , unLedgerEntryId
  , WireRef
  , mkWireRef
  , unWireRef
  , FundId
  , mkFundId
  , unFundId
  , RowNumber
  , mkRowNumber
  , headerRowNumber
  , firstDataRowNumber
  , nextRowNumber
  , unRowNumber
  , SourceFile
  , mkSourceFile
  , defaultBankSourceFile
  , defaultLedgerSourceFile
  , unSourceFile
  , sourceFileBasename
  , normalizeSourceFileBasename
  , sourceFileFromPath
  , CsvField (..)
  , formatCsvField
  , EntryType (..)
  , EntryTypeError (..)
  , BankActual (..)
  , LedgerEntry (..)
  , bankCurrency
  , ledgerCurrency
  , nonEmptyTrimmed
  , parseEntryType
  , formatEntryType
  , normalizeRef
  , normalizeWireRef
  , normalizeCounterparty
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Stuno.Domain.Money (Currency, Money, moneyCurrency)
import System.FilePath (dropTrailingPathSeparator, takeFileName)

newtype BankTxId = BankTxId { unBankTxId :: Text }
  deriving stock (Eq, Ord, Show)

newtype LedgerEntryId = LedgerEntryId { unLedgerEntryId :: Text }
  deriving stock (Eq, Ord, Show)

newtype WireRef = WireRef { unWireRef :: Text }
  deriving stock (Eq, Ord, Show)

newtype FundId = FundId { unFundId :: Text }
  deriving stock (Eq, Ord, Show)

newtype RowNumber = RowNumber { unRowNumber :: Int }
  deriving stock (Eq, Ord, Show)

newtype SourceFile = SourceFile { unSourceFile :: Text }
  deriving stock (Eq, Ord, Show)

data CsvField
  = BankTxIdField
  | ValueDateField
  | AmountField
  | CurrencyField
  | WireRefField
  | CounterpartyField
  | MemoField
  | LedgerEntryIdField
  | EffectiveDateField
  | FundIdField
  | EntityField
  | EntryTypeField
  deriving stock (Eq, Ord, Show, Enum, Bounded)

formatCsvField :: CsvField -> Text
formatCsvField field =
  case field of
    BankTxIdField -> "bank_tx_id"
    ValueDateField -> "value_date"
    AmountField -> "amount"
    CurrencyField -> "currency"
    WireRefField -> "wire_ref"
    CounterpartyField -> "counterparty"
    MemoField -> "memo"
    LedgerEntryIdField -> "ledger_entry_id"
    EffectiveDateField -> "effective_date"
    FundIdField -> "fund_id"
    EntityField -> "entity"
    EntryTypeField -> "entry_type"

nonEmptyTrimmed :: Text -> Maybe Text
nonEmptyTrimmed raw
  | T.null trimmed = Nothing
  | otherwise = Just trimmed
  where
    trimmed = T.strip raw

mkBankTxId :: Text -> Maybe BankTxId
mkBankTxId = fmap BankTxId . nonEmptyTrimmed

mkLedgerEntryId :: Text -> Maybe LedgerEntryId
mkLedgerEntryId = fmap LedgerEntryId . nonEmptyTrimmed

mkWireRef :: Text -> Maybe WireRef
mkWireRef = fmap WireRef . nonEmptyTrimmed

mkFundId :: Text -> Maybe FundId
mkFundId = fmap FundId . nonEmptyTrimmed

mkRowNumber :: Int -> Maybe RowNumber
mkRowNumber n
  | n >= 1 = Just (RowNumber n)
  | otherwise = Nothing

headerRowNumber :: RowNumber
headerRowNumber = RowNumber 1

firstDataRowNumber :: RowNumber
firstDataRowNumber = RowNumber 2

nextRowNumber :: RowNumber -> RowNumber
nextRowNumber (RowNumber n) = RowNumber (n + 1)

mkSourceFile :: Text -> Maybe SourceFile
mkSourceFile = fmap SourceFile . nonEmptyTrimmed

defaultBankSourceFile :: SourceFile
defaultBankSourceFile = SourceFile "bank_actuals.csv"

defaultLedgerSourceFile :: SourceFile
defaultLedgerSourceFile = SourceFile "portfolio_ledger.csv"

sourceFileBasename :: SourceFile -> Text
sourceFileBasename sf =
  let raw = unSourceFile sf
      candidate = T.pack (takeFileName (stripTrailingSeparators (T.unpack raw)))
   in case nonEmptyTrimmed candidate of
        Just base -> base
        Nothing -> raw

stripTrailingSeparators :: FilePath -> FilePath
stripTrailingSeparators path =
  let stripped = dropTrailingPathSeparator path
   in if stripped == path then path else stripTrailingSeparators stripped

normalizeSourceFileBasename :: SourceFile -> SourceFile
normalizeSourceFileBasename = SourceFile . sourceFileBasename

sourceFileFromPath :: SourceFile -> FilePath -> SourceFile
sourceFileFromPath fallback path =
  case mkSourceFile (T.pack path) of
    Just sf -> normalizeSourceFileBasename sf
    Nothing -> fallback

data EntryType
  = CapitalCall
  | Investment
  | Distribution
  | ManagementFee
  | Expense
  | Refund
  | Reversal
  deriving stock (Eq, Ord, Show, Enum, Bounded)

newtype EntryTypeError = InvalidEntryTypeError Text
  deriving stock (Eq, Show)

data BankActual = BankActual
  { bankTxId :: BankTxId
  , bankValueDate :: Day
  , bankAmount :: Money
  , bankWireRef :: Maybe WireRef
  , bankCounterparty :: Text
  , bankMemo :: Maybe Text
  , bankRowNumber :: RowNumber
  , bankSourceFile :: SourceFile
  }
  deriving stock (Eq, Show)

data LedgerEntry = LedgerEntry
  { ledgerEntryId :: LedgerEntryId
  , ledgerEffectiveDate :: Day
  , ledgerAmount :: Money
  , ledgerWireRef :: Maybe WireRef
  , ledgerFundId :: FundId
  , ledgerEntity :: Text
  , ledgerEntryType :: EntryType
  , ledgerRowNumber :: RowNumber
  , ledgerSourceFile :: SourceFile
  }
  deriving stock (Eq, Show)

bankCurrency :: BankActual -> Currency
bankCurrency = moneyCurrency . bankAmount

ledgerCurrency :: LedgerEntry -> Currency
ledgerCurrency = moneyCurrency . ledgerAmount

entryTypeByName :: [(Text, EntryType)]
entryTypeByName = [(T.toCaseFold (formatEntryType entryType), entryType) | entryType <- [minBound .. maxBound]]

parseEntryType :: Text -> Either EntryTypeError EntryType
parseEntryType raw =
  case lookup (T.toCaseFold trimmed) entryTypeByName of
    Just entryType -> Right entryType
    Nothing -> Left (InvalidEntryTypeError trimmed)
  where
    trimmed = T.strip raw

formatEntryType :: EntryType -> Text
formatEntryType entryType =
  case entryType of
    CapitalCall -> "CapitalCall"
    Investment -> "Investment"
    Distribution -> "Distribution"
    ManagementFee -> "ManagementFee"
    Expense -> "Expense"
    Refund -> "Refund"
    Reversal -> "Reversal"

normalizeRef :: Text -> Text
normalizeRef = T.toUpper . T.strip

normalizeWireRef :: WireRef -> Text
normalizeWireRef = normalizeRef . unWireRef

normalizeCounterparty :: Text -> Text
normalizeCounterparty = T.toCaseFold . T.unwords . T.words
