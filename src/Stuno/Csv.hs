module Stuno.Csv
  ( CsvStructureError (..)
  , RawBankRow (..)
  , RawLedgerRow (..)
  , IndexedRow (..)
  , decodeBankCsv
  , decodeLedgerCsv
  ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Csv qualified as Csv
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word (Word8)
import Stuno.Domain.Types
  ( CsvField (..)
  , RowNumber
  , firstDataRowNumber
  , formatCsvField
  , nextRowNumber
  , unRowNumber
  )

data CsvStructureError
  = CsvEmptyFile
  | CsvMalformedSyntax Text
  | CsvMissingHeaders (NonEmpty CsvField)
  deriving stock (Eq, Show)

data IndexedRow a = IndexedRow
  { indexedRowNumber :: RowNumber
  , indexedRowValue :: a
  }
  deriving stock (Eq, Show)

data RawBankRow = RawBankRow
  { rawBankTxId :: Text
  , rawBankValueDate :: Text
  , rawBankAmount :: Text
  , rawBankCurrency :: Text
  , rawBankWireRef :: Text
  , rawBankCounterparty :: Text
  , rawBankMemo :: Text
  }
  deriving stock (Eq, Show)

data RawLedgerRow = RawLedgerRow
  { rawLedgerEntryId :: Text
  , rawLedgerEffectiveDate :: Text
  , rawLedgerAmount :: Text
  , rawLedgerCurrency :: Text
  , rawLedgerWireRef :: Text
  , rawLedgerFundId :: Text
  , rawLedgerEntity :: Text
  , rawLedgerEntryType :: Text
  }
  deriving stock (Eq, Show)

bankRequiredHeaders :: [CsvField]
bankRequiredHeaders =
  [ BankTxIdField
  , ValueDateField
  , AmountField
  , CurrencyField
  , WireRefField
  , CounterpartyField
  , MemoField
  ]

ledgerRequiredHeaders :: [CsvField]
ledgerRequiredHeaders =
  [ LedgerEntryIdField
  , EffectiveDateField
  , AmountField
  , CurrencyField
  , WireRefField
  , FundIdField
  , EntityField
  , EntryTypeField
  ]

decodeBankCsv :: ByteString -> Either CsvStructureError [IndexedRow RawBankRow]
decodeBankCsv = decodeWithSchema bankRequiredHeaders decodeRawBankRow

decodeLedgerCsv :: ByteString -> Either CsvStructureError [IndexedRow RawLedgerRow]
decodeLedgerCsv = decodeWithSchema ledgerRequiredHeaders decodeRawLedgerRow

decodeWithSchema
  :: [CsvField]
  -> (Map Text Int -> Vector ByteString -> Either CsvStructureError a)
  -> ByteString
  -> Either CsvStructureError [IndexedRow a]
decodeWithSchema requiredHeaders buildRow bytes
  | BS.null bytes = Left CsvEmptyFile
  | hasUnclosedQuote bytes = Left (CsvMalformedSyntax "Unclosed double-quoted field in CSV")
  | otherwise =
      case Csv.decode Csv.NoHeader (BL.fromStrict bytes) of
        Left err -> Left (CsvMalformedSyntax (T.pack err))
        Right records ->
          case V.uncons records of
            Nothing -> Left (CsvMalformedSyntax "CSV contains no header row")
            Just (headerVec, dataVecs) -> do
              headerNames <- traverse decodeUtf8Field (V.toList headerVec)
              let headerIndex = Map.fromList (zip headerNames [0 ..])
                  expectedColumns = V.length headerVec
                  missing = filter (\field -> Map.notMember (formatCsvField field) headerIndex) requiredHeaders
              case NE.nonEmpty missing of
                Just missingNe -> Left (CsvMissingHeaders missingNe)
                Nothing ->
                  traverse
                    (decodeIndexedRow expectedColumns headerIndex buildRow)
                    (zip (iterate nextRowNumber firstDataRowNumber) (V.toList dataVecs))

decodeIndexedRow
  :: Int
  -> Map Text Int
  -> (Map Text Int -> Vector ByteString -> Either CsvStructureError a)
  -> (RowNumber, Vector ByteString)
  -> Either CsvStructureError (IndexedRow a)
decodeIndexedRow expectedColumns headerIndex buildRow (rowNum, rowVec)
  | actualColumns /= expectedColumns =
      Left
        ( CsvMalformedSyntax
            ( "Row "
                <> T.pack (show (unRowNumber rowNum))
                <> " has "
                <> T.pack (show actualColumns)
                <> " columns; expected "
                <> T.pack (show expectedColumns)
            )
        )
  | otherwise = IndexedRow rowNum <$> buildRow headerIndex rowVec
  where
    actualColumns = V.length rowVec

doubleQuoteByte :: Word8
doubleQuoteByte = 0x22

hasUnclosedQuote :: ByteString -> Bool
hasUnclosedQuote = odd . BS.count doubleQuoteByte

decodeUtf8Field :: ByteString -> Either CsvStructureError Text
decodeUtf8Field bs =
  case TE.decodeUtf8' bs of
    Left err -> Left (CsvMalformedSyntax (T.pack (show err)))
    Right txt -> Right txt

lookupField :: CsvField -> Map Text Int -> Vector ByteString -> Either CsvStructureError Text
lookupField field headerIndex rowVec =
  case Map.lookup (formatCsvField field) headerIndex >>= (rowVec V.!?) of
    Nothing -> Left (CsvMalformedSyntax ("Missing column '" <> formatCsvField field <> "' in row"))
    Just rawBytes -> decodeUtf8Field rawBytes

decodeRawBankRow :: Map Text Int -> Vector ByteString -> Either CsvStructureError RawBankRow
decodeRawBankRow headerIndex rowVec =
  RawBankRow
    <$> lookupField BankTxIdField headerIndex rowVec
    <*> lookupField ValueDateField headerIndex rowVec
    <*> lookupField AmountField headerIndex rowVec
    <*> lookupField CurrencyField headerIndex rowVec
    <*> lookupField WireRefField headerIndex rowVec
    <*> lookupField CounterpartyField headerIndex rowVec
    <*> lookupField MemoField headerIndex rowVec

decodeRawLedgerRow :: Map Text Int -> Vector ByteString -> Either CsvStructureError RawLedgerRow
decodeRawLedgerRow headerIndex rowVec =
  RawLedgerRow
    <$> lookupField LedgerEntryIdField headerIndex rowVec
    <*> lookupField EffectiveDateField headerIndex rowVec
    <*> lookupField AmountField headerIndex rowVec
    <*> lookupField CurrencyField headerIndex rowVec
    <*> lookupField WireRefField headerIndex rowVec
    <*> lookupField FundIdField headerIndex rowVec
    <*> lookupField EntityField headerIndex rowVec
    <*> lookupField EntryTypeField headerIndex rowVec
