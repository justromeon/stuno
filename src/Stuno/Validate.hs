module Stuno.Validate
  ( FileErrorCode (..)
  , FieldErrorCode (..)
  , ValidationErrorCode (..)
  , FileErrorInfo (..)
  , MissingHeaderInfo (..)
  , FieldErrorInfo (..)
  , ValidationErrorDetail (..)
  , ValidationError (..)
  , CsvInput (..)
  , RawInputs (..)
  , ReadInputs (..)
  , ValidatedInputs (..)
  , fileReadError
  , validateInputs
  , validateReadInputs
  , formatErrorCode
  , validationErrorCode
  , validationErrorRowNumber
  , validationErrorField
  , validationErrorMessage
  , validationErrorRawValue
  ) where

import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, fromGregorianValid)
import Stuno.Csv
  ( CsvStructureError (..)
  , IndexedRow (..)
  , RawBankRow (..)
  , RawLedgerRow (..)
  , decodeBankCsv
  , decodeLedgerCsv
  )
import Stuno.Domain.Money
  ( Currency
  , Money
  , currencyScale
  , formatCurrency
  , parseCurrency
  , parseNonZeroMoney
  , validateAmountSyntax
  )
import Stuno.Domain.Money qualified as Money
import Stuno.Domain.Types
  ( BankActual (..)
  , CsvField (..)
  , EntryType
  , LedgerEntry (..)
  , RowNumber
  , SourceFile
  , formatCsvField
  , headerRowNumber
  , mkBankTxId
  , mkFundId
  , mkLedgerEntryId
  , mkWireRef
  , nonEmptyTrimmed
  , parseEntryType
  , unRowNumber
  )
import Validation (Validation (..), failure, validationToEither)

data FileErrorCode
  = FileReadError
  | EmptyFile
  | CsvParseError
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data FieldErrorCode
  = EmptyRequiredField
  | InvalidDate
  | InvalidCurrency
  | InvalidAmountFormat
  | ExcessDecimalPrecision
  | ZeroAmount
  | InvalidEntryType
  | DuplicateRecordId
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data ValidationErrorCode
  = FileErrorCode FileErrorCode
  | MissingRequiredHeader
  | FieldErrorCode FieldErrorCode
  deriving stock (Eq, Ord, Show)

data FileErrorInfo = FileErrorInfo
  { fileErrorCode :: FileErrorCode
  , fileErrorMessage :: Text
  }
  deriving stock (Eq, Show)

data MissingHeaderInfo = MissingHeaderInfo
  { missingHeaderField :: CsvField
  , missingHeaderMessage :: Text
  }
  deriving stock (Eq, Show)

data FieldErrorInfo = FieldErrorInfo
  { fieldErrorRowNumber :: RowNumber
  , fieldErrorField :: CsvField
  , fieldErrorCode :: FieldErrorCode
  , fieldErrorMessage :: Text
  , fieldErrorRawValue :: Text
  }
  deriving stock (Eq, Show)

data ValidationErrorDetail
  = FileValidationError FileErrorInfo
  | MissingHeaderValidationError MissingHeaderInfo
  | FieldValidationError FieldErrorInfo
  deriving stock (Eq, Show)

data ValidationError = ValidationError
  { validationErrorSourceFile :: SourceFile
  , validationErrorDetail :: ValidationErrorDetail
  }
  deriving stock (Eq, Show)

data CsvInput = CsvInput
  { csvInputSourceFile :: SourceFile
  , csvInputBytes :: ByteString
  }
  deriving stock (Eq, Show)

data RawInputs = RawInputs
  { rawBankInput :: CsvInput
  , rawLedgerInput :: CsvInput
  }
  deriving stock (Eq, Show)

data ReadInputs = ReadInputs
  { readBankInput :: Either ValidationError CsvInput
  , readLedgerInput :: Either ValidationError CsvInput
  }
  deriving stock (Eq, Show)

data ValidatedInputs = ValidatedInputs
  { validatedBankActuals :: [BankActual]
  , validatedLedgerEntries :: [LedgerEntry]
  }
  deriving stock (Eq, Show)

data CsvFileSchema raw domain = CsvFileSchema
  { schemaDecodeCsv :: ByteString -> Either CsvStructureError [IndexedRow raw]
  , schemaValidateRow :: SourceFile -> IndexedRow raw -> Validation (NonEmpty ValidationError) domain
  , schemaIdField :: CsvField
  , schemaGetRawId :: raw -> Text
  }

data RowContext = RowContext
  { rowContextSourceFile :: SourceFile
  , rowContextRowNumber :: RowNumber
  }

data RawAmountInput = RawAmountInput
  { rawCurrencyText :: Text
  , rawAmountText :: Text
  }

formatErrorCode :: ValidationErrorCode -> Text
formatErrorCode code =
  case code of
    FileErrorCode FileReadError -> "FileReadError"
    FileErrorCode EmptyFile -> "EmptyFile"
    FileErrorCode CsvParseError -> "CsvParseError"
    MissingRequiredHeader -> "MissingRequiredHeader"
    FieldErrorCode EmptyRequiredField -> "EmptyRequiredField"
    FieldErrorCode InvalidDate -> "InvalidDate"
    FieldErrorCode InvalidCurrency -> "InvalidCurrency"
    FieldErrorCode InvalidAmountFormat -> "InvalidAmountFormat"
    FieldErrorCode ExcessDecimalPrecision -> "ExcessDecimalPrecision"
    FieldErrorCode ZeroAmount -> "ZeroAmount"
    FieldErrorCode InvalidEntryType -> "InvalidEntryType"
    FieldErrorCode DuplicateRecordId -> "DuplicateRecordId"

validationErrorCode :: ValidationError -> ValidationErrorCode
validationErrorCode err =
  case validationErrorDetail err of
    FileValidationError info -> FileErrorCode (fileErrorCode info)
    MissingHeaderValidationError _ -> MissingRequiredHeader
    FieldValidationError info -> FieldErrorCode (fieldErrorCode info)

validationErrorRowNumber :: ValidationError -> Maybe RowNumber
validationErrorRowNumber err =
  case validationErrorDetail err of
    FileValidationError _ -> Nothing
    MissingHeaderValidationError _ -> Just headerRowNumber
    FieldValidationError info -> Just (fieldErrorRowNumber info)

validationErrorField :: ValidationError -> Maybe CsvField
validationErrorField err =
  case validationErrorDetail err of
    FileValidationError _ -> Nothing
    MissingHeaderValidationError info -> Just (missingHeaderField info)
    FieldValidationError info -> Just (fieldErrorField info)

validationErrorMessage :: ValidationError -> Text
validationErrorMessage err =
  case validationErrorDetail err of
    FileValidationError info -> fileErrorMessage info
    MissingHeaderValidationError info -> missingHeaderMessage info
    FieldValidationError info -> fieldErrorMessage info

validationErrorRawValue :: ValidationError -> Maybe Text
validationErrorRawValue err =
  case validationErrorDetail err of
    FileValidationError _ -> Nothing
    MissingHeaderValidationError _ -> Nothing
    FieldValidationError info -> Just (fieldErrorRawValue info)

fileReadError :: SourceFile -> Text -> ValidationError
fileReadError sourceFile msg =
  ValidationError
    { validationErrorSourceFile = sourceFile
    , validationErrorDetail =
        FileValidationError
          FileErrorInfo
            { fileErrorCode = FileReadError
            , fileErrorMessage = msg
            }
    }

validateInputs :: RawInputs -> Either (NonEmpty ValidationError) ValidatedInputs
validateInputs inputs =
  fmap
    snd
    ( validateReadInputs
        ReadInputs
          { readBankInput = Right (rawBankInput inputs)
          , readLedgerInput = Right (rawLedgerInput inputs)
          }
    )

validateReadInputs
  :: ReadInputs
  -> Either (NonEmpty ValidationError) (RawInputs, ValidatedInputs)
validateReadInputs inputs =
  validationToEither $
    combine
      <$> validateReadOne bankCsvSchema (readBankInput inputs)
      <*> validateReadOne ledgerCsvSchema (readLedgerInput inputs)
  where
    combine (bankRaw, bankVals) (ledgerRaw, ledgerVals) =
      (RawInputs bankRaw ledgerRaw, ValidatedInputs bankVals ledgerVals)

bankCsvSchema :: CsvFileSchema RawBankRow BankActual
bankCsvSchema =
  CsvFileSchema
    { schemaDecodeCsv = decodeBankCsv
    , schemaValidateRow = validateBankRow
    , schemaIdField = BankTxIdField
    , schemaGetRawId = rawBankTxId
    }

ledgerCsvSchema :: CsvFileSchema RawLedgerRow LedgerEntry
ledgerCsvSchema =
  CsvFileSchema
    { schemaDecodeCsv = decodeLedgerCsv
    , schemaValidateRow = validateLedgerRow
    , schemaIdField = LedgerEntryIdField
    , schemaGetRawId = rawLedgerEntryId
    }

validateReadOne
  :: CsvFileSchema raw domain
  -> Either ValidationError CsvInput
  -> Validation (NonEmpty ValidationError) (CsvInput, [domain])
validateReadOne schema result =
  case result of
    Left err -> failure err
    Right input -> (input,) <$> validateFile schema input

validateFile
  :: CsvFileSchema raw domain
  -> CsvInput
  -> Validation (NonEmpty ValidationError) [domain]
validateFile schema input =
  case schemaDecodeCsv schema (csvInputBytes input) of
    Left err -> structureErrors sourceFile err
    Right rows ->
      traverse (schemaValidateRow schema sourceFile) rows
        <* checkDuplicateIds sourceFile (schemaIdField schema) (schemaGetRawId schema) rows
  where
    sourceFile = csvInputSourceFile input

checkDuplicateIds
  :: SourceFile
  -> CsvField
  -> (a -> Text)
  -> [IndexedRow a]
  -> Validation (NonEmpty ValidationError) ()
checkDuplicateIds sourceFile idField getRawId rows =
  case NE.nonEmpty duplicateErrors of
    Nothing -> Success ()
    Just errs -> Failure errs
  where
    fieldLabel = formatCsvField idField
    grouped =
      Map.fromListWith
        (<>)
        [ (trimmedId, [indexedRowNumber row])
        | row <- rows
        , Just trimmedId <- [nonEmptyTrimmed (getRawId (indexedRowValue row))]
        ]
    duplicateErrors =
      [ ValidationError
          { validationErrorSourceFile = sourceFile
          , validationErrorDetail =
              FieldValidationError
                FieldErrorInfo
                  { fieldErrorRowNumber = secondRow
                  , fieldErrorField = idField
                  , fieldErrorCode = DuplicateRecordId
                  , fieldErrorMessage =
                      "Duplicate "
                        <> fieldLabel
                        <> " '"
                        <> dupId
                        <> "' found on rows "
                        <> T.intercalate ", " (map (T.pack . show . unRowNumber) sortedRows)
                  , fieldErrorRawValue = dupId
                  }
          }
      | (dupId, rowNums) <- Map.toAscList grouped
      , let sortedRows = sort rowNums
      , _ : secondRow : _ <- [sortedRows]
      ]

structureErrors :: SourceFile -> CsvStructureError -> Validation (NonEmpty ValidationError) a
structureErrors sourceFile err =
  case err of
    CsvEmptyFile ->
      failure
        ValidationError
          { validationErrorSourceFile = sourceFile
          , validationErrorDetail =
              FileValidationError
                FileErrorInfo
                  { fileErrorCode = EmptyFile
                  , fileErrorMessage = "Input CSV file is empty (0 bytes)"
                  }
          }
    CsvMalformedSyntax msg ->
      failure
        ValidationError
          { validationErrorSourceFile = sourceFile
          , validationErrorDetail =
              FileValidationError
                FileErrorInfo
                  { fileErrorCode = CsvParseError
                  , fileErrorMessage = msg
                  }
          }
    CsvMissingHeaders missing ->
      Failure (fmap mkHeaderError missing)
      where
        mkHeaderError headerField =
          ValidationError
            { validationErrorSourceFile = sourceFile
            , validationErrorDetail =
                MissingHeaderValidationError
                  MissingHeaderInfo
                    { missingHeaderField = headerField
                    , missingHeaderMessage = "Missing required header '" <> formatCsvField headerField <> "'"
                    }
            }

validateBankRow :: SourceFile -> IndexedRow RawBankRow -> Validation (NonEmpty ValidationError) BankActual
validateBankRow sourceFile (IndexedRow rowNum raw) =
  BankActual
    <$> requireField ctx BankTxIdField (rawBankTxId raw) mkBankTxId
    <*> validateDate ctx ValueDateField (rawBankValueDate raw)
    <*> validateCurrencyAndAmount
      ctx
      RawAmountInput
        { rawCurrencyText = rawBankCurrency raw
        , rawAmountText = rawBankAmount raw
        }
    <*> pure (mkWireRef (rawBankWireRef raw))
    <*> requireField ctx CounterpartyField (rawBankCounterparty raw) nonEmptyTrimmed
    <*> pure (nonEmptyTrimmed (rawBankMemo raw))
    <*> pure rowNum
    <*> pure sourceFile
  where
    ctx = RowContext sourceFile rowNum

validateLedgerRow :: SourceFile -> IndexedRow RawLedgerRow -> Validation (NonEmpty ValidationError) LedgerEntry
validateLedgerRow sourceFile (IndexedRow rowNum raw) =
  LedgerEntry
    <$> requireField ctx LedgerEntryIdField (rawLedgerEntryId raw) mkLedgerEntryId
    <*> validateDate ctx EffectiveDateField (rawLedgerEffectiveDate raw)
    <*> validateCurrencyAndAmount
      ctx
      RawAmountInput
        { rawCurrencyText = rawLedgerCurrency raw
        , rawAmountText = rawLedgerAmount raw
        }
    <*> pure (mkWireRef (rawLedgerWireRef raw))
    <*> requireField ctx FundIdField (rawLedgerFundId raw) mkFundId
    <*> requireField ctx EntityField (rawLedgerEntity raw) nonEmptyTrimmed
    <*> validateEntryType ctx (rawLedgerEntryType raw)
    <*> pure rowNum
    <*> pure sourceFile
  where
    ctx = RowContext sourceFile rowNum

rowFieldError
  :: RowContext
  -> CsvField
  -> FieldErrorCode
  -> Text
  -> Text
  -> Validation (NonEmpty ValidationError) a
rowFieldError ctx field code msg rawVal =
  failure
    ValidationError
      { validationErrorSourceFile = rowContextSourceFile ctx
      , validationErrorDetail =
          FieldValidationError
            FieldErrorInfo
              { fieldErrorRowNumber = rowContextRowNumber ctx
              , fieldErrorField = field
              , fieldErrorCode = code
              , fieldErrorMessage = msg
              , fieldErrorRawValue = rawVal
              }
      }

emptyFieldError :: RowContext -> CsvField -> Validation (NonEmpty ValidationError) a
emptyFieldError ctx field =
  rowFieldError
    ctx
    field
    EmptyRequiredField
    ("Required field '" <> formatCsvField field <> "' is empty")
    ""

requireField
  :: RowContext
  -> CsvField
  -> Text
  -> (Text -> Maybe a)
  -> Validation (NonEmpty ValidationError) a
requireField ctx field raw mkVal =
  maybe (emptyFieldError ctx field) Success (mkVal raw)

validateRequired
  :: RowContext
  -> CsvField
  -> Text
  -> (Text -> Either (FieldErrorCode, Text) a)
  -> Validation (NonEmpty ValidationError) a
validateRequired ctx field raw parseField =
  case nonEmptyTrimmed raw of
    Nothing -> emptyFieldError ctx field
    Just trimmed ->
      case parseField trimmed of
        Right val -> Success val
        Left (code, msg) -> rowFieldError ctx field code msg trimmed

validateDate :: RowContext -> CsvField -> Text -> Validation (NonEmpty ValidationError) Day
validateDate ctx field raw =
  validateRequired ctx field raw $ \trimmed ->
    maybe
      (Left (InvalidDate, "Invalid ISO-8601 date '" <> trimmed <> "' (expected YYYY-MM-DD)"))
      Right
      (parseIsoDate trimmed)

parseIsoDate :: Text -> Maybe Day
parseIsoDate txt =
  case T.splitOn "-" txt of
    [yTxt, mTxt, dTxt]
      | T.length yTxt == 4
          && T.length mTxt == 2
          && T.length dTxt == 2
          && T.all isDigit yTxt
          && T.all isDigit mTxt
          && T.all isDigit dTxt ->
          fromGregorianValid (readDecimal yTxt) (fromInteger (readDecimal mTxt)) (fromInteger (readDecimal dTxt))
    _ -> Nothing
  where
    readDecimal :: Text -> Integer
    readDecimal = T.foldl' (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0

validateCurrencyAndAmount
  :: RowContext
  -> RawAmountInput
  -> Validation (NonEmpty ValidationError) Money
validateCurrencyAndAmount ctx rawMoney =
  case (validateCurrency ctx (rawCurrencyText rawMoney), requireField ctx AmountField (rawAmountText rawMoney) nonEmptyTrimmed) of
    (Success currency, Success trimmedAmount) ->
      validateMoneyForCurrency ctx currency trimmedAmount
    (Failure currErrs, Failure amtErrs) ->
      Failure (currErrs <> amtErrs)
    (Failure currErrs, Success trimmedAmount) ->
      case validateAmountSyntax trimmedAmount of
        Right () -> Failure currErrs
        Left err ->
          let (code, msg) = describeMoneyError Nothing trimmedAmount err
           in Failure currErrs *> rowFieldError ctx AmountField code msg trimmedAmount
    (Success _, Failure amtErrs) ->
      Failure amtErrs

validateCurrency :: RowContext -> Text -> Validation (NonEmpty ValidationError) Currency
validateCurrency ctx raw =
  validateRequired ctx CurrencyField raw $ \trimmed ->
    either
      (\_ -> Left (InvalidCurrency, "Unsupported currency '" <> trimmed <> "'"))
      Right
      (parseCurrency trimmed)

validateMoneyForCurrency :: RowContext -> Currency -> Text -> Validation (NonEmpty ValidationError) Money
validateMoneyForCurrency ctx currency trimmed =
  case parseNonZeroMoney currency trimmed of
    Right money -> Success money
    Left err ->
      let (code, msg) = describeMoneyError (Just currency) trimmed err
       in rowFieldError ctx AmountField code msg trimmed

describeMoneyError :: Maybe Currency -> Text -> Money.ParseMoneyError -> (FieldErrorCode, Text)
describeMoneyError mCurrency trimmed err =
  case err of
    Money.InvalidAmountFormat ->
      (InvalidAmountFormat, "Invalid decimal amount '" <> trimmed <> "'")
    Money.ExcessDecimalPrecision ->
      case mCurrency of
        Just currency ->
          ( ExcessDecimalPrecision
          , "Amount '"
              <> trimmed
              <> "' exceeds "
              <> T.pack (show (currencyScale currency))
              <> " decimal places allowed for "
              <> formatCurrency currency
          )
        Nothing ->
          (ExcessDecimalPrecision, "Amount '" <> trimmed <> "' exceeds allowed decimal precision")
    Money.ZeroAmount ->
      (ZeroAmount, "Amount '" <> trimmed <> "' must be non-zero")

validateEntryType :: RowContext -> Text -> Validation (NonEmpty ValidationError) EntryType
validateEntryType ctx raw =
  validateRequired ctx EntryTypeField raw $ \trimmed ->
    either
      (\_ -> Left (InvalidEntryType, "Unsupported entry_type '" <> trimmed <> "'"))
      Right
      (parseEntryType trimmed)
