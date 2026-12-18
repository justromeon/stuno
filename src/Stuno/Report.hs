module Stuno.Report
  ( ValidationReport
  , ValidationReportStatus (..)
  , buildValidationReport
  , validationReportErrors
  , validationReportErrorCount
  , validationReportStatus
  , validationReportSchemaVersion
  , validationReportTool
  , validationReportToolVersion
  , encodeValidationReport
  , formatValidationReportStatus
  , schemaVersion
  , toolName
  , toolVersion
  ) where

import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.Aeson.Encode.Pretty
  ( Config (..)
  , Indent (..)
  , NumberFormat (..)
  , defConfig
  , encodePretty'
  )
import Data.ByteString.Lazy (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Stuno.Domain.Types
  ( RowNumber
  , SourceFile
  , formatCsvField
  , unRowNumber
  , unSourceFile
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

schemaVersion :: Text
schemaVersion = "1.0.0"

toolName :: Text
toolName = "stuno"

toolVersion :: Text
toolVersion = "0.1.0.0"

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
  -> (SourceFile, Maybe RowNumber, Maybe Text, Text, Text, Maybe Text)
canonicalErrorKey err =
  ( validationErrorSourceFile err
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
    , "source_file" .= unSourceFile (validationErrorSourceFile err)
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
encodeValidationReport =
  encodePretty'
    defConfig
      { confIndent = Spaces 2
      , confCompare = compare
      , confNumFormat = Generic
      , confTrailingNewline = False
      }
