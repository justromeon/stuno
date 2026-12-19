module Main (main) where

import Control.Exception (IOException, displayException, try)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Numeric.Natural (Natural)
import Options.Applicative
  ( Parser
  , ParserInfo
  , ReadM
  , eitherReader
  , execParser
  , flag
  , fullDesc
  , header
  , help
  , helper
  , info
  , infoOption
  , long
  , metavar
  , option
  , optional
  , progDesc
  , showDefault
  , strOption
  , value
  , (<**>)
  )
import Stuno
  ( CsvInput (..)
  , JsonFormat (..)
  , ReadInputs (..)
  , ReconcileConfig (..)
  , ReconciliationReport (..)
  , ReconciliationStatus (..)
  , ReconciliationSummary (..)
  , ValidationError
  , defaultReconcileConfig
  , encodeReconciliationReport
  , encodeValidationReportWith
  , fileReadError
  , reconcileReadInputs
  , toolName
  , toolVersion
  )
import Stuno.Domain.Types
  ( SourceFile
  , defaultBankSourceFile
  , defaultLedgerSourceFile
  , sourceFileFromPath
  )
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.IO (hPutStrLn, stderr)

data CliOptions = CliOptions
  { cliBankPath :: FilePath
  , cliLedgerPath :: FilePath
  , cliOutputPath :: Maybe FilePath
  , cliDateWindowDays :: Natural
  , cliJsonFormat :: JsonFormat
  }

main :: IO ()
main = do
  opts <- execParser cliParserInfo
  bankInputResult <- readCsvFile defaultBankSourceFile (cliBankPath opts)
  ledgerInputResult <- readCsvFile defaultLedgerSourceFile (cliLedgerPath opts)
  let config = ReconcileConfig { configDateWindowDays = cliDateWindowDays opts }
      jsonFormat = cliJsonFormat opts
      readInputs =
        ReadInputs
          { readBankInput = bankInputResult
          , readLedgerInput = ledgerInputResult
          }
  case reconcileReadInputs config readInputs of
    Left errReport -> do
      BL.hPutStr stderr (encodeValidationReportWith jsonFormat errReport)
      exitWith (ExitFailure 1)
    Right report -> do
      let encoded = encodeReconciliationReport jsonFormat report
      writeReportOutput (cliOutputPath opts) encoded
      case summaryStatus (reportSummary report) of
        Reconciled -> exitSuccess
        DiscrepanciesFound -> exitWith (ExitFailure 2)

writeReportOutput :: Maybe FilePath -> BL.ByteString -> IO ()
writeReportOutput mOutputPath encoded =
  case mOutputPath of
    Nothing -> BL.putStr encoded
    Just outputPath -> do
      writeResult <- try @IOException (BL.writeFile outputPath encoded)
      case writeResult of
        Right () -> pure ()
        Left ioErr -> do
          hPutStrLn stderr ("Failed to write output file '" <> outputPath <> "': " <> displayException ioErr)
          exitWith (ExitFailure 1)

readCsvFile :: SourceFile -> FilePath -> IO (Either ValidationError CsvInput)
readCsvFile fallback path = do
  let sourceFile = sourceFileFromPath fallback path
  result <- try @IOException (BS.readFile path)
  pure $
    case result of
      Left ioErr -> Left (fileReadError sourceFile (T.pack (displayException ioErr)))
      Right bytes -> Right (CsvInput sourceFile bytes)

cliParserInfo :: ParserInfo CliOptions
cliParserInfo =
  info
    (cliOptionsParser <**> versionOption <**> helper)
    ( fullDesc
        <> progDesc "Reconcile bank actuals CSV against portfolio ledger CSV and emit deterministic audit JSON"
        <> header (T.unpack toolName <> " - deterministic cash-to-ledger reconciliation engine")
    )

versionOption :: Parser (a -> a)
versionOption =
  infoOption
    (T.unpack toolName <> " " <> T.unpack toolVersion)
    (long "version" <> help "Print version information")

cliOptionsParser :: Parser CliOptions
cliOptionsParser =
  CliOptions
    <$> strOption
      ( long "bank"
          <> metavar "PATH"
          <> help "Path to bank_actuals.csv"
      )
    <*> strOption
      ( long "ledger"
          <> metavar "PATH"
          <> help "Path to portfolio_ledger.csv"
      )
    <*> optional
      ( strOption
          ( long "output"
              <> metavar "PATH"
              <> help "Write JSON report to file instead of stdout"
          )
      )
    <*> option
      parseDateWindow
      ( long "date-window"
          <> metavar "INT"
          <> value (configDateWindowDays defaultReconcileConfig)
          <> showDefault
          <> help "Non-negative calendar-day tolerance for date drift and fallback matching"
      )
    <*> flag
      PrettyJson
      CompactJson
      ( long "compact"
          <> help "Emit compact single-line deterministic JSON instead of pretty-printed JSON"
      )

parseDateWindow :: ReadM Natural
parseDateWindow = eitherReader $ \raw ->
  case raw of
    "" -> Left "Invalid integer for --date-window: empty value"
    '-' : rest
      | not (null rest) && all isAsciiDigit rest ->
          Left "--date-window must be a non-negative integer"
    _
      | all isAsciiDigit raw ->
          Right (foldl' (\acc c -> acc * 10 + fromIntegral (fromEnum c - fromEnum '0')) 0 raw)
      | otherwise ->
          Left ("Invalid integer for --date-window: " <> raw)

isAsciiDigit :: Char -> Bool
isAsciiDigit c = c >= '0' && c <= '9'
