module Stuno.TestSupport
  ( expectRight
  , expectJust
  , expectSourceFile
  , expectBankTxId
  , expectLedgerEntryId
  , expectFundId
  , expectWireRef
  , expectRowNumber
  , reconciledBankCsv
  , reconciledLedgerCsv
  , genReconcileDataset
  ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Stuno.Domain.Money (Currency (..), Money, parseNonZeroMoney, zeroMoney)
import Stuno.Domain.Types
  ( BankActual (..)
  , BankTxId
  , FundId
  , LedgerEntry (..)
  , LedgerEntryId
  , RowNumber
  , SourceFile
  , WireRef
  , defaultBankSourceFile
  , defaultLedgerSourceFile
  , firstDataRowNumber
  , mkBankTxId
  , mkFundId
  , mkLedgerEntryId
  , mkRowNumber
  , mkSourceFile
  , mkWireRef
  )
import Test.Hspec (expectationFailure)
import Test.QuickCheck (Gen, chooseInt, elements, frequency)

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

reconciledBankCsv :: ByteString
reconciledBankCsv =
  BS8.unlines
    [ "bank_tx_id,value_date,amount,currency,wire_ref,counterparty,memo"
    , "BNK-0001,2026-03-10,-250000.00,USD,WIRE-2026-001,Acme Robotics Inc,Series A wire"
    ]

reconciledLedgerCsv :: ByteString
reconciledLedgerCsv =
  BS8.unlines
    [ "ledger_entry_id,effective_date,amount,currency,wire_ref,fund_id,entity,entry_type"
    , "LDG-0001,2026-03-10,-250000.00,USD,WIRE-2026-001,FUND-I,Acme Robotics Inc,Investment"
    ]

genReconcileDataset :: Gen ([BankActual], [LedgerEntry])
genReconcileDataset = do
  bankCount <- chooseInt (0, 14)
  ledgerCount <- chooseInt (0, 14)
  banks <- traverse genBank [1 .. bankCount]
  ledgers <- traverse genLedger [1 .. ledgerCount]
  pure (banks, ledgers)

genBank :: Int -> Gen BankActual
genBank idx = do
  day <- genDay
  amount <- genAmount
  wireRef <- genWireRef
  counterparty <- elements ["Acme Robotics Inc", "Beta Ventures", "Gamma LP", "Delta Advisory"]
  memo <- elements [Nothing, Just "wire", Just "fee"]
  let txId = fromMaybe (error "invalid generated BankTxId") (mkBankTxId ("BNK-" <> padIndex idx))
      rowNum = fromMaybe firstDataRowNumber (mkRowNumber (idx + 1))
  pure
    BankActual
      { bankTxId = txId
      , bankValueDate = day
      , bankAmount = amount
      , bankWireRef = wireRef
      , bankCounterparty = counterparty
      , bankMemo = memo
      , bankRowNumber = rowNum
      , bankSourceFile = defaultBankSourceFile
      }

genLedger :: Int -> Gen LedgerEntry
genLedger idx = do
  day <- genDay
  amount <- genAmount
  wireRef <- genWireRef
  entity <- elements ["Acme Robotics Inc", "Beta Ventures", "Gamma LP", "Delta Advisory"]
  entryType <- elements [minBound .. maxBound]
  let entryId = fromMaybe (error "invalid generated LedgerEntryId") (mkLedgerEntryId ("LDG-" <> padIndex idx))
      fundId = fromMaybe (error "invalid generated FundId") (mkFundId "FUND-I")
      rowNum = fromMaybe firstDataRowNumber (mkRowNumber (idx + 1))
  pure
    LedgerEntry
      { ledgerEntryId = entryId
      , ledgerEffectiveDate = day
      , ledgerAmount = amount
      , ledgerWireRef = wireRef
      , ledgerFundId = fundId
      , ledgerEntity = entity
      , ledgerEntryType = entryType
      , ledgerRowNumber = rowNum
      , ledgerSourceFile = defaultLedgerSourceFile
      }

genDay :: Gen Day
genDay = do
  offset <- chooseInt (0, 3)
  pure (addDays (toInteger offset) (fromGregorian 2026 3 10))

genAmount :: Gen Money
genAmount = do
  currency <- elements [USD, EUR, JPY, GBP]
  raw <-
    case currency of
      JPY -> elements ["-500000", "-1000", "1000", "500000"]
      _ -> elements ["-100.00", "-250.50", "-50.00", "50.00", "100.00", "250.50"]
  pure (either (\_ -> zeroMoney currency) id (parseNonZeroMoney currency raw))

genWireRef :: Gen (Maybe WireRef)
genWireRef =
  frequency
    [ (2, pure Nothing)
    , (8, elements (map mkWireRef ["WIRE-1", "wire-1", " WIRE-2 ", "WIRE-3", "WIRE-4"]))
    ]

padIndex :: Int -> Text
padIndex n = T.justifyRight 4 '0' (T.pack (show n))
