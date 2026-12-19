module Stuno.ReconcileSpec (spec) where

import Data.List (sort)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Stuno.Domain.Money (Currency (..), parseNonZeroMoney)
import Stuno.Domain.Types
  ( BankActual (..)
  , EntryType (..)
  , LedgerEntry (..)
  , bankCurrency
  , ledgerCurrency
  , mkBankTxId
  , mkFundId
  , mkLedgerEntryId
  , mkRowNumber
  , mkSourceFile
  , mkWireRef
  , normalizeWireRef
  )
import Stuno.Reconcile
  ( ExactMatchRecord (..)
  , MissingInBankRecord (..)
  , MissingInLedgerRecord (..)
  , ReconciliationItem (..)
  , defaultReconcileConfig
  , itemBankRecords
  , itemLedgerRecords
  , reconcile
  )
import Stuno.TestSupport (expectJust, expectRight, genReconcileDataset)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.QuickCheck (forAll, property, shuffle)

spec :: Spec
spec = do
  describe "Pass 1 ExactMatch" $ do
    it "matches records with identical normalized wire_ref, same currency, exact amount, and same date" $ do
      bank <-
        mkBank
          "BNK-0001"
          (fromGregorian 2026 3 10)
          USD
          "-250000.00"
          (Just "  wire-2026-001 ")
          "Acme Robotics Inc"
          (Just "Series A wire")
          2
      ledger <-
        mkLedger
          "LDG-0001"
          (fromGregorian 2026 3 10)
          USD
          "-250000"
          (Just "WIRE-2026-001")
          "FUND-I"
          "Acme Robotics Inc"
          Investment
          2
      reconcile defaultReconcileConfig [bank] [ledger]
        `shouldBe` [ExactMatchItem (ExactMatchRecord bank ledger)]

    it "matches positive inflows and zero-scale JPY while rejecting opposite-sign amounts" $ do
      bPos <- mkBank "BNK-0001" (fromGregorian 2026 3 10) USD "50000.00" (Just "W-INFLOW") "LP One" Nothing 2
      lPos <- mkLedger "LDG-0001" (fromGregorian 2026 3 10) USD "50000" (Just "w-inflow") "FUND-I" "LP One" CapitalCall 2
      bJpy <- mkBank "BNK-0002" (fromGregorian 2026 3 10) JPY "500000" (Just "W-JPY") "LP Japan" Nothing 3
      lJpy <- mkLedger "LDG-0002" (fromGregorian 2026 3 10) JPY "500000" (Just "W-JPY") "FUND-I" "LP Japan" CapitalCall 3
      bSign <- mkBank "BNK-0003" (fromGregorian 2026 3 10) USD "-100.00" (Just "W-SIGN") "Vendor" Nothing 4
      lSign <- mkLedger "LDG-0003" (fromGregorian 2026 3 10) USD "100.00" (Just "W-SIGN") "FUND-I" "Vendor" Refund 4
      reconcile defaultReconcileConfig [bSign, bJpy, bPos] [lJpy, lSign, lPos]
        `shouldBe` [ ExactMatchItem (ExactMatchRecord bPos lPos)
                   , ExactMatchItem (ExactMatchRecord bJpy lJpy)
                   , MissingInLedgerItem (MissingInLedgerRecord bSign)
                   , MissingInBankItem (MissingInBankRecord lSign)
                   ]

    it "never guesses on duplicate exact-key collisions (2-to-1, 1-to-2, and 2-to-2)" $ do
      b1 <- mkBank "BNK-0001" (fromGregorian 2026 3 10) USD "-100.00" (Just "W-2TO1") "Acme" Nothing 2
      b2 <- mkBank "BNK-0002" (fromGregorian 2026 3 10) USD "-100.00" (Just "w-2to1") "Acme" Nothing 3
      l1 <- mkLedger "LDG-0001" (fromGregorian 2026 3 10) USD "-100.00" (Just "W-2TO1") "FUND-I" "Acme" Expense 2
      b3 <- mkBank "BNK-0003" (fromGregorian 2026 3 10) USD "-200.00" (Just "W-1TO2") "Beta" Nothing 4
      l2 <- mkLedger "LDG-0002" (fromGregorian 2026 3 10) USD "-200.00" (Just "W-1TO2") "FUND-I" "Beta" Expense 3
      l3 <- mkLedger "LDG-0003" (fromGregorian 2026 3 10) USD "-200.00" (Just "W-1TO2") "FUND-I" "Beta" Expense 4
      b4 <- mkBank "BNK-0004" (fromGregorian 2026 3 10) EUR "-300.00" (Just "W-2TO2") "Gamma" Nothing 5
      b5 <- mkBank "BNK-0005" (fromGregorian 2026 3 10) EUR "-300.00" (Just "W-2TO2") "Gamma" Nothing 6
      l4 <- mkLedger "LDG-0004" (fromGregorian 2026 3 10) EUR "-300.00" (Just "W-2TO2") "FUND-I" "Gamma" Expense 5
      l5 <- mkLedger "LDG-0005" (fromGregorian 2026 3 10) EUR "-300.00" (Just "W-2TO2") "FUND-I" "Gamma" Expense 6
      reconcile defaultReconcileConfig [b5, b3, b1, b4, b2] [l4, l1, l5, l2, l3]
        `shouldBe` [ MissingInLedgerItem (MissingInLedgerRecord b1)
                   , MissingInLedgerItem (MissingInLedgerRecord b2)
                   , MissingInLedgerItem (MissingInLedgerRecord b3)
                   , MissingInLedgerItem (MissingInLedgerRecord b4)
                   , MissingInLedgerItem (MissingInLedgerRecord b5)
                   , MissingInBankItem (MissingInBankRecord l1)
                   , MissingInBankItem (MissingInBankRecord l2)
                   , MissingInBankItem (MissingInBankRecord l3)
                   , MissingInBankItem (MissingInBankRecord l4)
                   , MissingInBankItem (MissingInBankRecord l5)
                   ]

  describe "Pass 6 unmatched residuals and canonical ordering" $ do
    it "classifies unmatched records as MissingInLedger and MissingInBank in canonical order" $ do
      bExact <- mkBank "BNK-0002" (fromGregorian 2026 3 10) USD "-100.00" (Just "W-EXACT") "Acme" Nothing 2
      lExact <- mkLedger "LDG-0002" (fromGregorian 2026 3 10) USD "-100.00" (Just "w-exact") "FUND-I" "Acme" Investment 2
      bNoRef <- mkBank "BNK-0003" (fromGregorian 2026 3 10) USD "-200.00" Nothing "Beta" Nothing 3
      lNoRef <- mkLedger "LDG-0003" (fromGregorian 2026 3 10) USD "-200.00" Nothing "FUND-I" "Beta" Expense 3
      bDiffDate <- mkBank "BNK-0001" (fromGregorian 2026 3 11) USD "-300.00" (Just "W-DATE") "Gamma" Nothing 4
      lDiffDate <- mkLedger "LDG-0001" (fromGregorian 2026 3 10) USD "-300.00" (Just "W-DATE") "FUND-I" "Gamma" Expense 4
      bDiffAmt <- mkBank "BNK-0004" (fromGregorian 2026 3 10) USD "-400.00" (Just "W-AMT") "Delta" Nothing 5
      lDiffAmt <- mkLedger "LDG-0004" (fromGregorian 2026 3 10) USD "-450.00" (Just "W-AMT") "FUND-I" "Delta" Expense 5
      bDiffCcy <- mkBank "BNK-0005" (fromGregorian 2026 3 10) EUR "-500.00" (Just "W-CCY") "Epsilon" Nothing 6
      lDiffCcy <- mkLedger "LDG-0005" (fromGregorian 2026 3 10) USD "-500.00" (Just "W-CCY") "FUND-I" "Epsilon" Expense 6
      reconcile
        defaultReconcileConfig
        [bDiffCcy, bNoRef, bExact, bDiffAmt, bDiffDate]
        [lDiffAmt, lNoRef, lDiffCcy, lExact, lDiffDate]
        `shouldBe` [ ExactMatchItem (ExactMatchRecord bExact lExact)
                   , MissingInLedgerItem (MissingInLedgerRecord bDiffDate)
                   , MissingInLedgerItem (MissingInLedgerRecord bNoRef)
                   , MissingInLedgerItem (MissingInLedgerRecord bDiffAmt)
                   , MissingInLedgerItem (MissingInLedgerRecord bDiffCcy)
                   , MissingInBankItem (MissingInBankRecord lDiffDate)
                   , MissingInBankItem (MissingInBankRecord lNoRef)
                   , MissingInBankItem (MissingInBankRecord lDiffAmt)
                   , MissingInBankItem (MissingInBankRecord lDiffCcy)
                   ]

  describe "Reconciliation invariants (QuickCheck)" $ do
    it "partitions every input bank and ledger record exactly once with zero double-counting" $
      property $
        forAll genReconcileDataset $ \(banks, ledgers) ->
          let items = reconcile defaultReconcileConfig banks ledgers
              outBankIds = concatMap (map bankTxId . itemBankRecords) items
              outLedgerIds = concatMap (map ledgerEntryId . itemLedgerRecords) items
           in sort outBankIds == sort (map bankTxId banks)
                && sort outLedgerIds == sort (map ledgerEntryId ledgers)

    it "guarantees every ExactMatch item has identical normalized wire_ref, currency, amount, and date" $
      property $
        forAll genReconcileDataset $ \(banks, ledgers) ->
          let items = reconcile defaultReconcileConfig banks ledgers
           in all validItem items

    it "is invariant under arbitrary input row permutations" $
      property $
        forAll genReconcileDataset $ \(banks, ledgers) ->
          forAll ((,) <$> shuffle banks <*> shuffle ledgers) $ \(permBanks, permLedgers) ->
            reconcile defaultReconcileConfig permBanks permLedgers
              == reconcile defaultReconcileConfig banks ledgers

validItem :: ReconciliationItem -> Bool
validItem item =
  case item of
    ExactMatchItem rec ->
      let b = exactMatchBank rec
          l = exactMatchLedger rec
       in case (bankWireRef b, ledgerWireRef l) of
            (Just bRef, Just lRef) ->
              normalizeWireRef bRef == normalizeWireRef lRef
                && bankCurrency b == ledgerCurrency l
                && bankAmount b == ledgerAmount l
                && bankValueDate b == ledgerEffectiveDate l
            _ -> False
    MissingInLedgerItem _ -> True
    MissingInBankItem _ -> True

mkBank
  :: Text
  -> Day
  -> Currency
  -> Text
  -> Maybe Text
  -> Text
  -> Maybe Text
  -> Int
  -> IO BankActual
mkBank txIdTxt valueDate currency amountTxt mWireRef counterparty memo rowNum = do
  txId <- expectJust "BankTxId" (mkBankTxId txIdTxt)
  money <- expectRight (parseNonZeroMoney currency amountTxt)
  wireRef <- traverse (expectJust "WireRef" . mkWireRef) mWireRef
  row <- expectJust "RowNumber" (mkRowNumber rowNum)
  src <- expectJust "SourceFile" (mkSourceFile "bank_actuals.csv")
  pure
    BankActual
      { bankTxId = txId
      , bankValueDate = valueDate
      , bankAmount = money
      , bankWireRef = wireRef
      , bankCounterparty = counterparty
      , bankMemo = memo
      , bankRowNumber = row
      , bankSourceFile = src
      }

mkLedger
  :: Text
  -> Day
  -> Currency
  -> Text
  -> Maybe Text
  -> Text
  -> Text
  -> EntryType
  -> Int
  -> IO LedgerEntry
mkLedger entryIdTxt effDate currency amountTxt mWireRef fundIdTxt entity entryType rowNum = do
  entryId <- expectJust "LedgerEntryId" (mkLedgerEntryId entryIdTxt)
  money <- expectRight (parseNonZeroMoney currency amountTxt)
  wireRef <- traverse (expectJust "WireRef" . mkWireRef) mWireRef
  fundId <- expectJust "FundId" (mkFundId fundIdTxt)
  row <- expectJust "RowNumber" (mkRowNumber rowNum)
  src <- expectJust "SourceFile" (mkSourceFile "portfolio_ledger.csv")
  pure
    LedgerEntry
      { ledgerEntryId = entryId
      , ledgerEffectiveDate = effDate
      , ledgerAmount = money
      , ledgerWireRef = wireRef
      , ledgerFundId = fundId
      , ledgerEntity = entity
      , ledgerEntryType = entryType
      , ledgerRowNumber = row
      , ledgerSourceFile = src
      }
