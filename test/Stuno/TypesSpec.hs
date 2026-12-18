module Stuno.TypesSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Stuno.Domain.Types
  ( EntryType (..)
  , EntryTypeError (..)
  , formatEntryType
  , mkBankTxId
  , mkFundId
  , mkLedgerEntryId
  , mkRowNumber
  , mkSourceFile
  , mkWireRef
  , normalizeCounterparty
  , normalizeRef
  , normalizeWireRef
  , parseEntryType
  , unBankTxId
  , unRowNumber
  )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.QuickCheck (elements, forAll, property)

spec :: Spec
spec = do
  describe "Smart constructors" $ do
    it "reject blank IDs and non-positive row numbers while trimming valid values" $ do
      mkBankTxId "" `shouldBe` Nothing
      mkBankTxId "   \t\n" `shouldBe` Nothing
      fmap unBankTxId (mkBankTxId "  BNK-0001  ") `shouldBe` Just "BNK-0001"
      mkLedgerEntryId "  " `shouldBe` Nothing
      mkFundId "" `shouldBe` Nothing
      mkWireRef " \x00A0 " `shouldBe` Nothing
      mkSourceFile "   " `shouldBe` Nothing
      mkRowNumber 0 `shouldBe` Nothing
      mkRowNumber (-5) `shouldBe` Nothing
      fmap unRowNumber (mkRowNumber 1) `shouldBe` Just 1

  describe "EntryType" $ do
    it "parses all closed EntryType values case-insensitively after trimming and formats canonical PascalCase" $ do
      let cases :: [(Text, EntryType, Text)]
          cases =
            [ ("CapitalCall", CapitalCall, "CapitalCall")
            , ("  capitalcall  ", CapitalCall, "CapitalCall")
            , ("INVESTMENT", Investment, "Investment")
            , ("distribution", Distribution, "Distribution")
            , ("\tManagementFee\n", ManagementFee, "ManagementFee")
            , ("eXpEnSe", Expense, "Expense")
            , ("refund", Refund, "Refund")
            , ("REVERSAL", Reversal, "Reversal")
            ]
      mapM_
        ( \(raw, expected, formatted) -> do
            parseEntryType raw `shouldBe` Right expected
            formatEntryType expected `shouldBe` formatted
        )
        cases

    it "rejects unknown or empty EntryType values" $ do
      parseEntryType "" `shouldBe` Left (InvalidEntryTypeError "")
      parseEntryType "   " `shouldBe` Left (InvalidEntryTypeError "")
      parseEntryType "Dividend" `shouldBe` Left (InvalidEntryTypeError "Dividend")
      parseEntryType "  Capital Call  " `shouldBe` Left (InvalidEntryTypeError "Capital Call")

    it "round-trips every EntryType through formatEntryType and parseEntryType" $
      property $
        forAll (elements [minBound .. maxBound]) $ \entryType ->
          parseEntryType (formatEntryType entryType) == Right entryType

  describe "Normalization helpers" $ do
    it "normalizes wire references by stripping Unicode whitespace and uppercasing" $ do
      normalizeRef "  wire-2026-001 \t\n" `shouldBe` "WIRE-2026-001"
      normalizeRef "\x00A0\&abc-Def\x2003" `shouldBe` "ABC-DEF"
      normalizeRef "   " `shouldBe` ""
      fmap normalizeWireRef (mkWireRef "  wire-2026-001 ") `shouldBe` Just "WIRE-2026-001"

    it "normalizes counterparty and entity names by collapsing whitespace and case-folding" $ do
      normalizeCounterparty "  Acme   Robotics\tInc.\n" `shouldBe` "acme robotics inc."
      normalizeCounterparty "\x00A0Müller\x2003Straße  GmbH " `shouldBe` "müller strasse gmbh"
      normalizeCounterparty "   " `shouldBe` ""

    it "is idempotent for arbitrary strings" $
      property $ \(rawStr :: String) ->
        let txt = T.pack rawStr
         in normalizeRef (normalizeRef txt) == normalizeRef txt
              && normalizeCounterparty (normalizeCounterparty txt) == normalizeCounterparty txt
