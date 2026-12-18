module Stuno.MoneySpec (spec) where

import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as T
import Stuno.Domain.Money
  ( Currency (..)
  , CurrencyError (..)
  , CurrencyMismatchError (..)
  , ParseMoneyError (..)
  , addMoney
  , compareMoney
  , currencyScale
  , formatCurrency
  , formatMoney
  , moneyCurrency
  , negateMoney
  , parseCurrency
  , parseNonZeroMoney
  , subMoney
  , validateAmountSyntax
  , zeroMoney
  )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.QuickCheck (NonZero (..), elements, forAll, property)

spec :: Spec
spec = do
  describe "Currency" $ do
    it "parses supported ISO-4217 currencies case-insensitively after trimming" $ do
      let cases :: [(Text, Currency)]
          cases =
            [ ("USD", USD)
            , ("  usd  ", USD)
            , ("Eur", EUR)
            , ("gbp", GBP)
            , ("\tSGD\n", SGD)
            , ("chf", CHF)
            , ("CAD", CAD)
            , ("aud", AUD)
            , ("jpy", JPY)
            ]
      mapM_ (\(raw, expected) -> parseCurrency raw `shouldBe` Right expected) cases

    it "rejects unknown or empty currency codes" $ do
      parseCurrency "" `shouldBe` Left (InvalidCurrency "")
      parseCurrency "   " `shouldBe` Left (InvalidCurrency "")
      parseCurrency "BTC" `shouldBe` Left (InvalidCurrency "BTC")
      parseCurrency "  USDT  " `shouldBe` Left (InvalidCurrency "USDT")

    it "returns ISO-4217 minor-unit scale 2 for standard currencies and 0 for JPY" $ do
      map currencyScale [USD, EUR, GBP, SGD, CHF, CAD, AUD] `shouldBe` [2, 2, 2, 2, 2, 2, 2]
      currencyScale JPY `shouldBe` 0

    it "orders and formats currencies in ascending uppercase ISO-4217 order" $ do
      let ordered :: [Currency]
          ordered = [minBound .. maxBound]
      map formatCurrency ordered `shouldBe` ["AUD", "CAD", "CHF", "EUR", "GBP", "JPY", "SGD", "USD"]
      sort [USD, JPY, AUD, EUR] `shouldBe` [AUD, EUR, JPY, USD]

  describe "Money parsing and fixed-scale formatting" $ do
    it "parses valid signed decimals and formats padded to currency minor-unit scale" $ do
      let cases :: [(Currency, Text, Text)]
          cases =
            [ (USD, "100", "100.00")
            , (USD, "100.5", "100.50")
            , (USD, "100.50", "100.50")
            , (USD, "  -125000  ", "-125000.00")
            , (USD, "-0.05", "-0.05")
            , (EUR, "999999999999.99", "999999999999.99")
            , (JPY, "500000", "500000")
            , (JPY, "-1", "-1")
            ]
      mapM_
        ( \(currency, raw, expectedFormatted) -> do
            let parsed = parseNonZeroMoney currency raw
            fmap formatMoney parsed `shouldBe` Right expectedFormatted
            fmap moneyCurrency parsed `shouldBe` Right currency
        )
        cases

    it "treats equivalent decimal representations as equal" $ do
      let result = do
            a <- showLeft (parseNonZeroMoney USD "100")
            b <- showLeft (parseNonZeroMoney USD "100.00")
            c <- showLeft (parseNonZeroMoney USD "100.5")
            d <- showLeft (parseNonZeroMoney USD "100.50")
            pure (a == b, c == d)
      result `shouldBe` Right (True, True)

    it "constructs and formats zero money at exact currency scale" $ do
      formatMoney (zeroMoney USD) `shouldBe` "0.00"
      formatMoney (zeroMoney JPY) `shouldBe` "0"
      moneyCurrency (zeroMoney EUR) `shouldBe` EUR

  describe "Money boundary validation rejections" $ do
    it "rejects malformed numeric formats, scientific notation, commas, and currency symbols" $ do
      let badInputs :: [Text]
          badInputs =
            [ ""
            , "   "
            , "-"
            , "+100"
            , "100."
            , ".50"
            , "-.50"
            , "1.2.3"
            , "1e5"
            , "1E5"
            , "1.5e2"
            , "1,000.00"
            , "$100.00"
            , "- 100"
            , "NaN"
            , "Infinity"
            , "abc"
            ]
      mapM_ (\raw -> parseNonZeroMoney USD raw `shouldBe` Left InvalidAmountFormat) badInputs
      parseNonZeroMoney JPY "100." `shouldBe` Left InvalidAmountFormat

    it "rejects excess decimal precision beyond ISO-4217 currency minor-unit scale" $ do
      parseNonZeroMoney USD "10.005" `shouldBe` Left ExcessDecimalPrecision
      parseNonZeroMoney USD "-0.001" `shouldBe` Left ExcessDecimalPrecision
      parseNonZeroMoney USD "100.000" `shouldBe` Left ExcessDecimalPrecision
      parseNonZeroMoney JPY "100.5" `shouldBe` Left ExcessDecimalPrecision
      parseNonZeroMoney JPY "100.0" `shouldBe` Left ExcessDecimalPrecision
      parseNonZeroMoney JPY "-1.00" `shouldBe` Left ExcessDecimalPrecision

    it "rejects zero amounts across currencies and sign variants" $ do
      let zeroInputs :: [(Currency, Text)]
          zeroInputs =
            [ (USD, "0")
            , (USD, "0.0")
            , (USD, "0.00")
            , (USD, "-0")
            , (USD, "-0.00")
            , (JPY, "0")
            , (JPY, "-0")
            ]
      mapM_ (\(currency, raw) -> parseNonZeroMoney currency raw `shouldBe` Left ZeroAmount) zeroInputs

    it "validates currency-independent amount syntax and non-zero checks" $ do
      validateAmountSyntax "100.005" `shouldBe` Right ()
      validateAmountSyntax " -0.0001 " `shouldBe` Right ()
      validateAmountSyntax "1e5" `shouldBe` Left InvalidAmountFormat
      validateAmountSyntax "0.00" `shouldBe` Left ZeroAmount
      validateAmountSyntax "-0.000" `shouldBe` Left ZeroAmount

  describe "Money exact arithmetic and currency safety" $ do
    it "adds and subtracts same-currency decimals with exact base-10 precision (0.10 + 0.20 == 0.30)" $ do
      let result = do
            a <- showLeft (parseNonZeroMoney USD "0.10")
            b <- showLeft (parseNonZeroMoney USD "0.20")
            summed <- showLeft (addMoney a b)
            diff <- showLeft (subMoney summed a)
            pure (formatMoney summed, formatMoney diff)
      result `shouldBe` Right ("0.30", "0.20")

    it "cancels opposite-sign amounts to exact zero" $ do
      let result = do
            outflow <- showLeft (parseNonZeroMoney USD "-100000.00")
            inflow <- showLeft (parseNonZeroMoney USD "100000.00")
            showLeft (addMoney outflow inflow)
      result `shouldBe` Right (zeroMoney USD)

    it "negates and compares same-currency amounts across LT, EQ, and GT" $ do
      let result = do
            neg <- showLeft (parseNonZeroMoney USD "-250.75")
            pos <- showLeft (parseNonZeroMoney USD "250.75")
            ordLt <- showLeft (compareMoney neg pos)
            ordEq <- showLeft (compareMoney (negateMoney neg) pos)
            ordGt <- showLeft (compareMoney pos neg)
            pure (formatMoney (negateMoney neg), ordLt, ordEq, ordGt)
      result `shouldBe` Right ("250.75", LT, EQ, GT)

    it "rejects cross-currency equality, addition, subtraction, and comparison" $ do
      let result = do
            usd <- showLeft (parseNonZeroMoney USD "100.00")
            eur <- showLeft (parseNonZeroMoney EUR "100.00")
            pure (usd == eur, addMoney usd eur, subMoney usd eur, compareMoney usd eur)
      result
        `shouldBe` Right
          ( False
          , Left (CurrencyMismatch USD EUR)
          , Left (CurrencyMismatch USD EUR)
          , Left (CurrencyMismatch USD EUR)
          )

    it "preserves exact round-trip formatting and additive inverse across arbitrary currencies and minor units" $
      property $
        forAll (elements [minBound .. maxBound]) $ \currency ->
          \(NonZero minorUnits :: NonZero Integer) ->
            let raw = formatMinorUnits currency minorUnits
             in case parseNonZeroMoney currency raw of
                  Left err -> expectationFailure ("unexpected parse error: " <> show err)
                  Right money -> do
                    formatMoney money `shouldBe` raw
                    addMoney money (negateMoney money) `shouldBe` Right (zeroMoney currency)
                    subMoney money money `shouldBe` Right (zeroMoney currency)

showLeft :: Show e => Either e a -> Either String a
showLeft = either (Left . show) Right

formatMinorUnits :: Currency -> Integer -> Text
formatMinorUnits currency minorUnits =
  case currencyScale currency of
    0 -> T.pack (show minorUnits)
    scale ->
      let signPrefix = if minorUnits < 0 then "-" else ""
          absUnits = abs minorUnits
          divisor = 10 ^ scale
          (whole, frac) = absUnits `quotRem` divisor
          fracText = T.justifyRight scale '0' (T.pack (show frac))
       in signPrefix <> T.pack (show whole) <> "." <> fracText
