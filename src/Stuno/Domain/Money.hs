module Stuno.Domain.Money
  ( Currency (..)
  , CurrencyError (..)
  , Money
  , MoneyKey
  , CurrencyCashFlow (..)
  , ParseMoneyError (..)
  , CurrencyMismatchError (..)
  , parseCurrency
  , currencyScale
  , formatCurrency
  , parseNonZeroMoney
  , validateAmountSyntax
  , zeroMoney
  , moneyCurrency
  , moneyKey
  , formatMoney
  , addMoney
  , subMoney
  , compareMoney
  , negateMoney
  , selectCurrency
  , partitionCurrencyCashFlow
  ) where

import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T

data Currency
  = AUD
  | CAD
  | CHF
  | EUR
  | GBP
  | JPY
  | SGD
  | USD
  deriving stock (Eq, Ord, Show, Enum, Bounded)

newtype CurrencyError = InvalidCurrency Text
  deriving stock (Eq, Show)

currencyByCode :: [(Text, Currency)]
currencyByCode = [(formatCurrency currency, currency) | currency <- [minBound .. maxBound]]

parseCurrency :: Text -> Either CurrencyError Currency
parseCurrency raw =
  case lookup (T.toUpper trimmed) currencyByCode of
    Just currency -> Right currency
    Nothing -> Left (InvalidCurrency trimmed)
  where
    trimmed = T.strip raw

currencyScale :: Currency -> Int
currencyScale currency =
  case currency of
    AUD -> 2
    CAD -> 2
    CHF -> 2
    EUR -> 2
    GBP -> 2
    JPY -> 0
    SGD -> 2
    USD -> 2

formatCurrency :: Currency -> Text
formatCurrency currency =
  case currency of
    AUD -> "AUD"
    CAD -> "CAD"
    CHF -> "CHF"
    EUR -> "EUR"
    GBP -> "GBP"
    JPY -> "JPY"
    SGD -> "SGD"
    USD -> "USD"

data Money = Money Currency Integer
  deriving stock (Eq, Show)

data MoneyKey = MoneyKey Currency Integer
  deriving stock (Eq, Ord, Show)

data CurrencyCashFlow a b = CurrencyCashFlow
  { cashFlowBankItems :: [a]
  , cashFlowBankTotal :: Money
  , cashFlowLedgerItems :: [b]
  , cashFlowLedgerTotal :: Money
  , cashFlowNetVariance :: Money
  }
  deriving stock (Eq, Show)

data ParseMoneyError
  = InvalidAmountFormat
  | ExcessDecimalPrecision
  | ZeroAmount
  deriving stock (Eq, Show)

data CurrencyMismatchError = CurrencyMismatch Currency Currency
  deriving stock (Eq, Show)

data Sign
  = Positive
  | Negative

parseNonZeroMoney :: Currency -> Text -> Either ParseMoneyError Money
parseNonZeroMoney currency raw = do
  let (sign, unsigned) = stripSign (T.strip raw)
  (intPart, fracVal, fracLen) <- parseUnsignedParts unsigned
  let scale = currencyScale currency
  when (fracLen > scale) (Left ExcessDecimalPrecision)
  let minorUnits = intPart * (10 ^ scale) + fracVal * (10 ^ (scale - fracLen))
  when (minorUnits == 0) (Left ZeroAmount)
  pure (Money currency (applySign sign minorUnits))

validateAmountSyntax :: Text -> Either ParseMoneyError ()
validateAmountSyntax raw = do
  let (_, unsigned) = stripSign (T.strip raw)
  (intPart, fracVal, _) <- parseUnsignedParts unsigned
  when (intPart == 0 && fracVal == 0) (Left ZeroAmount)

stripSign :: Text -> (Sign, Text)
stripSign txt =
  case T.stripPrefix "-" txt of
    Just rest -> (Negative, rest)
    Nothing -> (Positive, txt)

parseUnsignedParts :: Text -> Either ParseMoneyError (Integer, Integer, Int)
parseUnsignedParts unsigned =
  case T.splitOn "." unsigned of
    [intText] -> do
      intVal <- parseUnsignedDigits intText
      pure (intVal, 0, 0)
    [intText, fracText] -> do
      intVal <- parseUnsignedDigits intText
      fracVal <- parseUnsignedDigits fracText
      pure (intVal, fracVal, T.length fracText)
    _ -> Left InvalidAmountFormat

parseUnsignedDigits :: Text -> Either ParseMoneyError Integer
parseUnsignedDigits txt
  | T.null txt = Left InvalidAmountFormat
  | otherwise = T.foldl' step (Right 0) txt
  where
    step (Left err) _ = Left err
    step (Right n) c =
      case digitValue c of
        Just d ->
          let !next = n * 10 + d
           in Right next
        Nothing -> Left InvalidAmountFormat

digitValue :: Char -> Maybe Integer
digitValue c
  | c >= '0' && c <= '9' = Just (toInteger (fromEnum c - fromEnum '0'))
  | otherwise = Nothing

applySign :: Sign -> Integer -> Integer
applySign Positive n = n
applySign Negative n = negate n

zeroMoney :: Currency -> Money
zeroMoney currency = Money currency 0

moneyCurrency :: Money -> Currency
moneyCurrency (Money currency _) = currency

moneyKey :: Money -> MoneyKey
moneyKey (Money currency minorUnits) = MoneyKey currency minorUnits

formatMoney :: Money -> Text
formatMoney (Money currency minorUnits) =
  case currencyScale currency of
    0 -> T.pack (show minorUnits)
    scale ->
      let signPrefix = if minorUnits < 0 then "-" else ""
          absUnits = abs minorUnits
          divisor = 10 ^ scale
          (whole, frac) = absUnits `quotRem` divisor
          fracText = T.justifyRight scale '0' (T.pack (show frac))
       in signPrefix <> T.pack (show whole) <> "." <> fracText

addMoney :: Money -> Money -> Either CurrencyMismatchError Money
addMoney = withSameCurrency (\currency a b -> Money currency (a + b))

subMoney :: Money -> Money -> Either CurrencyMismatchError Money
subMoney = withSameCurrency (\currency a b -> Money currency (a - b))

compareMoney :: Money -> Money -> Either CurrencyMismatchError Ordering
compareMoney = withSameCurrency (\_ a b -> compare a b)

withSameCurrency
  :: (Currency -> Integer -> Integer -> r)
  -> Money
  -> Money
  -> Either CurrencyMismatchError r
withSameCurrency combine (Money c1 a) (Money c2 b)
  | c1 == c2 = Right (combine c1 a b)
  | otherwise = Left (CurrencyMismatch c1 c2)

negateMoney :: Money -> Money
negateMoney (Money currency minorUnits) = Money currency (negate minorUnits)

selectCurrency :: Currency -> (a -> Money) -> [a] -> ([a], Money)
selectCurrency target getMoney xs =
  let (matched, totalUnits) = collectCurrencyUnits target getMoney xs
   in (matched, Money target totalUnits)

partitionCurrencyCashFlow
  :: Currency
  -> (a -> Money)
  -> [a]
  -> (b -> Money)
  -> [b]
  -> CurrencyCashFlow a b
partitionCurrencyCashFlow target getBankMoney bankItems getLedgerMoney ledgerItems =
  let (matchedBanks, bankUnits) = collectCurrencyUnits target getBankMoney bankItems
      (matchedLedgers, ledgerUnits) = collectCurrencyUnits target getLedgerMoney ledgerItems
   in CurrencyCashFlow
        { cashFlowBankItems = matchedBanks
        , cashFlowBankTotal = Money target bankUnits
        , cashFlowLedgerItems = matchedLedgers
        , cashFlowLedgerTotal = Money target ledgerUnits
        , cashFlowNetVariance = Money target (bankUnits - ledgerUnits)
        }

collectCurrencyUnits :: Currency -> (a -> Money) -> [a] -> ([a], Integer)
collectCurrencyUnits target getMoney xs =
  let matched =
        [ (x, minorUnits)
        | x <- xs
        , let Money currency minorUnits = getMoney x
        , currency == target
        ]
   in (map fst matched, foldl' (\acc (_, units) -> acc + units) 0 matched)
