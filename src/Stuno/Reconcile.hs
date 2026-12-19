module Stuno.Reconcile
  ( ReconcileConfig (..)
  , defaultReconcileConfig
  , Classification (..)
  , ClassificationCategory (..)
  , RuleApplied (..)
  , ExactMatchRecord (..)
  , MissingInLedgerRecord (..)
  , MissingInBankRecord (..)
  , ReconciliationItem (..)
  , reconcile
  , sortReconciliationItems
  , classificationCategory
  , formatClassification
  , formatRuleApplied
  , itemClassification
  , itemRuleApplied
  , itemBankRecords
  , itemLedgerRecords
  , itemMatchedPair
  ) where

import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Numeric.Natural (Natural)
import Stuno.Domain.Money (MoneyKey, moneyKey)
import Stuno.Domain.Types
  ( BankActual (..)
  , BankTxId
  , LedgerEntry (..)
  , LedgerEntryId
  , normalizeWireRef
  )

newtype ReconcileConfig = ReconcileConfig
  { configDateWindowDays :: Natural
  }
  deriving stock (Eq, Show)

defaultReconcileConfig :: ReconcileConfig
defaultReconcileConfig = ReconcileConfig { configDateWindowDays = 3 }

data Classification
  = ExactMatch
  | MatchedWithDateDrift
  | MatchedByFallback
  | NettedReversal
  | AmountMismatch
  | CurrencyMismatch
  | DateOutOfWindow
  | AmbiguousMatch
  | MissingInLedger
  | MissingInBank
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data ClassificationCategory
  = ReconciledCategory
  | DiscrepancyCategory
  deriving stock (Eq, Ord, Show)

data RuleApplied
  = Pass1ExactRef
  | Pass6UnmatchedResidual
  deriving stock (Eq, Ord, Show)

data ExactMatchRecord = ExactMatchRecord
  { exactMatchBank :: BankActual
  , exactMatchLedger :: LedgerEntry
  }
  deriving stock (Eq, Show)

newtype MissingInLedgerRecord = MissingInLedgerRecord
  { missingInLedgerBank :: BankActual
  }
  deriving stock (Eq, Show)

newtype MissingInBankRecord = MissingInBankRecord
  { missingInBankLedger :: LedgerEntry
  }
  deriving stock (Eq, Show)

data ReconciliationItem
  = ExactMatchItem ExactMatchRecord
  | MissingInLedgerItem MissingInLedgerRecord
  | MissingInBankItem MissingInBankRecord
  deriving stock (Eq, Show)

classificationCategory :: Classification -> ClassificationCategory
classificationCategory classification =
  case classification of
    ExactMatch -> ReconciledCategory
    MatchedWithDateDrift -> ReconciledCategory
    MatchedByFallback -> ReconciledCategory
    NettedReversal -> ReconciledCategory
    AmountMismatch -> DiscrepancyCategory
    CurrencyMismatch -> DiscrepancyCategory
    DateOutOfWindow -> DiscrepancyCategory
    AmbiguousMatch -> DiscrepancyCategory
    MissingInLedger -> DiscrepancyCategory
    MissingInBank -> DiscrepancyCategory

formatClassification :: Classification -> Text
formatClassification classification =
  case classification of
    ExactMatch -> "ExactMatch"
    MatchedWithDateDrift -> "MatchedWithDateDrift"
    MatchedByFallback -> "MatchedByFallback"
    NettedReversal -> "NettedReversal"
    AmountMismatch -> "AmountMismatch"
    CurrencyMismatch -> "CurrencyMismatch"
    DateOutOfWindow -> "DateOutOfWindow"
    AmbiguousMatch -> "AmbiguousMatch"
    MissingInLedger -> "MissingInLedger"
    MissingInBank -> "MissingInBank"

formatRuleApplied :: RuleApplied -> Text
formatRuleApplied rule =
  case rule of
    Pass1ExactRef -> "pass_1_exact_ref"
    Pass6UnmatchedResidual -> "pass_6_unmatched_residual"

itemClassification :: ReconciliationItem -> Classification
itemClassification item =
  case item of
    ExactMatchItem _ -> ExactMatch
    MissingInLedgerItem _ -> MissingInLedger
    MissingInBankItem _ -> MissingInBank

itemRuleApplied :: ReconciliationItem -> RuleApplied
itemRuleApplied item =
  case item of
    ExactMatchItem _ -> Pass1ExactRef
    MissingInLedgerItem _ -> Pass6UnmatchedResidual
    MissingInBankItem _ -> Pass6UnmatchedResidual

itemBankRecords :: ReconciliationItem -> [BankActual]
itemBankRecords item =
  case item of
    ExactMatchItem rec -> [exactMatchBank rec]
    MissingInLedgerItem rec -> [missingInLedgerBank rec]
    MissingInBankItem _ -> []

itemLedgerRecords :: ReconciliationItem -> [LedgerEntry]
itemLedgerRecords item =
  case item of
    ExactMatchItem rec -> [exactMatchLedger rec]
    MissingInLedgerItem _ -> []
    MissingInBankItem rec -> [missingInBankLedger rec]

itemMatchedPair :: ReconciliationItem -> Maybe (BankActual, LedgerEntry)
itemMatchedPair item =
  case item of
    ExactMatchItem rec -> Just (exactMatchBank rec, exactMatchLedger rec)
    MissingInLedgerItem _ -> Nothing
    MissingInBankItem _ -> Nothing

reconcile :: ReconcileConfig -> [BankActual] -> [LedgerEntry] -> [ReconciliationItem]
reconcile _ bankRecords ledgerRecords =
  sortReconciliationItems (exactItems <> residualItems)
  where
    (exactItems, remainingBank, remainingLedger) = pass1ExactRef bankRecords ledgerRecords
    residualItems = pass6UnmatchedResidual remainingBank remainingLedger

sortReconciliationItems :: [ReconciliationItem] -> [ReconciliationItem]
sortReconciliationItems = sortOn canonicalItemKey

pass6UnmatchedResidual :: [BankActual] -> [LedgerEntry] -> [ReconciliationItem]
pass6UnmatchedResidual remainingBank remainingLedger =
  map (MissingInLedgerItem . MissingInLedgerRecord) remainingBank
    <> map (MissingInBankItem . MissingInBankRecord) remainingLedger

newtype NormalizedWireRef = NormalizedWireRef Text
  deriving stock (Eq, Ord, Show)

data ExactKey = ExactKey
  { exactKeyWireRef :: NormalizedWireRef
  , exactKeyAmount :: MoneyKey
  , exactKeyDate :: Day
  }
  deriving stock (Eq, Ord, Show)

bankExactKey :: BankActual -> Maybe ExactKey
bankExactKey b =
  fmap
    ( \ref ->
        ExactKey
          { exactKeyWireRef = NormalizedWireRef (normalizeWireRef ref)
          , exactKeyAmount = moneyKey (bankAmount b)
          , exactKeyDate = bankValueDate b
          }
    )
    (bankWireRef b)

ledgerExactKey :: LedgerEntry -> Maybe ExactKey
ledgerExactKey l =
  fmap
    ( \ref ->
        ExactKey
          { exactKeyWireRef = NormalizedWireRef (normalizeWireRef ref)
          , exactKeyAmount = moneyKey (ledgerAmount l)
          , exactKeyDate = ledgerEffectiveDate l
          }
    )
    (ledgerWireRef l)

groupByMaybeKey :: Ord k => (a -> Maybe k) -> [a] -> Map k [a]
groupByMaybeKey getKey records =
  Map.fromListWith (<>) [(k, [r]) | r <- records, Just k <- [getKey r]]

pass1ExactRef
  :: [BankActual]
  -> [LedgerEntry]
  -> ([ReconciliationItem], [BankActual], [LedgerEntry])
pass1ExactRef bankRecords ledgerRecords =
  (exactItems, remainingBank, remainingLedger)
  where
    bankGroups = groupByMaybeKey bankExactKey bankRecords
    ledgerGroups = groupByMaybeKey ledgerExactKey ledgerRecords
    matchedPairs =
      [ (b, l)
      | ([b], [l]) <- Map.elems (Map.intersectionWith (,) bankGroups ledgerGroups)
      ]
    matchedBankIds = Set.fromList (map (bankTxId . fst) matchedPairs)
    matchedLedgerIds = Set.fromList (map (ledgerEntryId . snd) matchedPairs)
    exactItems = [ExactMatchItem (ExactMatchRecord b l) | (b, l) <- matchedPairs]
    remainingBank = filter (\b -> Set.notMember (bankTxId b) matchedBankIds) bankRecords
    remainingLedger = filter (\l -> Set.notMember (ledgerEntryId l) matchedLedgerIds) ledgerRecords

canonicalItemKey :: ReconciliationItem -> (Classification, [BankTxId], [LedgerEntryId])
canonicalItemKey item =
  ( itemClassification item
  , sort (map bankTxId (itemBankRecords item))
  , sort (map ledgerEntryId (itemLedgerRecords item))
  )
