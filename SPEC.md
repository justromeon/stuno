# `stuno` — Technical Specification

> Deterministic private-markets (VC/PE) cash-to-ledger reconciliation engine and audit-support generator in Haskell.

---

## 1. Purpose & Scope

`stuno` reconciles settled bank cash movements (`bank_actuals.csv`) against internal fund portfolio ledger entries (`portfolio_ledger.csv`) — covering capital calls, portfolio investments, LP distributions, management fees, fund expenses, refunds, and reversals — and produces a byte-for-byte deterministic JSON audit report with full source-record lineage.

### Design Principles
- **Auditability first:** Every summary total and every classified item carries explicit lineage back to exact source files, 1-based CSV record numbers, and source record IDs.
- **No silent approximations:** Exact base-10 decimal arithmetic (`Data.Scientific` validated to ISO-4217 minor-unit scale); zero `Float`/`Double` usage; zero silent rounding; zero guessing on ambiguous matches.
- **Fail-closed boundary validation:** All rows across both input CSVs are validated before reconciliation runs. Any structural, formatting, precision, or primary-key integrity error aborts the run with a complete, structured JSON error report.
- **Pure core, thin CLI shell:** All domain logic, validation, reconciliation, and report construction live in a pure Haskell library (`src/`) decoupled from CLI/file I/O (`app/`), enabling future reuse in a web service.
- **Byte-for-byte determinism:** Identical inputs and configuration produce identical JSON output across runs.

---

## 2. Domain Model & Input CSV Schemas

### 2.1 `bank_actuals.csv`
Represents settled wire transfers and cash movements from the fund's bank account.

| Column | Required | Type / Format | Validation Rules |
|---|---|---|---|
| `bank_tx_id` | Yes | Non-empty text | Trimmed; unique across `bank_actuals.csv` |
| `value_date` | Yes | `YYYY-MM-DD` (ISO-8601) | Valid Gregorian calendar date |
| `amount` | Yes | Signed exact decimal | Matches `^-?[0-9]+(\.[0-9]+)?$`; non-zero; fractional digits $\le$ currency minor-unit scale |
| `currency` | Yes | ISO-4217 code | Case-insensitive match against supported `Currency` enum |
| `wire_ref` | Header required, value optional | Text or blank | Trimmed; blank becomes `Nothing` |
| `counterparty` | Yes | Non-empty text | Trimmed |
| `memo` | Header required, value optional | Text or blank | Trimmed; blank becomes `Nothing` |

### 2.2 `portfolio_ledger.csv`
Represents fund accounting ledger entries backing portfolio cost basis and cash flows.

| Column | Required | Type / Format | Validation Rules |
|---|---|---|---|
| `ledger_entry_id` | Yes | Non-empty text | Trimmed; unique across `portfolio_ledger.csv` |
| `effective_date` | Yes | `YYYY-MM-DD` (ISO-8601) | Valid Gregorian calendar date |
| `amount` | Yes | Signed exact decimal | Matches `^-?[0-9]+(\.[0-9]+)?$`; non-zero; fractional digits $\le$ currency minor-unit scale |
| `currency` | Yes | ISO-4217 code | Case-insensitive match against supported `Currency` enum |
| `wire_ref` | Header required, value optional | Text or blank | Trimmed; blank becomes `Nothing` |
| `fund_id` | Yes | Non-empty text | Trimmed |
| `entity` | Yes | Non-empty text | Trimmed (portfolio company, LP, GP, or vendor name) |
| `entry_type` | Yes | `EntryType` enum | Case-insensitive match against closed enum below |

### 2.3 CSV Parsing & Normalization Rules
- **Header handling:** Parsed by header name (`cassava` `decodeByName`). Missing required headers fail validation. Unknown extra columns are ignored.
- **Empty files:**
  - A 0-byte file (no header row) is a structural validation error.
  - A header-only file (0 data rows) is valid and produces an empty record set.
- **Record numbering:** `row_number` is the 1-based CSV record index where the header row is `1` and the first data record is `2`.
- **String normalization:**
  - All fields are stripped of leading/trailing Unicode whitespace (`T.strip`) prior to validation.
  - `normalizeRef :: Text -> Text` = `T.toUpper . T.strip` (used for matching; original trimmed value is preserved in lineage).
  - `normalizeCounterparty :: Text -> Text` = `T.toCaseFold . T.unwords . T.words` (collapses internal whitespace and case-folds for Pass 3 fallback matching between `bank.counterparty` and `ledger.entity`).

### 2.4 Closed Domain Enums

#### `Currency` & ISO-4217 Minor-Unit Scale
| Currency | Minor-Unit Scale (max fractional digits) | JSON Format Example |
|---|---|---|
| `USD`, `EUR`, `GBP`, `SGD`, `CHF`, `CAD`, `AUD` | `2` | `"-125000.00"` |
| `JPY` | `0` | `"500000"` |

- Currencies outside this set fail boundary validation (`InvalidCurrency`).
- `stuno` performs **same-currency reconciliation only** (no FX conversion). All summary totals are strictly partitioned by `Currency`.

#### `EntryType`
Closed enum parsed case-insensitively and serialized in canonical PascalCase:
`CapitalCall | Investment | Distribution | ManagementFee | Expense | Refund | Reversal`

### 2.5 Exact Monetary Arithmetic & Sign Convention
- **Representation:** Internal `Money` module (`Stuno.Domain.Money`) wraps `Data.Scientific` (Clojure `BigDecimal` analogue) paired with `Currency`, exposing exact addition, subtraction, negation, comparison, and fixed-scale decimal string formatting.
- **No floating point:** `Float` and `Double` are never used anywhere in the codebase.
- **Precision policy:** Sub-minor-unit precision (e.g., `10.005` for `USD`, `100.5` for `JPY`) and scientific notation (`1e5`) are rejected at validation (`ExcessDecimalPrecision` / `InvalidAmountFormat`). Valid inputs with fewer fractional digits than the currency scale (e.g., `100` or `100.5` for `USD`) are exact and serialize padded to the currency's minor-unit scale (`"100.00"`, `"100.50"`). For scale-`0` currencies (`JPY`), any decimal point is rejected.
- **Sign convention (fund bank account perspective):**
  - Positive (`+`): cash inflow to the fund's bank account (e.g., LP capital call received, refund/rebate, exit proceeds).
  - Negative (`-`): cash outflow from the fund's bank account (e.g., portfolio investment wire, LP distribution, management fee, expense).
  - Zero (`0`, `0.00`): rejected at validation (`ZeroAmount`).
  - Sign is **decoupled** from `EntryType` so fee rebates, expense refunds, and reversals validate naturally without false rejections.

---

## 3. Boundary Validation & Error Handling

Validation is **strict fail-closed (all-or-nothing)** using Applicative error accumulation (`validation-selective`).

1. Both CSV files are read and decoded into raw text records. If a file is unreadable, 0 bytes, malformed CSV syntax, or missing required headers, a structural error is recorded for that file.
2. Every data record in every readable file is validated independently; all field errors across all rows of both files are accumulated without short-circuiting.
3. Primary ID uniqueness is checked across all parsed rows in each file:
   - Duplicate `bank_tx_id` in `bank_actuals.csv` -> `DuplicateRecordId` error listing the offending ID and all 1-based `row_number`s where it occurs.
   - Duplicate `ledger_entry_id` in `portfolio_ledger.csv` -> `DuplicateRecordId` error listing the offending ID and all 1-based `row_number`s where it occurs.
   - Duplicate `wire_ref` values within the same file are **permitted** through validation and handled explicitly by the reconciliation engine.
4. If **any** validation error exists:
   - Reconciliation does **not** execute.
   - `--output` file (if specified) is **not** created or overwritten.
   - A structured deterministic JSON error report is written to `stderr`, sorted canonically by `(source_file, row_number, field, error_code)`.
   - The CLI exits with status code `1`.

### Validation Error Codes
- `FileReadError`
- `EmptyFile`
- `CsvParseError`
- `MissingRequiredHeader`
- `EmptyRequiredField`
- `InvalidDate`
- `InvalidCurrency`
- `InvalidAmountFormat`
- `ExcessDecimalPrecision`
- `ZeroAmount`
- `InvalidEntryType`
- `DuplicateRecordId`

---

## 4. Deterministic Reconciliation Engine

### 4.1 Configuration
- `date_window_days :: Natural` (CLI `--date-window`, default `3`).
- Date distance is measured in **calendar days**: `dateDiff b l = abs (diffDays (valueDate b) (effectiveDate l))`.

### 4.2 Distance-Layered Connected-Component Matching (Auditor-Safe Ambiguity Rule)
To guarantee **100% input-row permutation invariance** and prevent silent guessing on ties, cross-file matching passes operate on bipartite candidate graphs at each date distance `d`:

Given remaining unmatched bank records `B` and ledger records `L`, a pass predicate `P(b, l)`, and an exact calendar-day distance `d`:
1. Construct an undirected bipartite graph `G` with edges `(b, l)` where `P(b, l)` holds and `abs (diffDays (valueDate b) (effectiveDate l)) == d`.
2. Partition `G` into connected components containing at least one edge.
3. For each connected component `(compB, compL)`:
   - If `|compB| == 1` and `|compL| == 1`: pair `(b, l)` under the pass's match classification and remove both from the unmatched pools.
   - If `|compB| > 1` or `|compL| > 1`: an equidistant or duplicate-candidate tie exists — **never guess**. Emit a single `AmbiguousMatch` item containing all records in `compB` and `compL` (deterministically sorted by ID) and remove them from the unmatched pools.

Iterating `d = 0, 1, ..., date_window_days` ensures a strictly closer unique date match always resolves cleanly before a more distant candidate can interfere, while equidistant ties are deterministically flagged as `AmbiguousMatch`.

### 4.3 Six-Pass Pipeline (Executed Strictly in Order)

#### Pass 1 — `pass_1_exact_ref`
- **Eligibility:** Both `b.wire_ref` and `l.wire_ref` are `Just _` with `normRef b == normRef l`, `b.currency == l.currency`, `b.amount == l.amount`, and `dateDiff b l == 0`.
- **Outcome:**
  - Unique 1-to-1 component -> `ExactMatch`
  - Multi-record component -> `AmbiguousMatch`

#### Pass 2 — `pass_2_ref_date_drift`
- **Eligibility:** Remaining records where both `b.wire_ref` and `l.wire_ref` are `Just _` with `normRef b == normRef l`, `b.currency == l.currency`, `b.amount == l.amount`.
- **Iteration:** `d = 1 .. date_window_days` (skipped if `date_window_days == 0`).
- **Outcome:**
  - Unique 1-to-1 component -> `MatchedWithDateDrift` (records signed `date_drift_days = diffDays (valueDate b) (effectiveDate l)`)
  - Multi-record component -> `AmbiguousMatch`

#### Pass 3 — `pass_3_fallback_counterparty`
- **Eligibility:** Remaining records where **at least one side has `wire_ref == Nothing`** (preventing records with distinct explicit `wire_ref`s from silently cross-matching), `b.currency == l.currency`, `b.amount == l.amount`, and `normalizeCounterparty b.counterparty == normalizeCounterparty l.entity`.
- **Iteration:** `d = 0 .. date_window_days`.
- **Outcome:**
  - Unique 1-to-1 component -> `MatchedByFallback` (records signed `date_drift_days`)
  - Multi-record component -> `AmbiguousMatch`

#### Pass 4 — `pass_4_ref_discrepancy`
- **Eligibility:** Group all remaining records with `wire_ref == Just r` by `normRef`. Process groups where **both** bank (`compB`) and ledger (`compL`) have at least 1 record.
- **Outcome:**
  - If `|compB| == 1` and `|compL| == 1` (single `(b, l)`):
    - If `b.currency /= l.currency` -> `CurrencyMismatch`
    - Else if `b.amount /= l.amount` -> `AmountMismatch` (records `amount_delta = b.amount - l.amount`, and `sign_inverted = (b.amount == negate l.amount)`)
    - Else (`b.currency == l.currency`, `b.amount == l.amount`, `dateDiff b l > date_window_days`) -> `DateOutOfWindow` (records signed `date_drift_days`)
  - If `|compB| > 1` or `|compL| > 1` -> `AmbiguousMatch` (cannot unambiguously attribute discrepancies across duplicate references).

#### Pass 5 — `pass_5_netted_reversal`
- **Eligibility:** Independently within remaining bank records, and separately within remaining ledger records, group records with `wire_ref == Just r` by `(normRef, currency, abs amount)`.
- **Outcome:**
  - If a group contains **exact count 1 positive record and exact count 1 negative record** (`a + b == 0`), pair them as `NettedReversal` (`side = "bank"` or `"ledger"`, net cash impact = `0`) and remove both from the unmatched pool.
  - Groups with non-unique counts (e.g., two `-100` debits and one `+100` credit) are left untouched and proceed to Pass 6 so no unexplained net cash variance is masked.

#### Pass 6 — `pass_6_unmatched_residual`
- Every remaining bank record -> `MissingInLedger`.
- Every remaining ledger record -> `MissingInBank`.

### 4.4 Classification Taxonomy & Status Mapping

| Classification | Category | Contributes to `DISCREPANCIES_FOUND`? |
|---|---|---|
| `ExactMatch` | Reconciled | No |
| `MatchedWithDateDrift` | Reconciled | No |
| `MatchedByFallback` | Reconciled | No |
| `NettedReversal` | Reconciled (zero net cash impact) | No |
| `AmountMismatch` | Discrepancy | Yes |
| `CurrencyMismatch` | Discrepancy | Yes |
| `DateOutOfWindow` | Discrepancy | Yes |
| `AmbiguousMatch` | Discrepancy | Yes |
| `MissingInLedger` | Discrepancy | Yes |
| `MissingInBank` | Discrepancy | Yes |

- Overall report `status`:
  - `"RECONCILED"` when count of Discrepancy items is `0`.
  - `"DISCREPANCIES_FOUND"` when count of Discrepancy items is `>= 1`.

---

## 5. JSON Output Contracts & Determinism

### 5.1 Determinism Guarantees
- No wall-clock timestamps (`generated_at`) are included in output JSON.
- JSON object keys are serialized in deterministic lexicographical order (`aeson-pretty` with `confCompare = compare`).
- All monetary figures are serialized as **exact fixed-scale decimal strings** (e.g., `"-125000.00"`, `"500000"`) to avoid IEEE-754 precision loss in downstream JSON consumers.
- All arrays are canonically sorted:
  - `by_currency`: keyed by uppercase ISO-4217 currency code in ascending order.
  - `lineage` ID lists: ascending lexicographical order.
  - `reconciliation_items`: ascending by `(classification_rank, sorted_bank_ids, sorted_ledger_ids)`.

### 5.2 Reconciliation Audit Report JSON Schema (Success / Discrepancies)
```json
{
  "metadata": {
    "config": {
      "date_window_days": 3
    },
    "inputs": {
      "bank_actuals": {
        "file_name": "bank_actuals.csv",
        "record_count": 12,
        "sha256": "<hex-sha256>"
      },
      "portfolio_ledger": {
        "file_name": "portfolio_ledger.csv",
        "record_count": 11,
        "sha256": "<hex-sha256>"
      }
    },
    "schema_version": "1.0.0",
    "tool": "stuno",
    "tool_version": "0.1.0.0"
  },
  "reconciliation_items": [
    {
      "classification": "ExactMatch",
      "details": {
        "amount_delta": null,
        "currency": "USD",
        "date_drift_days": 0,
        "reason": "Matched on wire_ref, currency, exact amount, and exact date",
        "side": null,
        "sign_inverted": null
      },
      "lineage": {
        "bank_records": [
          {
            "amount": "-250000.00",
            "counterparty": "Acme Robotics Inc",
            "currency": "USD",
            "date": "2026-03-10",
            "memo": "Series A wire",
            "record_id": "BNK-0001",
            "row_number": 2,
            "source_file": "bank_actuals.csv",
            "wire_ref": "WIRE-2026-001"
          }
        ],
        "ledger_records": [
          {
            "amount": "-250000.00",
            "currency": "USD",
            "date": "2026-03-10",
            "entity": "Acme Robotics Inc",
            "entry_type": "Investment",
            "fund_id": "FUND-I",
            "record_id": "LDG-0001",
            "row_number": 2,
            "source_file": "portfolio_ledger.csv",
            "wire_ref": "WIRE-2026-001"
          }
        ]
      },
      "rule_applied": "pass_1_exact_ref"
    }
  ],
  "summary": {
    "by_currency": {
      "USD": {
        "bank_total": {
          "amount": "-150000.00",
          "bank_record_ids": ["BNK-0001", "BNK-0002"],
          "ledger_record_ids": []
        },
        "discrepancy_bank_total": {
          "amount": "-50000.00",
          "bank_record_ids": ["BNK-0002"],
          "ledger_record_ids": []
        },
        "discrepancy_ledger_total": {
          "amount": "-49950.00",
          "bank_record_ids": [],
          "ledger_record_ids": ["LDG-0002"]
        },
        "ledger_total": {
          "amount": "-149950.00",
          "bank_record_ids": [],
          "ledger_record_ids": ["LDG-0001", "LDG-0002"]
        },
        "matched_total": {
          "amount": "-100000.00",
          "bank_record_ids": ["BNK-0001"],
          "ledger_record_ids": ["LDG-0001"]
        },
        "net_variance": {
          "amount": "-50.00",
          "bank_record_ids": ["BNK-0001", "BNK-0002"],
          "ledger_record_ids": ["LDG-0001", "LDG-0002"]
        },
        "netted_reversal_bank_total": {
          "amount": "0.00",
          "bank_record_ids": [],
          "ledger_record_ids": []
        },
        "netted_reversal_ledger_total": {
          "amount": "0.00",
          "bank_record_ids": [],
          "ledger_record_ids": []
        }
      }
    },
    "counts_by_classification": {
      "AmbiguousMatch": 0,
      "AmountMismatch": 1,
      "CurrencyMismatch": 0,
      "DateOutOfWindow": 0,
      "ExactMatch": 1,
      "MatchedByFallback": 0,
      "MatchedWithDateDrift": 0,
      "MissingInBank": 0,
      "MissingInLedger": 0,
      "NettedReversal": 0
    },
    "discrepancy_item_count": 1,
    "reconciled_item_count": 1,
    "status": "DISCREPANCIES_FOUND",
    "total_bank_records": 2,
    "total_ledger_records": 2
  }
}
```
> Note: `file_name` stores the basename of the provided path (avoiding environment-specific absolute paths in golden/audit outputs), while `sha256` cryptographically binds the report to the exact raw CSV input bytes.

### 5.3 Validation Error JSON Schema (`stderr`, exit code `1`)
```json
{
  "error_count": 2,
  "errors": [
    {
      "code": "ExcessDecimalPrecision",
      "field": "amount",
      "message": "Amount '100.005' exceeds 2 decimal places allowed for USD",
      "raw_value": "100.005",
      "row_number": 4,
      "source_file": "bank_actuals.csv"
    },
    {
      "code": "DuplicateRecordId",
      "field": "ledger_entry_id",
      "message": "Duplicate ledger_entry_id 'LDG-0010' found on rows 3, 7",
      "raw_value": "LDG-0010",
      "row_number": 7,
      "source_file": "portfolio_ledger.csv"
    }
  ],
  "schema_version": "1.0.0",
  "status": "VALIDATION_FAILED",
  "tool": "stuno",
  "tool_version": "0.1.0.0"
}
```

---

## 6. CLI Interface & Exit Codes

### Usage
```bash
stuno --bank <PATH> --ledger <PATH> [--output <PATH>] [--date-window <INT>] [--compact]
```

### Flags
| Flag | Required | Default | Description |
|---|---|---|---|
| `--bank <PATH>` | Yes | — | Path to `bank_actuals.csv` |
| `--ledger <PATH>` | Yes | — | Path to `portfolio_ledger.csv` |
| `--output <PATH>` | No | `stdout` | Write JSON report to file instead of stdout |
| `--date-window <INT>` | No | `3` | Non-negative calendar-day tolerance for date drift and fallback matching |
| `--compact` | No | `false` | Emit compact single-line deterministic JSON instead of pretty-printed JSON |
| `--version` / `--help` | No | — | Print version or CLI usage |

### Exit Codes
| Code | Meaning | Output Stream |
|---|---|---|
| `0` | Valid reconciliation completed with `status == "RECONCILED"` (0 discrepancies) | Report JSON -> `stdout` or `--output` |
| `2` | Valid reconciliation completed with `status == "DISCREPANCIES_FOUND"` (>= 1 discrepancies) | Report JSON -> `stdout` or `--output` |
| `1` | CLI usage error, file I/O error, or CSV boundary validation failure | Structured error JSON (or optparse usage) -> `stderr`; `--output` untouched |

---

## 7. Tech Stack & Architecture

### Toolchain & Dependencies
- **Compiler & Build Tool:** GHC `9.10.3`, `cabal-install 3.16` (`stuno.cabal` + `cabal.project`, `-Wall -Wcompat -Widentities -Wincomplete-record-updates -Wincomplete-uni-patterns -Wmissing-deriving-strategies -Wpartial-fields -Wredundant-constraints`).
- **Core Libraries:**
  - `base`, `text`, `bytestring`, `containers`, `vector`
  - `cassava` — RFC 4180 CSV decoding by header name
  - `scientific` — exact base-10 decimal arithmetic
  - `time` — `Day` and calendar date arithmetic (`diffDays`)
  - `validation-selective` — Applicative error accumulation
  - `aeson` + `aeson-pretty` — deterministic JSON encoding (`confCompare = compare`)
  - `cryptohash-sha256` — SHA-256 input file checksums
  - `optparse-applicative` — CLI parsing
- **Test Libraries:**
  - `hspec` — readable BDD unit & integration specs
  - `QuickCheck` — property-based invariant verification

### Project Layout
```text
stuno/
├── SPEC.md
├── cabal.project
├── stuno.cabal
├── app/
│   └── Main.hs                     -- Thin IO/CLI entry point (optparse, file IO, exit codes)
├── src/
│   ├── Stuno.hs                    -- Public library facade (for CLI and future web service)
│   ├── Stuno/
│   │   ├── Domain/
│   │   │   ├── Types.hs            -- BankActual, LedgerEntry, EntryType, Currency, RecordRef
│   │   │   └── Money.hs            -- Exact Scientific-backed Money, scale validation, formatting
│   │   ├── Csv.hs                  -- Raw CSV decoding via cassava + 1-based record indexing
│   │   ├── Validate.hs             -- Applicative boundary validation & duplicate ID detection
│   │   ├── Reconcile.hs            -- Pure 6-pass deterministic reconciliation engine
│   │   └── Report.hs               -- Summary aggregation, audit lineage, deterministic JSON
├── test/
│   ├── Spec.hs                     -- hspec entry point
│   ├── Stuno/
│   │   ├── MoneySpec.hs            -- Exact decimal, currency scale, formatting, zero rejection
│   │   ├── ValidateSpec.hs         -- Error accumulation, malformed rows, duplicate IDs
│   │   ├── ReconcileSpec.hs        -- Unit tests for all 6 passes & edge cases
│   │   ├── PropertiesSpec.hs       -- QuickCheck accounting & determinism invariants
│   │   └── GoldenSpec.hs           -- End-to-end golden JSON & CLI contract tests
│   └── fixtures/                   -- Golden input CSVs & expected JSON outputs
└── examples/
    ├── bank_actuals.csv            -- Realistic VC fund quarterly cash tie-out demo
    └── portfolio_ledger.csv        -- Companion fund ledger demonstrating all classifications
```

---

## 8. Testing Strategy & Mathematical Invariants

### 8.1 Unit & Edge-Case Specs (`hspec`)
- **Validation:** Missing headers, empty 0-byte files, header-only valid files, multiple simultaneous field errors in one row and across both files, invalid dates (e.g., `2026-02-29`), unknown currencies, sub-minor-unit precision (`10.005 USD`, `100.5 JPY`), scientific notation (`1e5`), zero amounts (`0`, `0.00`, `-0.00`), unknown `entry_type`, duplicate primary IDs.
- **Reconciliation Passes & Edge Cases:**
  - `ExactMatch`, `MatchedWithDateDrift` (boundary `d == window` vs `d == window + 1`), `MatchedByFallback` (whitespace/case-insensitive counterparty matching, and non-matching when both sides have distinct `wire_ref`s).
  - `AmountMismatch` (including bank wire fee deduction `-50.00` and sign inversion `-50000` vs `+50000`).
  - `CurrencyMismatch` (same `wire_ref`, `USD` vs `EUR`).
  - `DateOutOfWindow` (same `wire_ref`, currency, amount, `diff > window`).
  - `AmbiguousMatch` (2 bank vs 1 ledger identical candidates, equidistant dates `d=1` on both sides, duplicate `wire_ref` in Pass 4).
  - Strictly closer date wins cleanly (`d=1` beats `d=3` without false ambiguity).
  - `NettedReversal` (bank-side bounced wire `+X / -X` unbooked in ledger, ledger-side reversal unbooked in bank, and non-netting of asymmetric `-X, -X, +X` triplets).
  - `MissingInLedger` and `MissingInBank`.
  - Multi-currency datasets (`USD`, `EUR`, `JPY`) ensuring totals never mix currencies.

### 8.2 Property-Based Invariants (`QuickCheck`)
Run across randomly generated multi-currency bank and ledger datasets (with intentional collisions, date drifts, missing refs, sign flips, and reversals):

1. **Record Partitioning (Totality & No Double-Counting):**
   Every input `bank_tx_id` appears in exact count `1` across all `reconciliation_items`; every input `ledger_entry_id` appears in exact count `1` across all `reconciliation_items`.
2. **Conservation of Value (Accounting Identity):**
   For every currency `C` present in either input:
   - `bank_total(C) == sum [amount b | b <- bank, currency b == C]`
   - `ledger_total(C) == sum [amount l | l <- ledger, currency l == C]`
   - `net_variance(C) == bank_total(C) - ledger_total(C)`
   - `bank_total(C) == matched_total(C) + discrepancy_bank_total(C) + netted_reversal_bank_total(C)`
   - `ledger_total(C) == matched_total(C) + discrepancy_ledger_total(C) + netted_reversal_ledger_total(C)`
3. **Zero-Variance Match Invariant:**
   - Every `ExactMatch`, `MatchedWithDateDrift`, and `MatchedByFallback` item has `b.currency == l.currency`, `b.amount == l.amount`, and `abs (diffDays b.date l.date) <= date_window_days`.
   - Every `NettedReversal` item contains exactly 2 records of the same currency whose amounts sum to exact `0`.
4. **Input Permutation Invariance (Order Independence):**
   For any random permutation `permB` of `[BankActual]` and `permL` of `[LedgerEntry]`, running `reconcile config permB permL` produces the exact same canonical list of `ReconciliationItem`s and `Summary` as `reconcile config bank ledger`.
5. **Audit Lineage Completeness & Reconstructibility:**
   Every record ID listed in any `summary.by_currency` lineage array exists in the input dataset, contains no duplicates, and summing the original input amounts of those exact IDs reproduces the reported `amount` identically.

### 8.3 Golden & End-to-End Integration Tests
- Golden JSON files under `test/fixtures/` asserting exact byte-for-byte JSON output for:
  1. Clean `RECONCILED` run (exit code `0`)
  2. Full discrepancy scenario exercising all 10 classifications across `USD`, `EUR`, and `JPY` (exit code `2`)
  3. Multi-error validation failure report on `stderr` (exit code `1`, ensuring `--output` file is not written)
- Realistic `examples/bank_actuals.csv` and `examples/portfolio_ledger.csv` ready for a 2-minute live interview demo.
