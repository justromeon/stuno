# AGENTS.md

## Project & Level
- Project: `stuno` (Haskell reconciliation engine and CLI for Associate Software Engineer interview prep).
- Purpose: Reconcile bank actuals CSV against ledger/valuation CSV and emit a deterministic JSON audit report with source record IDs.
- Prioritise clear, readable, modular Haskell over complex type-level abstractions.
- Do not write comments in code.

## Domain Modeling ("Designing with Types")
- **Make illegal states unrepresentable:** Use sum types instead of independent `Maybe` booleans or ad-hoc status strings.
- **Per-state records & total pattern matches:** Put fields on dedicated per-state types (avoid partial record selectors); keep all pattern matches total (`-Wall`).
- **Smart constructors & boundaries:** Validate external/CSV inputs at the boundary (`Parser` module) returning structured errors (`Either` / error ADTs); keep core matching/reporting pure.
- **Distinct `newtype`s:** Use `newtype`s for distinct IDs/concepts so values cannot be swapped accidentally; avoid deriving `Num` on IDs.
- **Exact money:** Use fixed-point decimal types for all amounts and totals; never use `Double` or `Float`.

## Project Structure & Verification
- Keep pure domain/parsing/reconciliation modules separate from CLI entry (`Main.hs`) so core logic stays reusable if a web service layer is added later.
- After every change or ticket, run `cabal build` and `cabal test`.
- Add unit tests for edge cases (malformed rows, duplicates, reversals/negatives, currency/date edge cases) and property tests for invariants (e.g., totals conservation).
