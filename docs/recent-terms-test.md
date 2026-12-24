# Test: train the cert model on recent Terms too?

Status: **rule fixed 2026-12-24, before any OT2026 outcome was looked at.**
Nothing here is used by the live forecast.

## Question

The models are trained on `ot_2017` to `ot_2024`. Two things are missing:

- **OT2024 is stale.** Its archive was taken in mid-2025 with about 305 paid
  petitions pending, which training skips. `snapshot_refresh.rds` holds their
  outcomes and the trainer does not read it.
- **OT2025 is left out**, because other pages read `ot_*.rds` (see
  `pro_se_grants.R`), not for a modelling reason. It is now nearly all decided.

The models trained on OT2017-24 expected about 75 grants in OT2025; there were 44
(known before this test, and in docs/counsel-table.md). Does newer data help?

## Versions

| Version | Trained on |
|---|---|
| current | OT2017-24 as it stands |
| refreshed | the same, with the late OT2023 and OT2024 outcomes filled in |
| refreshed + OT2025 | that, and every OT2025 petition decided by 2026-12-24 |

Features and method unchanged, in the baseline (at filing) and at-risk (at
conference) models.

## Tests

1. **OT2026, never used by any model.** Every paid OT2026 petition decided by
   2026-12-24, scored by each version.
2. **Backtest.** For each Term from OT2020 to OT2025: does training up to the Term
   before it predict better than stopping one Term earlier?

The measure is log loss, which scores the percentages. AP, AUC, and expected
against actual grants are reported, not deciding.

## Rule, for each model separately

Recommend **refreshed + OT2025** if it has lower log loss than current on OT2026
**and** the extra Term lowers pooled log loss in the backtest. If it is not lower
on OT2026 but refreshed alone is, recommend refreshed alone. Otherwise recommend
no change.

No significance is required, because this corrects and extends the training data;
it does not add a signal. The intervals are reported so that a coin flip is
visible as one.

**Limits, known in advance.** OT2026 is under half over: its decided petitions are
mostly quick denials, since grants take longer, so grants are few and its rate
is not a full Term's. One more Term in nine can move the forecast's level only a
little, so this may well not cure its running high in OT2025.
