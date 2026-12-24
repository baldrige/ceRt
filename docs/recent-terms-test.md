# Test: train the cert model on recent Terms too?

Status: **done, 2026-12-24. Baseline model: recommend refreshed + OT2025. At-risk
model: no change.** The rule was committed before any OT2026 outcome was looked
at. Nothing here is used by the live forecast.

## Result

Change in log loss from the current training data (lower is better), 95% interval:

| | Baseline (at filing) | At-risk (at conference) |
|---|---|---|
| OT2026, refreshed | -0.0003 [-0.0011, +0.0004] | +0.0007 [-0.0006, +0.0021] |
| OT2026, refreshed + OT2025 | **-0.0013** [-0.0028, +0.0002] | **+0.0023** [-0.0010, +0.0061] |
| Backtest, latest Term added | **-0.0013** [-0.0023, -0.0005] | -0.0021 [-0.0045, +0.0003] |
| Rule | refreshed + OT2025 | no change |

- **Baseline**: from 0.0703 to 0.0691 on OT2026, about 2%. The latest Term
  helped in all six backtest Terms. The OT2026 interval alone includes zero.
- **At-risk**: the latest Term helped in five of six backtest Terms, but not in
  OT2025, and OT2025's data made OT2026 worse. Neither OT2026 change is clear of zero.
- **It does not cure the forecast running high.** The extra Term moved OT2025's
  expected grants only from 75.3 to 74.9 (actual 44). In OT2026 so far the
  baseline expects 20.0 against 13 granted, and 20.2 before.
- OT2026: 415 paid petitions decided, 13 granted, 376 pending. Its AP (0.74) is far
  above a full Term's (about 0.30) because early grants are mostly the federal
  government's petitions; petitions decided by 24 December in OT2020-23 give
  0.38-0.62 with 9-13 grants. Not leakage: the baseline sees nothing after filing.

If adopted: `train_cert_model.R` must read the two snapshots without renaming them
`ot_*`, and all the models share `counsel_index.rds`, so refreshing it for the
baseline would also reach the at-risk model unless that is handled. This test
gave each version its own index. Full output: `data-raw/recent_terms_test/`.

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
