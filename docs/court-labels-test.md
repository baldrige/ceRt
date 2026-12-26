# Test: does filing courts correctly, and retraining, improve the forecast?

Status: **done, 2026-12-26: retrain not adopted.** The rule below was committed before any score.
Nothing here is used by the live forecast.

## What was wrong

`court_bucket()` misfiled two groups of petitions:

- The D.C. Court of Appeals, the Massachusetts Appeals Court, the Alabama and Oklahoma
  civil appeals courts and a few others were filed with "In re" petitions, as having
  no court below. That scores them about seven times too low.
- Louisiana's appeals courts, which are numbered by circuit, were filed as the
  federal First to Fifth Circuits.

All are now state courts. Every changed label was listed and checked by name; no
other court's label moves.

## Known before the test

None of the decided paid petitions in either group (107 and 37) was granted. The first
group's forecasts go up and the second's mostly go down, so on outcomes already seen
the first correction can only cost accuracy and the second can only gain it. This is
disclosed because it was known when the rule was set; the rule is last time's, unchanged.

## Versions

| Version | Labels (training and scoring) | Weights |
|---|---|---|
| current | old | trained on old labels |
| fixed only | new when scoring | trained on old labels |
| fixed + retrained | new | trained on new labels |

Same petitions, features and method throughout. All three use today's corrected word
counts, so the comparison is the labels alone. The shipped weights, which predate those
corrections, are also reported on OT2026 for reference; they do not enter the rule.

## Tests and rule

1. **OT2026**: paid petitions decided by 2026-12-24 (baseline and at-risk). Used in
   earlier tests, not for this question.
2. **Out-of-time**: each Term from OT2019 on, scored by a model trained on earlier Terms.

The measure is log loss. Recommend **fixed + retrained** if the baseline has lower log
loss than current on both tests. No significance is required, since this corrects data;
intervals are reported. The models read the same labels and must move together: if
another model is worse than current out-of-time with a 95% interval clear of zero,
recommend nothing until that is understood.

## Result

Log loss, and the change from current with a 95% interval (petitions resampled). Lower is better.

| Model, test | n | current | fixed only | fixed + retrained | change, retrained |
|---|---|---|---|---|---|
| baseline, OT2026 | 415 | 0.07208 | 0.07208 | 0.07205 | -0.00003 (-0.00013 to 0.00007) |
| **baseline, out-of-time** | 10,223 | 0.12886 | 0.12884 | 0.12888 | **+0.00002** (-0.00014 to 0.00014) |
| at-risk, OT2026 | 464 | 0.08505 | 0.08500 | 0.08504 | -0.00001 (-0.00024 to 0.00022) |
| **at-risk, out-of-time** | 11,767 | 0.19970 | 0.19972 | 0.19992 | **+0.00022** (0.00003 to 0.00047) |
| GVR, out-of-time | 11,767 | 0.16727 | 0.16731 | 0.16725 | -0.00002 (-0.00063 to 0.00067) |
| per-conference grant, out-of-time | 11,716 | 0.09136 | 0.09137 | 0.09139 | +0.00003 (-0.00002 to 0.00008) |
| per-conference GVR, out-of-time | 11,716 | 0.06819 | 0.06818 | 0.06820 | +0.00001 (-0.00011 to 0.00015) |

The shipped baseline scores 0.07141 on OT2026.

**By the rule: do not retrain.** The baseline is not lower on both tests, and the at-risk
model is worse out-of-time with an interval clear of zero (by about 0.1% of its log loss).

"Fixed only" is about unchanged for every model. The rule was not written to choose it, so
correcting the labels without a retrain is a separate decision, on the ground that the
labels are wrong and not on accuracy.
