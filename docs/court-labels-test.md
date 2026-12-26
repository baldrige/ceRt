# Test: does filing courts correctly, and retraining, improve the forecast?

Status: plan and rule, committed before any score was computed.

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
