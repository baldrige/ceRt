# Test: does reading petitions correctly, and retraining, improve the forecast?

Status: **planned, 2026-12-24.** The rule below was committed before any result.
Nothing here is used by the live forecast.

## What was wrong

- Word counts lost their thousands digit when the comma was damaged ("8, 796
  words" read as 796): at least 165 of 282 training petitions held at under 1,000.
- Petitions with no searchable text (scans, letter-spaced files) were recorded as
  arguing no split and no dissent below.
- Common wording was missed: "split amongst the circuits", "split of authority",
  "Judge Reyna dissented. Pet. App. 12a".

The new wording was drawn from petitions in the OT2022-24 text cache, outcomes unseen.

## Reader check

On petitions outside that cache: a random sample, outcomes hidden, read by hand
for whether the petition argues a split and whether it reports a dissent below.
Old and new readers are compared with that reading.

## Versions

| Version | Inputs (training and scoring) | Weights |
|---|---|---|
| current | old readers | as trained on them |
| fixed only | new readers when scoring | trained on old readings |
| fixed + retrained | new readers | trained on new readings |

Same petitions, features and method throughout. Models: baseline (at filing),
at-risk, GVR, and the per-conference model.

## Tests and rule

1. **OT2026**: every paid petition decided by 2026-12-24 (baseline and at-risk).
   It was used once before, to choose the training Terms; not for this question.
2. **Out-of-time**: each Term from OT2019 on, scored by a model trained on earlier
   Terms only.

The measure is log loss. As last time: recommend **fixed + retrained** for the
baseline if it has lower log loss than current on both tests. No significance is
required, since this corrects data; intervals are reported.

All the models read the same readings, so they must move together. The other models
are retrained with it unless one is worse than current out-of-time with a 95%
interval clear of zero; in that case recommend nothing until that is understood.
