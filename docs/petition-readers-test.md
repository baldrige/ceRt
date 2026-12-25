# Test: does reading petitions correctly, and retraining, improve the forecast?

Status: **done, 2026-12-24: not adopted.** The rule below was committed before any result.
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

**Result (recorded before any forecast result).** 3,140 petitions outside the cache,
from OT2024, OT2025 and OT2026.

- Split: the new reader finds about 164 more and drops 1 (an intra-circuit conflict,
  correctly). Of 30 gains read, about 29 were right.
- Dissent below: the first version found 119 more. Of 30 read, about 5 were wrong,
  mostly another case's dissent. The rule was tightened for that without looking at
  outcomes and now keeps 111; 2 or 3 of the 27 or so read gains it keeps still look
  wrong. It drops 4 the old reader had, all "affirmed by an equally divided court".
- Still missed: in 40 random petitions where neither reader finds a split, 2 or 3
  argue one ("conflicts with this Court's and other circuits' precedent"); in 40
  where neither finds a dissent, 2 had one described without an appendix cite.
- 5 petitions have almost no body text after the front matter is cut off. Left alone.

The sample that prompted the tightening is not a clean test of the tightened rule.
The readers are frozen from here.

## Amendment, before any forecast result

The site's caches hold blank word counts where a download failed (about 100 of 791
OT2026 paid petitions). A fresh copy fills them, but the old parser reads nearly all
of those too, so the gain is not the reader's. Such counts stay blank in every version.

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

## Result

Log loss, and the change from current with a 95% interval (petitions resampled).
Lower is better.

| Model, test | n | current | fixed only | fixed + retrained | change, retrained |
|---|---|---|---|---|---|
| baseline, OT2026 | 415 | 0.06903 | 0.06831 | 0.06719 | -0.00184 (-0.00532 to 0.00099) |
| **baseline, out-of-time** | 10,223 | 0.12876 | 0.12939 | 0.12897 | **+0.00021** (-0.00063 to 0.00099) |
| at-risk, OT2026 | 464 | 0.08505 | 0.08406 | 0.08373 | -0.00131 (-0.00370 to 0.00069) |
| at-risk, out-of-time | 11,767 | 0.19970 | 0.19979 | 0.19947 | -0.00023 (-0.00168 to 0.00111) |
| GVR, out-of-time | 11,767 | 0.16727 | 0.16730 | 0.16724 | -0.00003 (-0.00008 to 0.00001) |
| per-conference grant, out-of-time | 11,716 | 0.09136 | 0.09136 | 0.09135 | -0.00001 |
| per-conference GVR, out-of-time | 11,716 | 0.06819 | 0.06817 | 0.06812 | -0.00007 (-0.00017 to 0.00001) |

The baseline had to be lower on both tests and is lower on one. **By the rule: no
change.** No other model is worse with an interval clear of zero. Baseline by Term,
out-of-time: worse in OT2019-21 and OT2023, better in OT2022, OT2024 and OT2025.

The differences are all small and none of the baseline's is distinguishable from
zero. The corrected readings are more accurate; they do not make a measurably better
forecast. Full figures: `data-raw/reader_test/results.csv`.
