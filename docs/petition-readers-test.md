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
