# Test: does it matter whether the decision below was published?

Status: **done, 2026-12-24. Rule not met; not adopted. A second test on
OT2025 (below) failed too.** Nothing here is used by the live forecast.

## Result

No version met the rule set below. Average precision (AP) out of time (rolling
origin), change from the current model with 98.3% interval:

| Version | Baseline (at filing), 0.310 | At-risk (conference), 0.387 |
|---|---|---|
| petition | +0.0051 [-0.0075, +0.0169] | +0.0016 [-0.0136, +0.0175] |
| CourtListener | +0.0028 [-0.0058, +0.0100] | -0.0013 [-0.0098, +0.0065] |
| combined | +0.0088 [-0.0057, +0.0223] | +0.0015 [-0.0106, +0.0142] |

**But the pattern is real, and the forecast misses part of it.** Circuit petitions,
combined reading, against the current baseline forecast (leave-one-Term-out):

| Decision below | Petitions | Average forecast | Granted |
|---|---|---|---|
| published | 3,997 | 7.6% | 9.0% |
| unpublished | 3,796 | 3.1% | 1.7% |
| unclear | 917 | 2.7% | 2.4% |

- Beside the forecast, "unpublished" has a coefficient of -0.90 (SE 0.15,
  p < 0.001). Not coverage: with "has a CourtListener match" beside it,
  CourtListener's own label keeps -0.77 (SE 0.17), and the match adds 0.15 (p = 0.26).
- Baseline log loss, which scores the percentages, improved out of time by
  0.0015 of 0.129, 95% interval [0.0002, 0.0028], for the combined version.
  AUC out of time: +0.0038 [-0.0020, +0.0088]. By leave-one-Term-out, AUC and log
  loss improved for all three versions, 95% intervals excluding zero.
- Nothing clear in the at-risk model on any measure.
- AP mostly scores the top of the ranking, and this cue mostly lowers petitions
  already near the bottom. That may be why AP moved little. Log loss was not in
  the rule, or even in the list of other measures, and these are several looks at
  one dataset, so this is a reason for a fresh test, not for adoption.

Reading the petition: on the held-out half, 2,392 of 2,949 petitions were read as
one or the other, and 95.7% of those agreed with CourtListener. Some disagreements
are CourtListener's errors (17-1184, Biestek, 880 F.3d 778, is labelled unpublished). The held-out
rate was printed on both tuning rounds, but only tuning-half errors were used.
CourtListener: 6,798 looked up, 0 errors, 6,506 matched. A dry run with statuses
dealt at random showed no gain. Full output: `data-raw/published_test/evaluate.log`.

## Question

An unpublished court of appeals decision binds nobody, so it should be a poorer
candidate for review. The forecast does not know which decisions were published.
Would telling it improve the forecast, beyond what it already knows?

## The two sources

Paid petitions from the federal circuits in the training corpus, OT2017-24 (8,710).

- **petition**: its "Opinions Below" section, which says whether and where the
  decision is reported, and any "not for publication" marking in its appendix.
  Known at filing, and for nearly every petition: 204 of 213 locally saved ones
  had the section. About half of OT2017 has no petition online (electronic filing
  began that November); those stay unknown.
- **CourtListener**: the decision's status, matched on court, docket number and
  judgment date (within 3 days), as decision_below.py does. Only the 6,915
  petitions whose docket number is known to be there are looked up.

## The rules, fixed before any of this data was seen against outcomes

Each version adds one yes/no feature, "known to be unpublished", to the current
model. Published and unknown are both "no".

| Version | Unpublished if |
|---|---|
| petition (main) | the petition says so |
| CourtListener | CourtListener says so |
| combined | the petition says so, or CourtListener does where the petition is unclear |

- **Merely having a match is not a feature.** Granted petitions match CourtListener
  more often, so "published" from CourtListener alone would carry the outcome.
- The reading of the petition's text may be adjusted against CourtListener's
  status, never against grants or denials. Its agreement rate is reported.
- Models: baseline (at filing) and at-risk (in conference), scored by rolling
  origin (each Term predicted from earlier ones) and by leave-one-Term-out,
  intervals from resampling petitions.

**Adopt a version only if** it raises average precision out of time (rolling
origin) in the baseline model, with an interval excluding zero after allowing for
three versions (98.3%), and does not lower it in the at-risk model.

Also reported, but not deciding: AUC, grant rates by status, the coefficient
beside the current forecast, and whether any gain is only having a match.

**Known limit.** CourtListener is read as it stands now, not as it stood at filing.

## Running it

`.github/workflows/published-test.yml` collects the data on a push to this branch
that changes it. It waits while the nightly decision-below run is using the same
CourtListener allowance. Petition excerpts are workflow artifacts (90 days), not committed. Then:

    python .github/scripts/published_test/classify.py DIR_OF_EXCERPTS
    Rscript .github/scripts/published_test/evaluate.R

# Second test: OT2025

Status: **done, 2026-12-24. FAILED; not adopted.** The rule below was committed
(e349d1f4d25) before any OT2025 outcome was compared with publication status.

## Result

1,394 paid OT2025 petitions decided, 44 granted; 38 still pending, left out.

1. Not met. Coefficient -0.01 (SE 0.38), one-sided p = 0.49, against -0.90 in
   OT2017-24.
2. Not met. Log loss rose by 0.0007 [-0.0024, +0.0041], from 0.1053.

| Decision below | Petitions | Forecast now | With status | Granted |
|---|---|---|---|---|
| published | 507 | 45.1 | 51.1 | 25 (4.9%) |
| unpublished | 471 | 19.5 | 11.7 | 12 (2.5%) |
| unclear | 59 | 1.7 | 1.9 | 3 (5.1%) |
| not a circuit | 357 | 8.9 | 8.8 | 4 (1.1%) |

(Forecast columns are expected grants.) Unpublished decisions were still granted
half as often as published ones, but the current forecast already had that ratio
right. It was too high for both, because the Court granted fewer petitions than
usual: 44, against 61-70 in OT2017-23. The feature lowered the unpublished
forecasts to about the right level and pushed the published ones further off.

With a standard error of 0.38 this does not show the effect is zero; an effect as
large as the first test's (-0.90) lies outside the 95% interval (-0.76 to +0.75).
The at-risk model, not at issue, was no better either (log loss +0.0013).

Reader and CourtListener agreed on 93.0% of the 753 petitions both could read.
Before the test, and without looking at outcomes by status, 237 pending dockets
were refreshed and missing word counts retried (1,074 known, then 1,320). Full output:
`data-raw/published_test/evaluate_2025.log`, `results_2025.csv`.

The first test suggested the forecast is too high for unpublished decisions, a
question its rule did not ask. OT2025 played no part in that test or in training,
so it can ask it fairly.

**Set-up.** Train the baseline model on OT2017-24 twice, as it is and with "known
to be unpublished" (the combined version, reader frozen at commit 623eb11936e),
and predict every paid OT2025 petition decided by the day of the test. Petitions
still pending are left out and counted. CourtListener's status comes from the
site's own nightly lookup.

**Pass only if both hold:**

1. Beside the current model's OT2025 forecast, circuit petitions with an
   unpublished decision were granted less often than it says: a negative
   coefficient, one-sided p < 0.05.
2. Adding the feature lowers log loss over all OT2025 petitions (any amount).

If log loss rises, it **fails**. If log loss falls but (1) is not met, it is
**inconclusive**, and nothing is adopted.

**Power, from OT2019-24 only.** Resampling Terms of 1,350 petitions from the first
test's predictions, (1) is met about 61% of the time and log loss falls 82% of the
time. An interval on log loss excluding zero would be met only 18% of the time,
which is why it is not the rule. So a failure to pass is weak evidence of no effect.

A pass would support the feature in the baseline (at filing) model only. The first
test found nothing at conference, so that model is reported here but not at issue.
