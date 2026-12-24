# Test: does it matter whether the decision below was published?

Status: **done, 2026-12-24. Rule not met; not adopted.** Nothing here is used by the live forecast.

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
