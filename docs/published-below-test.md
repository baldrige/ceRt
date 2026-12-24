# Test: does it matter whether the decision below was published?

Status: **collecting data** (started 2026-12-23). Nothing here is used by the live forecast.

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
CourtListener allowance. Petition excerpts are workflow artifacts, not committed.
