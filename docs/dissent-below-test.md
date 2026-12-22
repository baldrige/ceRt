# Test: can we see more dissents below?

Status: **data collection** (branch `test/cl-dissent`). Nothing here is used by the live forecast.

## Question

`dissent_below2` reads the petition PDF alone. A dissent the petition does not
mention, or that sits in a separately filed appendix (about two thirds of paid
petitions file one), is recorded as no dissent. Two sources could fill the gap:

- **appendix**: the separately filed appendices on supremecourt.gov;
- **CourtListener**: a decision's opinions, typed. Since about December 2026 its
  2020-25 decisions are split into majority, concurrence and dissent.

A sample of 223 OT2022-24 circuit petitions (87 grants, 136 denials) was
promising: CourtListener flagged 13 petitions the current cue missed, 10 of them
granted. It was small, and its rules were tuned on it.

## The test, fixed before the full data was in

Every paid petition in the training corpus, OT2017-24 (11,814; 8,710 from the
circuits). Four versions of the dissent cue:

| Version | Dissent if |
|---|---|
| current | `dissent_below2` |
| + appendix | ... or a dissent byline or contents entry in a separate appendix |
| + CourtListener | ... or a dissent in the same docket, filed before the petition was docketed |
| + both | either |

- A CourtListener "concurring in part" entry counts only if its opening says "dissent".
- **After docketing never counts**: the forecast could not have known it.
- No CourtListener match is *unknown*, not *no dissent*. Whether merely having a
  match predicts a grant is reported, since that would mean coverage, not the
  dissent, was doing the work.
- Compared on the baseline (at filing) and at-risk (in conference) models, by
  leave-one-Term-out and by rolling origin, with intervals from resampling petitions.

**Adopt a source only if** its version beats the current one on average precision
out of time (rolling origin) with an interval excluding zero in the baseline model,
and does not do worse in the at-risk one. The sample's 223 petitions are also
dropped as a check, because the idea came from them.

**Known limit.** CourtListener is being read as it stands now. A new petition's
decision may not be split into separate opinions yet when the forecast runs, so a
gain here is the most the live forecast could get until that is measured.

## Running it

`.github/workflows/dissent-test.yml` collects the data on a push to the branch
that changes it (about twelve hours, set by CourtListener's hourly limit) and
commits `data-raw/dissent_test/`. Then, locally:

    Rscript .github/scripts/dissent_test/evaluate.R
