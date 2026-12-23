# Test: can we see more dissents below?

Status: **done, 2026-12-23. Not adopted.** Nothing here is used by the live forecast.

## Result

Neither source met the rule set below. Average precision (AP) out of time
(rolling origin), change from the current cue with 95% interval:

| Version | Baseline (at filing) | Baseline, sample removed | At-risk (conference) |
|---|---|---|---|
| current cue | 0.310 | 0.280 | 0.387 |
| + appendix | -0.0013 [-0.0047, +0.0023] | -0.0022 [-0.0056, +0.0014] | -0.0014 [-0.0064, +0.0032] |
| + CourtListener | +0.0007 [-0.0031, +0.0048] | -0.0006 [-0.0051, +0.0040] | +0.0019 [-0.0036, +0.0077] |
| + both | -0.0004 [-0.0045, +0.0038] | -0.0014 [-0.0058, +0.0033] | +0.0015 [-0.0037, +0.0067] |

CourtListener's baseline AUC did rise by 0.0017 [0.0001, 0.0034] (0.884 to
0.886), but the rule was AP, the gain is tiny, it shrinks to 0.0012
[-0.0006, 0.0030] without the sample, and it is one of many intervals here.

The missed dissents are real, but they add little the forecast lacks:

| Version | Grants flagged (of 498) | Denials flagged (of 11,316) | Newly flagged: grants / denials |
|---|---|---|---|
| current | 172 | 1,124 | |
| + appendix | 188 | 1,371 | 16 / 247 |
| + CourtListener | 197 | 1,377 | 25 / 253 |
| + both | 204 | 1,537 | 32 / 413 |

- CourtListener's newly flagged petitions were granted 9.0% of the time (25 of
  278), against 3.0% of unflagged ones. But the other cues already rate many of
  them higher: beside the forecast their coefficient is 0.37 (SE 0.24, p = 0.13);
  for the appendix's, 0.21 (SE 0.32, p = 0.52).
- **Having a CourtListener match at all predicts a grant** (0.50, p = 0.005), so
  part of any apparent gain is coverage, not the dissent. The sample missed this.
- The sample's "10 of 13 granted" came from a sample that was one third grants
  by design; the corpus is 4%.

Coverage: all 8,707 circuit petitions with a usable docket number looked up, 0
errors, 6,915 (79%) on CourtListener; 7,649 of 7,767 separate appendices had
readable text. Full output: `data-raw/dissent_test/evaluate.log`, `results.csv`.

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
