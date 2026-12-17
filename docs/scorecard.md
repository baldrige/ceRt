# The Forecast Scorecard

`/scorecard/`: the site's cert-grant forecasts, written down before each
conference, held to the orders that followed. Built by `R/scorecard.R`;
reached from the landing page's section index and the "Model" breadcrumb.

| file | what it is |
| --- | --- |
| `scorecard/scorecard.json` | conference ledger rows (`cases`), pre-distribution at-filing rows (`filing`), and backtest yardsticks |
| `scorecard/index.html` | the page: masthead, prose, empty chart slots |
| `scorecard/scorecard.js` | draws everything in the browser from the JSON |

## Where the numbers come from

**Forecasts: the ledger, and only the ledger.** `cases/forecasts.json`
(`R/forecast_log.R`) is append-only and written only for conferences that have
not happened yet. Nothing else on the site records what was said in advance:

- The conference pages re-score past conferences with today's model and the
  case as it stands now. At the Sept 28, 2026 long conference, 9 of 342
  forecasts moved after the conference, one from 2.1% to 10.6%.
- Their embedded `Forecast` data column is **P(granted ever)**
  (`conference_dash.R`); P(granted here) is only inside the rendered cell.

Scored from the pages, the first two OT2026 conferences "expected" 23 grants
against 5. From the ledger, 8.4 against 5.

**First, final, and at-filing forecasts.** A conference ledger entry is a petition's *first* forecast,
often weeks ahead (a median of 49 days for the 2026 long conference). It can
trail what was learned later: 25-1131 was logged at 0.6% and granted. So each
entry also carries a `final` block, rewritten every nightly run while its
conference is ahead and frozen at `FORECAST_FINAL_CUTOFF_UTC` (noon UTC) on
conference day. The conference-morning run, at about 07:00 UTC, writes the last
one. The page scores the first forecast by default. `#final` (the switch under
the heading) scores the final one, over the conferences that have finals.

`#filing` (**At filing**) scores the petition-stage baseline model
(`cert_model_baseline.rds`) using each paid petition's earliest `src == "base"`,
`stage == "pre_dist"` entry in `cases/headline_shadow.json` (`R/cert_daily.R`),
written before the petition was ever distributed for a conference and never
backfilled. Each petition counts once and is joined to its first disposition
strictly after `scored_on` in `orders/` (or `pending` if undecided); habeas,
mandamus, prohibition and rehearing entries are left out. Conference rows also
carry `p_filing` / `filing_on` when a pre-distribution entry exists, so tooltips,
cards and grant ranks show what the model thought at filing beside the
conference forecast. The at-filing yardstick is `scorecard_filing_reference()`
(`ro.baseline.*` and `baseline.top_decile.*` from `data/model_facts.json`).

**Entries written by broken code** (`FORECAST_VOID_WINDOWS` in
`R/forecast_log.R`):
- An entry whose conference is still ahead is re-scored under the same key, and
  the numbers it replaced move into a `superseded` block.
- An entry whose conference has passed is either **voided**, so the Scorecard
  leaves it out, or, for a window marked `void_past = FALSE`, **caveated**: kept
  and scored, with the reason in a `caveat` field. A `final` block is judged on
  its own `scored_on`.

The two windows so far:
- 2026-09-16 – 09-22: the petitioner was mistyped (#192). Voided.
- 2026-09-11 – 10-20: the ledger was scored without the petition's Rule 10
  cues and word count, which the conference reports and case pages used. 26-49
  was logged at 9.3% against 17.5% published. These were coherent prospective
  forecasts made from less information, so they are caveated, not voided: 117
  first forecasts (the 9 and 16 October conferences) and the 56 finals for 16
  October. The 73 entries for 6 November are re-scored.

**Outcomes: the parsed order lists** (`orders/`, `R/orders_list.R`), so the
daily can rebuild the scorecard the day a list is released. A conference's
outcome is the first grant, GVR or denial in the orders from its date up to the
next conference; none is **carried over** (relisted, held, rescheduled, CVSG, or
only the IFP motion decided). A conference counts as **decided** once an order
*list* falls in that window. Grants can come out the afternoon of the
conference, but denials wait for the list. **Since** (the granted-ever view) is
the first disposition at any time after the conference. Habeas, mandamus,
prohibition and rehearing entries are left out.

**Case details**: caption, court below and counsel come from the conferences run's
`dist`. The daily, which has no `dist`, carries them forward from the last
`scorecard.json`, falling back to `cases/search.json` for the caption. Subjects
come from `cases/subjects.json`.

## What the page computes

Everything is scored on P(granted at this conference) against "granted at this
conference", over the latest Term with a decided conference:

- grants against expected (sum of forecasts);
- each grant's rank among its conference's logged petitions;
- AUC and Brier skill, with a bootstrap range and a plain-language verdict;
- calibration by forecast group, with Wilson intervals;
- the gains curve: grants found reading down the list in forecast order.

The yardstick is `scorecard_reference()`: the conference model's granted-here
rolling-origin backtest, all from one run so the figures agree with each other.
It is read from `data/model_facts.json`, where the trainer writes it
(`conference_oos_eval()` in `R/cert_model.R`), so a retrain moves the yardstick
with the model. Until 2026-11 it was a list of constants copied from a hand-run
table.

The ledger is not re-scored when the model changes. A Term's live record can
therefore mix forecasts from two models, held to the backtest of the newer one;
each ledger entry carries its `model_id`, and the page says when the current
model was trained.

## When it runs

- **Nightly** (`conferences.yml` → `render_conferences.R`): right after
  `append_forecasts()`, with `dist`. New ledger entries reach the On deck panel
  the same night.
- **Daily** (`daily.yml` → `build_dashboards.R`): after the order lists are
  parsed and rendered. A conference is scored the day its list is released.

Never fatal to either run. On a publish race, `publish_site.sh` keeps this
run's copy of the three files. Each is a pure function of the merged ledger and
order lists, so the next run of either workflow rebuilds it.

## Checks

`audit_site.R` §10 fails on a `final` stamped at or after noon UTC on its
conference day. §11 fails if any conference scorecard row was logged on or after
its conference, carries an outcome for a conference that is not decided, or if
any at-filing row was logged on or after its disposition. The page is in the
build-time placeholder sample, and `PALETTE_SCORECARD` is in the colour-source
check.
