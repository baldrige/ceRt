# Oral-argument transcripts

One page per argument at `arguments/<yyyy>/<docket>.html`: the Court's
recording with its transcript, each Justice's questioning, and the bench's
**post-argument lean** — the chance the petitioner prevails, estimated from
per-Justice questioning tone (Jev), interruptions, ideological-bloc patterns,
and Solicitor General alignment, aggregated bottom-up across the seated bench.
Linked from the Navigator's "Argument" column and from the case page's "Argued"
line, and syndicated as a chaptered podcast feed at `arguments/podcast.xml`.

## How it is published

**The day of the argument** (`daily.yml`, `build_dashboards.R`): the daily reads
the current Term's transcript feed, parses any transcript the site lacks,
fetches its docket by name, scores newly parsed arguments incrementally with
Jev (`refresh_lean_scores()`, non-fatal if `TYPESAFE_API_KEY` is unset), writes
just those argument pages (`render_argument_readers(only_keys = ...)`) along
with `arguments/recent.json` and `arguments/leans.json`, and
-- in a `daily.yml` step **after the publish**, on the build step's
`new_args` output -- dispatches `align-arguments.yml` so the line times and
podcast episode follow within the hour. (It used to dispatch from inside the
build, which raced the publish: on 6 Oct 2026 the aligner checked gh-pages
before 25-498 was pushed, found "Transcripts waiting: 0", and the argument
waited for the schedule.) The homepage's **Recent arguments** panel
(`arguments_panel()`, `R/page_style.R`) reads `recent.json`: arguments of the
last three weeks, with advocates, the lean and a "Listen and read" link. The
Court posts a transcript the afternoon of the argument, so the 20:33 UTC daily
(or a Hermes-triggered one) carries it. What waits for the nightly conferences
run (06:00 UTC): the Term chart on the Term's *other* argument pages, and the
Navigator's link.

**Re-posted transcripts.** The Court replaces a transcript with a corrected
one under a new file name -- all three of OT2026's first week (25-170, 25-735,
25-498) within a day or two. `update_transcripts()` treats a listed URL that
differs from the index's as stale and parses it again; the JSON is rewritten
without line times, so the aligner re-times it, and the daily renders the
page again (it reports every key it wrote, new or re-posted). The court
watcher keys the transcript feed on docket *and* file name for the same
reason. Every OT2017-OT2025 URL matched the feeds when this was added, so it
re-reads nothing old.

**The argument's date** is the feed's posting date -- the day of argument --
unless the Court's argument calendar (`arguments/calendar.json`) lists the
docket in that Term, in which case the calendar's date wins
(`render_argument_readers()`, written back to the index and the transcript
JSON, and the page re-rendered). The feed is not always right: OT2026's first
transcript (Suncor, 25-170, argued 5 Oct 2026) went into the feed's empty
placeholder item and kept its date, 4 Aug, so the page read "argued August 4"
and the homepage's three-week window dropped it. Older Terms are outside the
calendar manifest and keep the feed's date, which was right for them.

**Every night** (weekly until 2026-10-06), the full build — `conferences.yml`, in `render_arguments.R`,
before the Navigator and the docket pages (both link the result):

1. **`update_transcripts()`** (`R/argument_transcript.R`) reads the Court's
   transcript feeds for OT2017 on, downloads each transcript the site lacks —
   newest first, `TRANSCRIPTS_MAX_NEW` a run (default 150, so the back-catalogue
   fills over four runs) — parses it, and writes `arguments/<yyyy>/<docket>.json`
   plus the index `arguments/transcripts.json`. The PDFs are not kept. Bump
   `TX_PARSER_VERSION` to re-parse everything after a parser change.
2. **`refresh_lean_scores()`** (`R/argument_lean.R` →
   `.github/scripts/argument_lean/score_site.py`) scores any newly parsed or
   modified transcript with `typesafe:jev-1.13.0`, writing per-Justice
   anonymized questioning-stance scores into `arguments/lean_scores.json`
   (keyed by transcript hash and `model|DEFS`, so unchanged arguments are
   skipped; never fatal when `TYPESAFE_API_KEY` is absent). For a full
   backfill or rubric/model bump, dispatch `argument-lean-scores.yml` (~550
   arguments finish in under a minute).
3. **`render_argument_readers()`** (`R/argument_reader.R`, template `r6`)
   writes every page, the shared `arguments/reader.js`, `arguments/readers.json`
   (docket → page), `arguments/recent.json`, and `arguments/leans.json`
   (case-level and per-Justice leans plus questioning totals, consumed by the
   podcast builder). Each argument's seated panel comes from `term_court()`
   filtered to the argument date (so transition Terms such as OT2018, OT2020,
   and OT2021 use the exact Justices seated that day). Each argument's judgment
   is cached in the index once known; one the run's dockets do not carry is
   fetched by name (`fetch_judgment()`, `JUDGMENTS_MAX_FETCH` a run, default
   120) — an OT2017 case docketed in 2015, or a decision since the last range
   fetch. The Justices' votes come from the Justices section's
   `justices/lineups.json`.
4. The lean is scored with the coefficients in **`data/argument_lean.json`**
   (`R/argument_lean.R`, `version: "v3"`), which `train_argument_lean.R`
   writes. Retrain after a Term's decisions are in: `transcript_parse.R` →
   `transcript_backtest.R` → backfill `data-raw/argument_lean_jev.json` (or
   copy `arguments/lean_scores.json`) → `train_argument_lean.R`, then commit
   the JSON. Its stored leave-one-Term-out figures are what the page quotes.
5. **`.github/scripts/build_podcast.py`** refreshes `arguments/podcast.xml`,
   per-episode JSON chapters, and synchronized WebVTT transcripts (also run at
   the end of `align-arguments.yml`, so new episodes publish as soon as line
   timing finishes).

Page details:

- The Term chart sorts each argument by its disposition (`argument_disposition()`):
  petitioner won, respondent won, **dismissed** (a DIG — disposed of, no
  winner), or awaiting decision; original actions are not plotted.
- A playback-speed control (1×–2×) sets the audio's own `playbackRate`, so the
  follow-along keeps step at any speed; the choice is remembered in the browser.
- The lean, bench table and Term chart are in the HTML; only the transcript and
  player need script (`reader.js` fetches the JSON beside the page).
- The audio is the Court's own MP3, played in place:
  `supremecourt.gov/media/audio/mp3files/<docket>.mp3` for a docket's first
  argument, `<docket>_2.mp3` for its second (24-109 is OT2024, 24-109_2 is
  Louisiana v. Callais reargued in OT2025), and `<n>-Orig.mp3` for an original
  action (141-Orig, not the API's 22O141). `argument_mp3()` in R and
  `mp3_url()` in the aligner hold the same rule. Two exceptions the rule cannot
  see: a case first argued before OT2017 (the count starts there), and the
  Court's older naming for OT2017–OT2018 reargued cases, `<docket>rearg.mp3`
  (15-1204, 15-1498, 17-647). When an argument fails to match, the aligner tries
  the docket's other recordings (`_2`, `_3`, `rearg`) and records the one that
  matched in `align.url`; the page plays that one.
- **Line times come from the recording** once `align-arguments.yml` has run on
  the argument (below); until then they are an even-rate estimate, marked "≈"
  and labelled as estimated. The estimate ran 15–28 s *ahead* of the audio in
  Slaughter's first six minutes and varied turn to turn — back-and-forth
  questioning carries more pause per word than a prepared opening — so no single
  correction fixes it.

## Timing each line to the recording

`align-arguments.yml` (every six hours; `.github/scripts/align_arguments.py`):

1. **Plan** counts transcripts not yet aligned under `ALIGN_VERSION`. Empty
   queue, and the run ends there.
2. **Four shards** each take up to `per_shard` arguments (default 12) within a
   `budget` of minutes (default 150): current and previous Terms first, then
   back through the catalogue, newest argument first. Each downloads the
   Court's MP3, runs `faster-whisper` (`tiny.en`, int8, CPU) for word
   timestamps, and matches them to the transcript:
   - **anchors**: four-word phrases that occur exactly once in both texts,
     kept only where they run forward in both (longest increasing chain), so a
     repeated phrase cannot pull the clock backwards;
   - **gaps** between consecutive anchors matched word by word;
   - every transcript word then gets a time by interpolation between matched
     words, and each turn's start is its first word's time.
   Slaughter (2.5 h): 91% of transcript words matched, last line at 9,026 s of a
   9,030 s recording, Justice Thomas's first question within 0.1 s of a
   separate check; 4.5 min of CPU on a desktop. The recognised text is never
   published — it is used only to anchor the Court's own words to the clock.
3. **Publish** writes the aligned JSON (`turns[].t`, plus `align`:
   `{v, ok, model, matched, duration}`) to gh-pages. Below 30% matched the
   argument is marked `ok: false` and not retried until `ALIGN_VERSION` is
   bumped. An argument with **no recording to download** — the daily
   dispatches the aligner the moment it publishes a transcript, and the MP3
   may not be up yet — is left unwritten, so the next run tries again, for
   `AWAIT_AUDIO_DAYS` (14) after its transcript was posted; only after that is
   a missing recording failed. Before this, a run that beat the MP3 marked the
   argument failed against the right URL with its alternatives tried, which
   the queue never revisits.

Two lessons from the first full pass (426 of 437 aligned, 2026-10-02):

- **The MP3 name.** The first version used the bare docket number for every
  argument, so the six original actions (files are `<n>-Orig.mp3`) matched 0%
  and the Callais reargument was matched against the OT2024 recording (3%).
  With the names above, both align at 91%.
- **Telephone audio.** The four OT2020 failures (18-1259, 19-351, 19-422,
  19-547, 22–27% matched) were the silence filter: it discarded much of the
  remote-argument audio as non-speech — 19-351 kept 4,065 words of 14,082.
  An argument under 80% matched is transcribed again without the filter and the
  better result kept (19-351: 89%). `align.vad` records which. The threshold was
  60% at first, so about 60 telephone arguments (May 2020 and OT2020) aligned at
  32-80% with the filter on and were never retried; they are re-queued (no
  `align.vad`, under 80%), and 19-783 went from 32% to 91%.

A failed argument is re-queued when the recording it was tried against
(`align.url`) is not the one the current rules would use, so a naming fix
retries the failures without re-running the aligned. A parser bump (`TX_PARSER_VERSION`) rewrites
the JSON without times, and the next alignment run re-times it.
- Case pages carry the link because `readers[[dkt]]` is in their render key, so
  a case page re-renders the run its argument page first appears -- provided
  that run renders the docket at all. The nightly conferences run does; the daily now renders
  each new argument's dockets straight after their argument pages
  (`build_dashboards.R`). Before that, a docket outside the daily's trailing
  fetch kept no link until the weekly (25-170 and 25-735, 5 Oct 2026).

## Podcast feed

`.github/scripts/build_podcast.py` (Python 3 stdlib only, zero external
dependencies) syndicates the most recent aligned arguments (default 100) from
`arguments/<yyyy>/<dkt>.json` without installing R, so both
`align-arguments.yml` (within an hour of a new argument, or on manual dispatch
with `refresh_podcast: true`) and `conferences.yml` keep it current:

- **`arguments/podcast.xml`** — RSS 2.0 feed with iTunes, Podcasting 2.0
  (`<podcast:chapters>`, `<podcast:transcript>`), and inline Podlove Simple
  Chapters (`<psc:chapters>`) pointing directly at the Court's MP3 enclosures
  (byte sizes recorded in `align.bytes` by `align_arguments.py` and cached in
  `arguments/podcast_enclosures.json`).
- **`arguments/<yyyy>/<dkt>.chapters.json`** — Podcasting 2.0 JSON chapters
  marking Opening, Petitioner, Amicus, Respondent, and Rebuttal segments.
- **`arguments/<yyyy>/<dkt>.vtt`** — synchronized WebVTT transcript with
  `<v Speaker>` cues from the aligned turn timestamps.
- **`arguments/podcast-cover.png`** — 3000×3000 RGB cover generated by
  `docs/make_podcast_cover.R` and committed at repo root as `podcast-cover.png`.
- **Episode show notes** (`<description>` and `<content:encoded>`):
  - **Question presented:** extracted from `arguments/qp_cache.json` (falling
    back to `conferences/` and `dashboards/qp_cache.json`) using a Python port
    of `R/qp_extract.R`'s `qp_line()` with no mid-sentence character cutoff, so
    background preambles are stripped while the operative question stays intact.
  - **Bench lean statistics:** read from `arguments/leans.json` (with a fallback
    parser over the rendered `arguments/<yyyy>/<dkt>.html`), showing the v2
    petitioner lean vs. historical base rate, bench split, questioning word/turn
    split, and per-Justice lean breakdown grouped by side.
  - **Clickable chapters** (`mm:ss — Segment`) plus links to the interactive
    reader and case docket page.

## The research scripts

- **`R/argument_transcript.R`** — finds each Term's transcript PDFs (the Court's
  transcript RSS feed via `fetch_media_feed()`, the index scrape as fallback),
  downloads them paced, and parses one into speaker turns: who spoke, in which
  advocate's segment, how many words. `tx_bench()` sums the Justices' turns and
  words by side.
- **`.github/scripts/transcript_parse.R`** downloads and parses OT2017–OT2025 and
  prints a parse-quality report. **`.github/scripts/transcript_backtest.R`**
  backtests the bench's questioning against outcomes. Both write only to
  gitignored `data-raw/` files.

## How the parser reads a transcript

The Heritage Reporting layout is stable from OT2017 through OT2025: numbered
body lines 1–25 per page (page numbers and furniture are unnumbered, so keeping
only numbered lines drops them), the body opens at `P R O C E E D I N G S` and
closes at `(Whereupon ... submitted.)`, after which comes a word index.

- **Speaker labels** are capitals ending in a colon (`JUSTICE KAGAN:`,
  `GENERAL PRELOGAR:`, `MR. DUPREE:`). Matching is case-sensitive so that
  "Mr. Chief Justice, and may it please the Court:" stays speech.
- **Segments** open at `ORAL ARGUMENT OF …` / `REBUTTAL ARGUMENT OF …`, which
  run on in capitals ("ON BEHALF OF THE PETITIONERS", "FOR THE UNITED STATES, AS
  AMICUS CURIAE, SUPPORTING RESPONDENTS"). Every Justice turn in a segment is
  counted as directed at that segment's side.
- **Side rules** (`tx_header_side()`): support beats party ("respondents
  supporting petitioners" is the petitioner's side); "in support of the judgment
  below" / "affirmance" is the respondent's; applicants are the applicant
  (petitioner) side. An amicus supporting neither party counts for neither side.
- **A header that names a party, not a role** ("on behalf of the Federal
  parties", "... of Michelle Cochran") is placed by `R/argument_sides.R`, below.

### Sides when the header names no role

26 of 552 arguments have one. The parser used to fall back on lectern order —
first to argue is the petitioner, everyone after the respondent — and about 14
came out wrong: in a consolidated argument the first to argue is the petitioner
of *some* docket, not necessarily the page's (24-1287 Learning Resources v.
Trump: the Solicitor General went first as 25-250's petitioner, so the page
counted the government as its petitioner), and with several parties a side,
"everyone after the first" put the House against California and Smith & Nephew
against the United States.

`resolve_argument_sides()` now places them, at render time and in the backtest:

1. **Title parties** of the docket and its consolidated companions (the JSON's
   "Vide" links): the page's docket fixes the frame, and a companion joins it
   through a title party already placed (the President is 25-250's petitioner
   and 24-1287's respondent, so 25-250's respondent is on 24-1287's petitioner
   side). Not the full party lists: they record formal roles, not alignment —
   24-1287 lists the States among its respondents, beside the President they
   sued.
2. Each header's party matched to a placed party by **name**, **initials**
   ("FCC") or **class** (federal, State, tribal, private).
3. **Argument order** for the rest: each side argues as a block, so the side
   changes once along the parties' segments. An advocate after the second block
   begins is in it; one with only a single side in view before them is the
   other side; one exactly at the boundary is ambiguous.
4. A rebuttal takes its advocate's side.

Anything still unplaced — the House in California v. Texas, an advocate in ZF
Automotive whose header names no one — leaves the argument without a lean.
Resolved sides are cached in the transcript index (`sides_v`, `SIDES_RULES`) and
written back into the transcript JSON, so the page's segment labels agree with
its lean.

Gotchas found on the way, each now handled:

- **"Mc" names.** `MR. McCONNELL:` and `ORAL ARGUMENT OF S. MICHAEL McCOLLOCH`
  fail a capitals test, which silently folded 22-859's entire respondent
  argument into the petitioner's. Name prefixes (`Mc`, `Mac`, `De`, …) are raised
  before matching.
- **Reporter typos** in Justice labels (`SOTOYMAYOR`, `CHIEF JUSTICE ROBERT`) are
  snapped to the roster by edit distance ≤ 2.
- **"IN SUPPORT OF"** is as common as "SUPPORTING" in amicus headers.

Quality, OT2017–OT2025 (552 transcripts): all parse; 551 identify both sides;
1–3% of Justice turns per Term fall in no side's segment, almost all of them
neutral-amicus segments, which is correct. The exceptions are a handful of
consolidated arguments where both parties are styled petitioners (e.g. 19-422).

## Does the questioning predict the outcome?

Outcome: the lead docket's judgment entry (`judgment_of()`, `JUDGMENT_RULES`) —
reversed or vacated, in whole or in part, is a petitioner win, affirmed a loss,
a dismissal no outcome; an argued application's "granted / denied by the Court" (or "referred to the
Court are granted") counts as its applicant's win or loss; an original action
has no petitioner or respondent and is left out. 528 of 552 argued cases have one; 71% are
petitioner wins. (Rules `j2`, 2026-10-01: the first version read only capitals,
missing "Judgment is affirmed", and took a respondent's *motion* to dismiss as
improvidently granted for a DIG; refitting on the corrected outcomes moved every
figure below by under a point.) Per-Justice votes come from the
published `justices/lineups.json` through `decision_votes()`. Every fit is
**leave-one-Term-out**, so no Term's outcomes inform its own forecast.

### Case level (n = 510, OT2017–OT2025, leave-one-Term-out)

| model | accuracy | Brier | AUC |
| --- | --- | --- | --- |
| petitioner always wins | 70.4% | 0.2097 | 0.500 |
| raw rule: side with more Justice **turns** loses | 54.6% | — | — |
| raw rule: side with more Justice **words** loses | 56.8% | — | — |
| v1: logistic on log(resp/pet) turns and words | 72.0% | 0.197 | 0.635 |
| v2: Jev stance + bloc + SG + cuts → Platt `P(≥5)` | 77.1% | 0.1704 | 0.766 |
| v3 fallback (zero-API): bloc + SG + cues + length → correlated probit | 73.7% | 0.1723 | 0.753 |
| **v3 full: + skepticism + length + `b1_sd` + shrunk slopes → correlated probit** | **77.8%** | **0.1619** | **0.781** |

- **v1** fit a separate aggregate logistic regression on case-level word and
  turn ratios (words carried the signal, turns n.s.). Because the base rate is
  ~70.5%, it rarely flipped a call and achieved 0.635 AUC.
- **v2** switched to bottom-up aggregation via independent Poisson-binomial
  `pbinom_majority()` plus Platt calibration. Residual diagnostics showed a
  strong within-case, block-structured cross-Justice residual correlation
  (`ICC = 0.484`: mean `r = 0.61` within the conservative bloc, `0.73` within
  the liberal bloc, `0.34` cross-bloc), which made independent `P(≥5)`
  overconfident.
- **v3** (shipped 2026-12-07) replaces independent `pbinom_majority()` + Platt
  with an exact deterministic **hierarchical correlated-probit** aggregator
  (`correlated_majority()` via 15-node Gauss-Hermite quadrature over latent
  case + bloc factors matching the observed residual covariance:
  `rho_cons = 0.717`, `rho_lib = 0.872`, `rho_cross = 0.381`). It is naturally
  calibrated without Platt compression and cuts case Brier from `0.1704` to
  `0.1619` while raising case AUC from `0.766` to `0.781`.

### Justice level (4,408 votes, OT2017–OT2025, leave-one-Term-out)

| model | accuracy | Brier | AUC |
| --- | --- | --- | --- |
| Justice's own petitioner rate | 63.4% | 0.2319 | — |
| v1: + own imbalance + bench imbalance | 67.5% | 0.208 | 0.696 |
| v2: Jev stance + bloc peers + SG + cuts + bloc words | 75.0% | 0.1710 | 0.801 |
| v3 fallback (zero-API): bloc words + SG + cuts + skepticism + length | 73.7% | 0.1757 | 0.789 |
| **v3 full: + skepticism + length + `b1_sd` + shrunk per-Justice slopes** | **76.0%** | **0.1654** | **0.813** |

- **Per-Justice questioning stance (`b1_score`, `b1_slope_offset`,
  `b1_own_peers`, `b1_opp_bloc`, `b1_sd`):**
  `.github/scripts/argument_lean/score_site.py` sends each speaking Justice's
  anonymized questioning turns (advocate names stripped, party captions omitted)
  grouped into petitioner vs. respondent phases to `typesafe:jev-1.13.0` on a
  5-level stance rubric (`-2` strongly favors respondent through `+2` strongly
  favors petitioner), converted to an expected score from Jev's calibrated class
  probabilities. Memorization checks on OT2024–OT2025 confirmed that isolated
  single-turn scoring matched full-Justice AUC (0.850) and post-cutoff OT2025
  scored higher than pre-cutoff OT2024 (0.873 Justice AUC / 0.880 Case AUC).
  In v3, L2-shrunk per-Justice `b1_score` slope offsets (`lambda = 15`) capture
  style differences — transparent questioners (Jackson `0.70`, Gorsuch `0.53`,
  Thomas `0.50`) get higher weight while devil's-advocate questioners (Roberts
  `0.14`, Kavanaugh `0.18`) get tempered weight, with unseen future Justices
  shrinking cleanly to the global slope (`0.36`). Cross-bench tone dispersion
  (`b1_sd`) captures polarization (`z = -7.4`).
- **Structural & behavioral features:** Solicitor General net alignment
  (`argument_sg_net()`, `+1` supporting petitioner, `-1` supporting respondent,
  `0` neutral/absent), mid-sentence advocate interruptions (`--`, `j_lcut`),
  skepticism phrases (`j_lsk`, `z = +3.8` even alongside Jev), centered log
  argument length (`log_words_c`, `z = +8.0` — short, quiet arguments tend to
  affirm), and ideological-bloc log word ratios (`lw_own_bloc`, `lw_opp_bloc`),
  plus a per-Justice intercept. Including silent seated Justices via
  `term_court()` (filtered to the argument date) lets bloc peers and SG
  alignment inform silent Justices rather than dropping them from the panel.
- **Graceful fallback:** when `arguments/lean_scores.json` has no entry for an
  argument (e.g., if `TYPESAFE_API_KEY` is unavailable), `justice_leans()`
  automatically falls back to `justice_fallback` + `panel_fallback` (the
  zero-API Option A model: 73.7% Justice / 73.7% Case accuracy, `0.1723` case
  Brier), and retains the v1 coefficients for minimal inputs.

### Reading

With v3, the signal is strong at both the Justice level (0.813 AUC, 76.0%
accuracy, Brier 0.1654 vs. 0.2319 baseline) and the case level (0.781 AUC,
77.8% accuracy, Brier 0.1619 vs. 0.2097 baseline), and spreads cleanly across
petitioner and respondent wins. It remains an estimate — not a prediction about
any single case — and is always shown as a probability beside the historical
petitioner win rate.

Open: whether the post-OT2021 seriatim questioning round carries a distinct
signal from the free-for-all phase; incorporating merits-brief / lower-court
ideological priors alongside argument questioning.
