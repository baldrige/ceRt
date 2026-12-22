# Workflows (`.github/workflows/`)

Every page on **supremecourt.report** is pre-rendered and committed to the
`gh-pages` branch by a GitHub Actions workflow — there is no server. This file
inventories those workflows: what triggers each one, whether it **updates data**,
whether it **updates the public site**, and exactly **which pages** it owns.

## Reading the two columns: "data" vs. "public pages"

"Updates data" and "updates public pages" are independent, and *several jobs do
one without the other*. Keep three destinations distinct:

| kind of write | where it lands | public? |
| --- | --- | --- |
| Rendered HTML / site caches | **`gh-pages`** branch (`./site`) | **Yes** — this is the live site |
| Model inputs / refresh layers | **`main`** branch (`data-raw/*.rds`, `data-raw/*.json`) | No — consumed by later renders |
| Per-term fetch snapshots | **ephemeral Actions artifacts** (`cases-<term>.rds`, 3–5 day retention) | No — transient build inputs, never committed |

So "fetches from supremecourt.gov" ≠ "changes the site." A QP backfill commits a
JSON *cache* to `gh-pages` but renders no HTML; an enrichment job commits training
data to `main`; a probe writes nothing at all. Only a job that renders HTML into
`gh-pages` changes what a visitor sees — and even then, only on its next run.

## Scheduled runs — the only truly automated ones

**Since 2026-09-29 the schedules are kept by AWS, not GitHub.** GitHub's cron
started the daily 2.5-5 hours late (the 00:33 UTC slot ran around 05:00-06:00),
while a `workflow_dispatch` starts within seconds. So `aws/scheduler.yaml` (an
EventBridge Scheduler + Lambda stack; setup in **[aws/README.md](../aws/README.md)**)
dispatches `daily.yml`, `conferences.yml` and `audit-site.yml` at the cron times
below, and runs the **court watcher** (`aws/watcher/watcher.py`, uploaded to the
Lambda by hand from the zip `deploy-watcher.yml` builds): every minute in Court hours it reads the order lists
page, the slip-opinion and argument feeds, the opinions-relating-to-orders page
and the Hermes feed, dispatches `daily.yml` for anything new, re-dispatches
until a daily that started after it has succeeded, and emails if none has after
45 minutes. A new opinion PDF first waits for its docket: the site builds a
decision from the docket entry, and the Court's docket JSON can trail the slip
feed by hours or days (26A476, 14 Oct 2026: three green dailies published
nothing), so the watcher polls `/RSS/Cases/JSON/<docket>.json` and counts the
event ready only once it has an entry from that day -- for up to 96 hours,
without alerting on the Court's lag. It replaced `watch-court.yml` (Hermes only), which is **disabled**
(`gh workflow enable watch-court.yml` restores it). The
GitHub crons below stay as a fallback: the function never dispatches a workflow
that is already queued or running (a GitHub cron that fires hours late, after
AWS's run has finished, does run a second daily -- runner minutes, nothing
else). First on-time run: the 16:33 UTC daily of 2026-09-29, at 16:33:24.

Four workflows run on a schedule with no human involved. The first two cover the
whole site, partitioned so they never fight over the same paths; the third only adds line times to the argument transcripts.

| workflow | schedule (cron is **UTC**) | data | public pages |
| --- | --- | --- | --- |
| **`daily.yml`** | 3×/day: `33 0`, `33 16`, `33 20` (00:33 / 16:33 / 20:33 UTC — the ET-anchored two ≈ 12:33pm & 4:33pm ET) | **Yes** — incremental fetch | **Yes** — dashboards, recent cases, landing, applications (rebuilt from the nightly's snapshot) |
| **`conferences.yml`** | Nightly `0 6 * * *` (**06:00 UTC**), year-round (weekly on Mondays until 2026-10-06) | **Yes** — full-term fetch | **Yes** — conferences, relists, applications, arguments, funnel, counsel (+ amicus) |
| **`align-arguments.yml`** | Every 6 h, `17 */6 * * *` (GitHub cron; lateness costs nothing here) | **Yes** — line times in `arguments/<yyyy>/*.json` | **Indirectly** — the argument pages' players read them. An empty queue ends the run after the plan job (~1 min). See **[argument-transcripts.md](argument-transcripts.md)** |
| **`decision-below.yml`** | Daily, `47 2 * * *` (GitHub cron; lateness costs nothing here) | **Yes** — CourtListener matches → `cases/below.json`, `cases/below/` (needs the `COURTLISTENER_TOKEN` secret) | **Indirectly** — case pages load the link at read time. See **[decision-below.md](decision-below.md)** |
| **`deploy-watcher.yml`** | Push to `main` touching `aws/watcher/**`; manual | **No** | **No** — tests `aws/watcher/watcher.py` and builds `watcher-lambda.zip` (a 90-day artifact) to upload in the Lambda console. Deploys it too only if `AWS_DEPLOY_ROLE_ARN` is set -- not possible in this account, whose AWS Organization denies GitHub's OIDC provider |
| **`pages-retry.yml`** | On each completion of GitHub's own `pages-build-deployment`, plus every 10 min (`*/10 * * * *`) as a backstop | **No** | **Indirectly** — if the newest deploy of the gh-pages tip failed and none is in flight, pushes a fast-forward empty commit on `gh-pages` (identical tree, fresh commit SHA) so Pages allocates a new deployment ID; gives up loudly after 3 failed deploys of one tree. See below |
| **`watch-court.yml`** — *disabled; replaced by the AWS watcher above* | A self-dispatching **chain**: each run polls for ~5h45m, then starts the next; the cron (`7,22,37,52 * * * *`) is only the restart floor | **No** — reads a 1 KB feed | **Indirectly** — dispatches `daily.yml` when the Court's Hermes transfer feed changes |

**A pushed commit is not a published page.** GitHub serves gh-pages through
its own `pages-build-deployment` run, and that run's deploy job sometimes
times out on GitHub's side ("Timeout reached, aborting!"), leaving the commit
unserved until something else pushes -- three times between 6 and 9 Nov 2026,
one of which held the 9 Nov order list off the site for ~35 minutes after the
watcher and the daily had both done their part (the watcher counts an event
done when a daily succeeds; it cannot see the deploy).

**Why retrying the same SHA fails when Pages wedges.** GitHub Pages keys each
deployment by commit SHA (`pages_build_version` / `ID: <sha>`). When a deploy
hangs on an empty `Current status:` and hits the 10-minute timeout, calling
`POST /repos/{repo}/pages/builds` on that **same** commit SHA keeps hitting the
same wedged deployment ID and timing out again — observed four times in a row
on `gh-pages` commit `2925b137` (9 Dec 2026), whereas the very next fresh
commit SHA progressed straight through `deployment_in_progress` →
`syncing_files` and deployed in ~2 minutes. `pages-retry.yml` therefore watches
the deploys for every publisher at once and, on failure, creates an empty
fast-forward commit via the Git Data API (same `tree` SHA, new commit SHA,
`force: false` so a concurrent publisher push wins cleanly) and falls back to
`POST /pages/builds` on the new tip if the ref update does not fire Pages
within 15 seconds. Retries are capped at `MAX_FAILS = 3` across all consecutive
commits sharing the same `tree` SHA. If manual recovery is ever needed after it
gives up, push a new `gh-pages` commit (or dispatch `daily.yml`) rather than
retrying `POST /pages/builds` on the wedged SHA.

The daily also has a fourth cron, Mondays at 14:03 UTC, after the 9:30 ET
order list. `watch-court.yml` (`.github/scripts/court_watch.py`) fingerprints
the Court's `/rss/hermes_transfer.xml` every five minutes and dispatches
the daily on a change, at most once per 10 minutes and never while a daily is
queued or running (a change seen during either wait is retried next poll); the last fingerprint rides in the Actions cache and is
written after every poll. It began as a fifteen-minute cron; GitHub honoured
16 of its first 177 slots (median gap 126 minutes), so each run now stays up
for just under GitHub's six-hour job cap, polling from inside the job, and
dispatches its own successor before exiting. A cron-started run that finds a
watcher already in progress exits at once. See **[data-sources.md](data-sources.md)**.

### `daily.yml`

- **Data:** live *incremental* fetch (`get_scotus_update`) of the **current term
  only** — the trailing ~50 dockets of each bucket (paid / IFP / applications).
  Fetched cases live in memory for the render; **no `.rds` is committed**. It does
  persist on-site caches to `gh-pages`: `cases/.manifest.json` (content-hash
  manifest, merged), `cases/search.json` (docket→caption index), and
  `dashboards/petition_signals_cache.json` (Rule 10 signals, capped
  `PET_SIG_MAX_NEW=400`/run) and `dashboards/word_counts_cache.json` (the
  certified word count from each petition's Rule 33.1(h) certificate, capped
  `WORD_COUNT_MAX_NEW=400`/run). Loads the cert model read-only; **no retrain**.
- **Public pages:** `dashboards/` (per-day dashboards + section index),
  **`cases/<docket>.html`** for current-term dockets just fetched (incremental),
  the landing **`index.html`**, `methods.html` (copied from `docs/`),
  `analytics.js`, and `CNAME`. **Does not** touch `conferences/`, `arguments/`, or
  `funnel/` — those are preserved from the checkout and merely linked.
- **Also the site-wide syndication files:** `feed.xml`, `grants.xml`,
  `sitemap.xml` + `sitemap-*.xml`, and `robots.txt` (see
  [Feeds and sitemaps](#feeds-and-sitemaps) below). These *enumerate* the whole
  site including sections the daily does not render, which is fine because they
  read the gh-pages checkout, not the render output.
- **No analytics.** The landing page's Most-Read Cases panel, which read the
  `GA4_PROPERTY_ID` / `GA4_SA_KEY` secrets, was removed on 2026-11-12; the daily
  no longer passes them. `R/site_analytics.R` and `most_read_panel()` remain,
  unused, with the publishing floor that gated the panel documented in them.
- **New oral arguments, same day:** reads the current Term's transcript feed,
  parses any new transcript, writes its argument page and
  `arguments/recent.json` (the landing page's **Recent arguments** panel), and
  dispatches `align-arguments.yml` (hence `actions: write` and `GH_TOKEN`). See
  **[argument-transcripts.md](argument-transcripts.md)**.
- **The Court's order lists:** reads `/orders/ordersofthecourt/NN` for the
  current and prior Term (two requests), downloads and parses only the PDFs
  `orders/orders.json` does not hold, renders `orders/`, and puts a "Latest
  orders" panel on the landing page. Dispatch inputs `orders_terms` /
  `orders_max_new` backfill older Terms. Never fatal. See
  **[order-lists.md](order-lists.md)**.
- **Guard:** `fetch_is_degraded(tol=0.1)` — if >10% of dockets were lost to
  throttling it `quit(0)`s and publishes nothing (site unchanged).
- **Scope caveat:** only the current term's ~150 most-recent pages. A
  `PAGE_TEMPLATE_VERSION` bump does **not** reach the back-catalog from here.

### `conferences.yml`

Its five post-render steps (funnel, counsel, amicus, argument navigator, Justices) are
`continue-on-error`, so none can block the conference publish — and a final
**Report silent render failures** step fails the run *after* the publish if
any of them failed. It exists because from 2026-09-07 to 09-14 the navigator
step died on every run (a `.cal_df` helper in `argument_calendar.R` shadowed
`site_calendar.R`'s) and six green runs published without a Navigator refresh,
an upcoming list, a decisions manifest or a watch list. A red run with the
site already updated is the right shape for that.

- **Data:** a per-term matrix runs `fetch_term.R` → `get_scotus_term(year)` for a
  **full-term** scrape (current sitting's term + the prior year), each term on its
  own runner/IP, saved to ephemeral `cases-<term>.rds` artifacts (**not
  committed**). The publish job also incrementally fetches Question-Presented PDFs
  into caches committed to `gh-pages`: `conferences/qp_cache.json` (cap
  `QP_MAX_NEW`, default 600) and `arguments/qp_cache.json` (cap 200), and the
  petition-signals cues for the same dockets into
  `conferences/petition_signals_cache.json` (cap `PET_SIG_MAX_NEW`, default 600;
  the log's "Petition signals: resolved for N of M" line is the serve-time
  coverage the at-risk model depends on), and the certified word counts from each
  petition's Rule 33.1(h) certificate into `conferences/word_counts_cache.json`
  (cap `WORD_COUNT_MAX_NEW`, default 600; `R/word_count.R`), and the Solicitor
  General's recommendation from each newly filed CVSG brief into
  `conferences/sg_views_cache.json` (cap 25; `R/sg_views.R`, log line
  "SG recommendations:"). **No retrain.**
- **Public pages:** `conferences/` (per-conference reports + rebuilt index),
  **`relists/index.html`**, **`applications/index.html`**, **`funnel/index.html`**,
  **`counsel/index.html`**, **`counsel/amicus.html`**,
  `arguments/` (navigator index + per-term `arg_*.html`, and one page per
  argument at `arguments/<yyyy>/<docket>.html` with its parsed transcript
  beside it -- `TRANSCRIPTS_MAX_NEW` new transcripts a run, default 150, and
  `JUDGMENTS_MAX_FETCH` judgments by name, default 120; see
  **[argument-transcripts.md](argument-transcripts.md)**),
  and **`cases/<docket>.html`** for the conference/argument cases touched
  (incremental). Re-asserts `CNAME`. **Does not** touch `dashboards/`,
  `methods.html`, or the landing page.
- **No recess skip.** It ran weekly in-season only until 2026-08-06, on the
  assumption nothing happens over the summer. Petitions are distributed to the
  September long conference throughout it: the 2026-09-28 page carried **452
  cases** while the skip was still in force, and it was only being refreshed by
  hand. Both terms are fetched even in summer, because that conference is
  stocked with prior-term petitions (25-198, 25-153, 25-238 among them), so
  rendering it without OT25 would render it wrong.
- **Guard:** `fetch_term.R` `quit(1)`s a term that lost >10% to throttling, so a
  partial term never publishes. `funnel`/`arguments` renders are
  `continue-on-error` and can't block the conference publish.

## On-demand maintenance runs — dispatch only, **not** automated

None of these fire on a schedule. Trigger with `gh workflow run <file> --ref main
[-f k=v]`; all are incremental / re-dispatchable / resumable unless noted.

| workflow | data — where it lands | public pages — which |
| --- | --- | --- |
| **`rerender-dockets.yml`** | Fetch mode: full-term → ephemeral `cases-*.rds`. `reuse_from_runs` mode: **no fetch** | **Yes → `cases/` only** — full back-catalog re-render |
| **`fill-throttled-dockets.yml`** | Targeted re-fetch of only *stale* dockets → ephemeral `cases-*.rds` | **Yes → `cases/` only** — just the stale pages |
| **`enrich-petitions.yml`** | Petition-PDF Rule 10 signals → commits `data-raw/petition_signals.json` to **`main`** | **No** |
| **`enrich-word-counts.yml`** | Rule 33.1(h) word-count certificates → commits `data-raw/word_counts.json` to **`main`** (one runner; the files are ~1 KB) | **No** |
| **`backfill-qp.yml`** | QP PDFs (argued grants) → commits `conferences/qp_cache.json` **cache** to `gh-pages` | **No HTML** |
| **`backfill-qp-all.yml`** | QP PDFs (paid petitions, or IFP with `types: ifp`) → same `conferences/qp_cache.json` cache, plus `conferences/qp_tried.json`, the ledger of petitions with no question to find | **No HTML** |
| **`subject-areas.yml`** | **No fetch** — classifies every QP on the site that lacks a current subject-area label (Jev; needs the `TYPESAFE_API_KEY` secret) → `cases/subjects.json` | **No HTML** — pages pick the labels up on their next render |
| **`refetch-argued.yml`** | Re-fetch ~500 granted OT17–24 dockets → commits `data-raw/arg_refresh.rds` to **`main`** | **No** — but it is the input to the Counsel Table's argument boards, so refresh it before re-rendering those |
| **`probe-scotus.yml`** | **No** — read-only WAF/throttle diagnostic; logs HTTP status codes | **No** |
| **`render-funnel.yml`** | **No fetch** — reuses `cases-*.rds` from a prior `conferences.yml` run (artifacts expire after 3 days) | **Yes → `funnel/index.html` only** |
| **`refetch-amici.yml`** | Re-fetch every archived docket carrying an amicus brief (~3,100) → commits `data-raw/amici_refresh.rds` to **`main`**; refuses a >10% degraded fetch, keeps the previous copy of any docket it misses, `limit` input for a trial run | **No** — but it is the amicus page's counsel boards and current merits stage, so refresh `data/amicus_stats.json` after it (see **[amicus.md](amicus.md)**) |
| **`render-counsel.yml`** | **No fetch, no artifacts** — reads the committed archives (incl. `arg_refresh.rds`, `amici_refresh.rds`) via `data/counsel_stats.json` and `data/amicus_stats.json`, and the Term-range pages from `data/counsel_inputs.rds` and `data/amicus_briefs.rds` (~15 min) | **Yes → `counsel/index.html`, `counsel/amicus.html` and `counsel/terms/` (both pages for every shorter range of Terms) only**. The nightly re-renders only the two full-span pages, so dispatch this after a renderer change |
| **`patch-leaf-chrome.yml`** | **No** — post-pass over published leaves | **Yes** — feed autodiscovery on already-rendered leaf pages |
| **`seed-pending.yml`** | Seeds `cases/pending.json` on `gh-pages` | **No HTML** |

### Back-catalog docket renders — `rerender-dockets.yml`, `fill-throttled-dockets.yml`

The two workflows that reach the `cases/` back-catalog the daily never rebuilds.
Use them to roll a `PAGE_TEMPLATE_VERSION` bump across all ~55k pages. Both write
**`cases/` only** (`cases/<docket>.html`, `style.css`, `.manifest.json`,
`search.json`, `CNAME`), split into a per-term fetch matrix (fresh IPs) + a
**single** render/commit job (one commit avoids manifest/`search.json` races), and
share the `rerender-dockets` concurrency lane so they never race each other. See
**[docket-pages.md](docket-pages.md)** for the full rollout procedure.

- `rerender-dockets.yml` — full re-render. `reuse_from_runs=<run-ids>` skips the
  ~3 h re-scrape and renders from prior runs' cached snapshots (~20 min).
- `fill-throttled-dockets.yml` — mop-up: scans the published site for stale
  (bare-`<li>`, pre-template) pages and re-fetches **only those** docket numbers.
  Re-dispatch until every term reports zero stale pages.

### Data-only jobs (commit data, render nothing)

These feed later renders; **nothing goes public until a rendering job runs.**

- `enrich-petitions.yml` — parses each paid, decided petition's PDF for Rule 10
  signals (dissent below / circuit split) and merges them into
  `data-raw/petition_signals.json` on **`main`**, the enrichment layer the cert
  model reads at train time. One term per runner; `max_new` caps PDFs/run.
- `enrich-word-counts.yml` — fetches the Rule 33.1(h) word-count certificate
  docketed beside each paid, resolved petition and commits the certified counts
  to `data-raw/word_counts.json` (`R/word_count.R`); the baseline's `word_band`
  reads it at train time. One runner, resumable; re-dispatch after a term closes.
- `backfill-qp.yml` / `backfill-qp-all.yml` — extract the Question Presented from
  petition PDFs into the shared `conferences/qp_cache.json` on `gh-pages`. The
  first covers argued grants (from `data-raw/arg_refresh.rds`); the second covers
  **all** paid petitions per term (from `data-raw/ot_<term>.rds`), or the IFP
  petitions with `types: ifp` -- mostly scans, so OCR-bound: keep `max_new` near
  1000 and re-dispatch. The extraction checkpoints every 100 petitions and a
  term stopped by its step limit still uploads and merges what it got. Docket and
  argument pages surface these QPs only on their **next** render.
- `subject-areas.yml` — the bulk run of the subject-area classifier
  (`.github/scripts/subject_area/classify_site.py`; see
  **[subject-areas.md](subject-areas.md)**). The daily classifies new QPs itself;
  this is for the first fill, after a QP backfill, and after any change to the
  model or `areas.py`. Checkpoints every 500 requests; re-dispatch if it stops.
- `refetch-argued.yml` — re-fetches the ~500 granted OT17–24 dockets so their
  decisions/opinions are current, saving `data-raw/arg_refresh.rds` to **`main`**
  (the refresh layer `render_arguments.R` prefers over stale snapshots).
  ⚠️ **No `fetch_is_degraded` guard**, and all ~500 requests run on a single
  runner IP — a heavily throttled run can commit a *partial* refresh layer. It is
  the one fetch job without the fleet's throttle-abort discipline.

### Diagnostic — `probe-scotus.yml`

A throwaway probe of whether supremecourt.gov's Akamai WAF throttles a runner IP,
measuring HTTP status codes sequentially and at 4/8-way concurrency. Writes
nothing — no data, no pages. Run it and read the job log; it explains the
sequential / one-term-per-runner fetch strategy the rest of the fleet relies on.

## Who owns which `gh-pages` path

No two workflows write the same site section, which is why concurrent pushes
rebase cleanly.

| site path | written by |
| --- | --- |
| `dashboards/`, landing `index.html`, `methods.html`, `analytics.js`, `search.js` (the case-search matcher every search box loads; see **[search.md](search.md)**) | `daily.yml` |
| `conferences/` (+ `qp_cache.json`, `petition_signals_cache.json` — the Rule 10 cues the at-risk model reads, resolved for the same dockets as the QPs, cap `PET_SIG_MAX_NEW` default 600; `word_counts_cache.json` — the certified word counts, cap `WORD_COUNT_MAX_NEW`) | `conferences.yml`; QP cache also by `backfill-qp*.yml` |
| `arguments/` (+ `qp_cache.json`) | `conferences.yml` |
| `arguments/upcoming.json`, `conferences/upcoming.json`, `conferences/upcoming_orders.json` (landing-page calendar manifests), `conferences/court_calendar.json` (the Court's calendar they derive from) | `conferences.yml` |
| `dashboards/upcoming_opinions.json` (upcoming opinion days from the Court's calendar and "Today at the Court" panel) | `daily.yml` |
| `conferences/pending_forecasts.json` (the landing page's "All pending" forecast window; the daily merges its own freshly-scored window in ahead of it and re-checks the top rows by name) | `conferences.yml` |
| `arguments/granted_noted.json` (the Court's Granted & Noted Lists, parsed; the Navigator's "Separate writings" column and the decisions rows read it) | `conferences.yml` |
| `arguments/calendar.json`, `arguments/daycalls.json` (the monthly argument calendars and Day Calls, parsed; see **[argument-calendar.md](argument-calendar.md)**) | `conferences.yml` |
| `arguments/<yyyy>/<docket>.json` line times (`turns[].t`, `align`) | `align-arguments.yml` (every 6 h; four shards; see **[argument-transcripts.md](argument-transcripts.md)**) |
| `arguments/<yyyy>/<docket>.{html,json}`, `arguments/reader.js`, `arguments/transcripts.json` (parsed-transcript index, with each argument's judgment once known), `arguments/readers.json` (docket → its argument page, read by the Navigator and the case pages) | `conferences.yml` |
| `arguments/decided.json`, `arguments/watch.json` (landing-page "Recent decisions" manifest and the daily's named-fetch watch list) | `conferences.yml` |
| `dashboards/decided.json` (the daily's own decisions manifest, from the watch-list fetch) | `daily.yml` |
| `relists/` | `conferences.yml` |
| `applications/` (the emergency-applications tracker, and `applications.json`, the snapshot the daily rebuilds it from; see **[applications.md](applications.md)**) | `conferences.yml` · `daily.yml` |
| `justices/` (+ `lineups.json` — the parsed syllabus lineups, cap `LINEUP_MAX_NEW`; `network.js` and `portraits/`, the agreement network's script and the twelve official portraits with their face geometry, re-asserted from the repo on every render; and `opinion-watch.html`, the current Term's undecided cases and likely authors; see **[justices.md](justices.md)**) | `conferences.yml` · `render-justices.yml` |
| `funnel/` | `conferences.yml` · `render-funnel.yml` |
| `counsel/` | `conferences.yml` · `render-counsel.yml` |
| `opinions/` (each merits opinion as a page, a Markdown file and an EPUB, set from the Court's PDF); see **[opinions.md](opinions.md)** | `opinions.yml` (dispatch only) |
| `questions/` (the Question Presented search page, its per-Term text and the similar-question lists) and `qp.js`; see **[qp-search.md](qp-search.md)** | `daily.yml` · `conferences.yml` (each rebuilds only when a QP cache, caption or subject label changed) |
| `cases/` (+ `.manifest.json`, `search.json`, `style.css`) | `daily.yml` (current term) · `conferences.yml` (touched cases) · `rerender-dockets.yml` / `fill-throttled-dockets.yml` (back-catalog) |
| `lib/` (the React / reactable / htmlwidgets files every interactive leaf links, in gtsave's own `<pkg>-<version>/` layout, only ever added to) and `leaf.css` (the leaves' theme + nav, linked with `?v=<hash>`) | `daily.yml` · `conferences.yml` — whichever renders an interactive leaf; identical bytes, so no conflict. `patch-leaf-chrome.yml` migrates already-published leaves onto them (content-matched; see `R/leaf_assets.R`) |
| `feed.xml`, `grants.xml`, `sitemap*.xml`, `robots.txt` | `daily.yml` |
| `cases/grants.json` (grants cache) | `conferences.yml` (full-term, the real source) · `daily.yml` (only what is inside its trailing fetch window) |
| `cases/pending.json` (live-docket cache) | `conferences.yml` only |
| `cases/original.json` (the original-jurisdiction docket manifest; the daily reads it) | `conferences.yml` only |
| `orders/` (order-list pages, `orders.json`, `data/`) | `daily.yml` only — see **[order-lists.md](order-lists.md)** |
| `cases/forecasts.json` (prospective forecast log) | `conferences.yml` only |
| `cases/headline_shadow.json` (the day model in shadow beside the published headline, every 14 days per pending paid petition; not linked from any page, union-merged on conflict — see [cert_model.md](cert_model.md)) | `conferences.yml` only |
| `scorecard/` (the Forecast Scorecard: `scorecard.json`, `index.html`, `scorecard.js`; this run's copy kept on conflict) | `conferences.yml` (new ledger rows, case details) · `daily.yml` (outcomes, the day an order list is parsed) — see **[scorecard.md](scorecard.md)** |
| `cases/subjects.json` (subject-area labels; union-merged on conflict) | `daily.yml` (new QPs, when the `TYPESAFE_API_KEY` secret is set) · `subject-areas.yml` (bulk) |
| `cases/below.json`, `cases/below/` (the decision under review on CourtListener) | `decision-below.yml` only |

## The original-jurisdiction docket: fetched by name, on the pending runner

`22O###` dockets (State v. State actions) are not a Term bucket: the `22O` is a
fixed prefix and the numbers are sparse (44 of the first 200 exist), so a range
fetch cannot enumerate them. The `fetch-pending` job runs
`.github/scripts/fetch_originals.R` after the straggler fetch: every docket
`cases/original.json` knows plus 25 numbers above the highest, ~70 requests,
saved to the `cases-original.rds` artifact (200 requests once, on the first run
with no manifest). `render_conferences.R` renders their pages and rewrites the
manifest; `render_arguments.R` loads the artifact by name so an argued original
action gets a Navigator row. The daily re-fetches only the **live** ones
(activity in the last two years, plus a three-number probe) and never writes the
manifest. Same never-fatal contract as the pending fetch, and the manifest is
likewise **not** in `publish_site.sh`'s `DERIVED` list. Full design:
**[original-jurisdiction.md](original-jurisdiction.md)**.

## Naming the live stragglers instead of widening the Term window

`conferences.yml` range-fetches the current and prior Term. Measured over
OT2017–OT2024, that covers 99.29% of all relists — but the misses are the
long-held, heavily-relisted cases, which is exactly what a relist product is
about. **19-333 (Arlene's Flowers)** was relisted 12 times; 8 of those happened in
a Term the window never loads.

Widening to a third Term costs ~5,000 requests. The set of dockets that are still
undisposed *and* older than the window has a **median size of 8, measured maximum
13**. So the `fetch-pending` job names them instead:

- `cases/pending.json` — docket → `{last_event, n_relists, first_dist}`, written
  by `render_conferences.R` from everything that run classified. Since 2026-10 it
  also holds undecided interim **applications**, including the archive's stale
  ones, so a frozen `data-raw/ot_*.rds` heals itself (see
  **[applications.md](applications.md)**).
- `.github/scripts/fetch_pending.R` — reads the cache, keeps the dockets from
  Terms this run will *not* range-fetch, and fetches exactly those into
  `cases-pending.rds`.

Why the split is exact rather than approximate: **you can only target a docket you
already know exists.** New petitions arrive with fresh numbers in the current
Term's bucket, and `binary_search_max()` is what discovers them — so the current
and prior Terms must stay range fetches. Older Terms never gain new dockets.

Four things here are load-bearing:

- **The cache is rewritten wholesale, not merged.** A docket disposed of since the
  last run must *disappear*, or the fetch list only grows. This is why
  `pending.json` is deliberately **not** in `publish_site.sh`'s `DERIVED` list:
  every cache there is append-only per key, so a union is right for them and
  would, for this one, resurrect precisely the keys the render step just retired.
- **A docket the run did not see is carried forward**, not retired. Otherwise a
  fetch that lost a docket to throttling would silently drop a live case.
- **Applications are excluded**, as `classify_petitions()` already does. Their
  dispositions are not in the grant/deny grammar, so the classifier calls nearly
  all of them pending forever — seeding OT17–20 without the filter produced a
  496-docket list instead of 8, almost all `18A####`.
- **`cases-pending.rds` is named so it does not match `^cases-\d{2}\.rds$`.**
  `render_funnel.R` selects on that pattern and must not have its live-Term
  statistics perturbed by a handful of old stragglers.
  `render_conferences.R` (pattern `\.rds$`) and `render_arguments.R` (explicitly
  widened) both do pick it up — the latter because a named straggler can since
  have been granted, and would otherwise be missing from the Navigator alone.

`publish` gates on `always() && needs.fetch.result == 'success'`: it waits for
`fetch-pending` so the artifact is downloadable, but a throttled straggler cannot
block a clean Term fetch. `always()` is what waives the needs-success rule — a
plain `if:` does not.
| `CNAME` | re-asserted by **every** publishing job |

## Feeds and sitemaps

Written by `daily.yml` (`R/feeds.R`, called at the end of `build_dashboards.R`),
and owned by it alone even though they index the whole site — a feed is cheap to
regenerate and the daily is the job that runs most often.

| file | contents |
| --- | --- |
| `feed.xml` | Atom. Grants, the Court's order lists (weekly lists, rules orders, and miscellaneous orders that grant or GVR; `orders/orders.json`), decisions (`decided.json`, as on the landing page), conference reports and daily dashboards, 50 most recent |
| `grants.xml` | Atom. Certiorari grants only: the grants cache, plus any grant an order list has announced that the cache does not hold yet (same day, rather than after the next conferences run) |
| `sitemap.xml` | A sitemap **index**, not a urlset |
| `sitemap-pages.xml` | Sections, dated leaves, `cases/ot*.html` browse pages |
| `sitemap-cases-ot{NN}.xml` | One per term, docket pages only |
| `robots.txt` | Points crawlers at `sitemap.xml`; re-asserted every run like `CNAME` |

**The grants feed is not built from the daily's fetch, and cannot be.**
`get_scotus_update()` pulls `max(hi - 50, lo):hi` — the trailing ~51 dockets of
each bucket. A petition is granted months after it is docketed, by which time its
number is far outside that window, so a grant is almost never visible to the
daily. Shipped that way in #49, `grants.xml` was never written at all.

Grants are instead accumulated in **`cases/grants.json`**, a docket-keyed cache
that any workflow holding full-term data contributes to — in practice
`conferences.yml`, whose `combined` is the current + prior term. The daily reads
the cache to build both feeds, and also contributes whatever it can see. The
cache is append-only per key and is listed in `publish_site.sh`'s `DERIVED`, so
two workflows publishing concurrently union their grants rather than clobbering.
The one exception is an entry's order text, which is re-read when the stored
text is not the grant order (checked against the classifier's `GRANT_FORMS`) and
the run holds the docket.

**A feed failure is non-fatal but not silent.** Both feeds sat frozen from
2026-09-03 to 09-29: a malformed grants-cache value (`null` rewritten as `{}` by
jsonlite) made the feed step throw, the daily logged one "Feeds skipped" line and
succeeded, and every audit check passed on the stale-but-valid files. Now
`read_grants_cache()` normalises every value to a string and drops non-petition
keys, each feed source is built separately (a failed one is left out, not
fatal to the others), a failure is raised as a `::warning::` annotation on the
run, and `audit_site.R` FAILs when the site has a dashboard or held conference
newer than `feed.xml`'s `<updated>`. Entry timestamps are noon Eastern.

A new grant no longer waits for the weekly conferences run: the daily parses each
order list the day it is posted (`R/orders_list.R`), and `grant_feed_entries()`
takes any docket in an order list's `granted[]` that the cache does not hold yet.
The cache's entry, with the Court's order text, replaces it under the same id
once the conferences run catches up. (Widening the daily's fetch to see grants
directly is still the wrong fix — thousands of requests three times a day against
a WAF that throttles on requests-per-second-per-IP.)

Five things about the feeds are load-bearing:

- **`<updated>` is always an event date, never the build time.** The daily runs
  three times a day. A build-time stamp would re-notify every subscriber three
  times a day forever *and* defeat `publish_site.sh`'s `git diff --cached
  --quiet` short-circuit, adding a gh-pages commit per run containing only a
  timestamp. `audit_site.R` checks that each feed's document-level `<updated>`
  equals its newest entry's, so a later "fix" cannot quietly reintroduce it.
- **The sitemap is an index because `cases/` is past the 50,000-URL cap** (55,327
  dockets at the last audit). A single `sitemap.xml` would be rejected whole
  rather than truncated. The audit fails any child over the cap.
- **Docket URLs carry no `<lastmod>`.** File mtime is wrong — the gh-pages
  checkout rewrites every mtime on every run, so it would claim all 55k pages
  changed today — and `cases/.manifest.json` stores a content hash, not a date.
  Dated leaves (conferences, dashboards) carry their date in the filename and do
  get a real one.

- **No entry may be dated in the future.** Conference reports are published
  *before* the conference they cover — the 2026-09-28 long-conference page existed
  on 2026-08-07 — so an unfiltered feed put its newest entry, and with it the
  feed's own `<updated>`, seven weeks ahead of today. `write_atom_feed()` drops
  future-dated entries and the audit fails on any that survive. The cost is that
  a conference report enters the feed on its conference date rather than when it
  is published; the alternative (stamping it with the publication date) would
  re-stamp it every run, which is the churn above.
- **Autodiscovery is driven by what is on disk, resolved per page.**
  `page_head()` calls `site_feeds_present()` (in `R/page_style.R`), which reads
  `SITE_DIR` — the environment convention every render entry point already uses —
  and emits a `<link rel="alternate">` only for feeds that exist. A feed first
  written at the end of run N is therefore advertised from run N+1.

  This has been wrong twice, in opposite directions, and the second was worse.
  #49 advertised both feeds unconditionally, so every index page linked to a
  `grants.xml` that was never written. #50 made the links conditional on a
  `SITE_FEEDS` global — but only `build_dashboards.R` set it, so `/conferences/`,
  `/arguments/` and `/funnel/`, rendered by a different workflow, advertised
  **nothing**. A dangling link is at least visible; a missing one is not. There is
  now no global to set and therefore none to forget, and `audit_site.R` checks
  that every generated index page advertises every feed that exists.

Feed autodiscovery tags live in `page_head()` (`R/page_style.R`). Docket pages
build their own `<head>` and are unaffected — **the feeds need no
`PAGE_TEMPLATE_VERSION` bump.**

### When two publishers collide

`publish_site.sh` resolves exactly two kinds of rebase conflict and refuses
everything else.

**The docket-keyed JSON caches** (`DERIVED`) merge by union — they are
append-only per key, so there is no side to pick.

**Docket pages** (`cases/*.html`) keep the copy already on `gh-pages`, and then
that docket's key is **dropped from `cases/.manifest.json`** so the next run
re-renders it. The manifest is a render cache; deleting a key means "render this
again", which is what makes the choice of copy stop mattering.

Doing only the first half would be the trap: the manifest union lets *our* hash
win per key, so keeping *their* page while recording *our* hash would convince
every future run that the published page is current when it is not.

This was added after 2026-08-10, when a conferences run and the 18:57 daily
overlapped. Both had just fetched the same new dockets, the rebase produced
add/add conflicts on `cases/26-178.html` and `cases/26-5266.html`, and the script
correctly refused — discarding all 44 files of the conferences run, including a
rename and a QP fix that had to be re-run. Any two publishers that fetch the same
docket minutes apart will render it slightly differently, and both `daily.yml`
and `conferences.yml` call `render_dockets_for()`.

Above 200 conflicting pages it still refuses: that is not this race, it is
something else, and the resolver should not paper over it.

## Shared publish mechanics

Every gh-pages writer checks out `gh-pages` into `./site`, renders, then commits
and pushes with a **5-attempt rebase-and-retry loop** (`git pull --rebase` +
random 3–7s backoff), because daily / conferences / backfill can all push
concurrently. Each publish re-asserts `CNAME = supremecourt.report`. Every job
uses `cancel-in-progress: false` so runs queue rather than get killed mid-publish.
Commits are no-ops when `git diff` is empty. Fetch jobs run **one term per
runner** for fresh IPs and are sequential within a runner (Akamai WAF throttles
bursty clients).

## Relevant files

| workflow | fetches | renders | script(s) |
| --- | --- | --- | --- |
| `daily.yml` | current term (incremental) | dashboards, recent cases, landing | `build_dashboards.R` |
| `conferences.yml` | current + prior term (full) | conferences, arguments, funnel, cases | `fetch_term.R`, `render_conferences.R`, `render_arguments.R`, `render_funnel.R`, `render_dockets_backfill.R` |
| `rerender-dockets.yml` | per-term full (or reuse) | back-catalog cases | `fetch_term.R`, `render_dockets_backfill.R` |
| `fill-throttled-dockets.yml` | stale dockets only | stale cases | `fetch_missing_dockets.R`, `render_dockets_backfill.R` |
| `enrich-petitions.yml` | petition PDFs | — (data → `main`) | `enrich_petition_signals.R`, `combine_petition_signals.R` |
| `enrich-word-counts.yml` | word-count certificate PDFs | — (data → `main`) | `enrich_word_counts.R` |
| `backfill-qp.yml` | argued-grant petition PDFs | — (cache → gh-pages) | `backfill_qp.R` |
| `backfill-qp-all.yml` | all paid petition PDFs | — (cache → gh-pages) | `enrich_qp.R`, `combine_qp.R` |
| `refetch-argued.yml` | ~500 granted OT17–24 dockets | — (data → `main`) | `refetch_argued.R` |
| `refetch-amici.yml` | ~3,100 archived dockets carrying an amicus brief | — (data → `main`) | `refetch_amici.R` |
| `probe-scotus.yml` | read-only probe | — (nothing) | inline bash/curl |
