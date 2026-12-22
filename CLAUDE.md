# ceRt — Supreme Court Report

An R pipeline that fetches U.S. Supreme Court docket data from supremecourt.gov and
publishes a static analytics site — **supremecourt.report** — from the `gh-pages`
branch. There is no server; every page is pre-rendered HTML committed to gh-pages
and served by GitHub Pages.

## Site sections (all under gh-pages, linked from the landing page)

| section | path | built by |
| --- | --- | --- |
| Daily petitions & applications dashboards | `dashboards/` | `daily.yml` → `build_dashboards.R` |
| Per-case docket pages | `cases/` | `render_dockets_for()` in `R/docket_page.R` — see **[docs/docket-pages.md](docs/docket-pages.md)** |
| Conference reports | `conferences/` | `conferences.yml` → `render_conferences.R` |
| Oral Argument Navigator | `arguments/` | `conferences.yml` → `render_arguments.R` |
| The Cert Funnel (explainer) | `funnel/` | `render_funnel.R` |
| The Counsel Table | `counsel/` | `R/counsel_table.R` — see **[docs/counsel-table.md](docs/counsel-table.md)**. Both Counsel pages also render for every shorter range of Terms under `counsel/terms/` (`render-counsel.yml` → `render_counsel_ranges.R`, `R/term_range.R`): a petition belongs to the Term docketed, an argument or merits brief to the Term argued, and floors scale with the range |
| Friends of the Court (amicus filers, sides, coalitions, States, amicus counsel) | `counsel/amicus.html` | `R/amicus.R`, from `conferences.yml` / `render-counsel.yml`; counsel and current merits via `refetch-amici.yml` — see **[docs/amicus.md](docs/amicus.md)**. Classifies briefs with the case pages' own `brief_cover()`; the docket JSON's amici live in an `amici` column, never in `parties` |
| Cert-grant forecast model + methods | `methods.html` | `R/cert_model.R` — see **[docs/cert_model.md](docs/cert_model.md)** |
| Forecast Scorecard (the ledger's forecasts held to the order lists) | `scorecard/` | `R/scorecard.R`, from `conferences.yml` and `daily.yml` — see **[docs/scorecard.md](docs/scorecard.md)**. Score from `cases/forecasts.json`, never the conference pages |
| Conference forecast (competing risks) | `conferences/` | `R/cert_model.R` — two published columns, see **[docs/cert_model.md](docs/cert_model.md)** |
| Emergency applications ("Interim" in the nav: pending, decided, by Term) | `applications/` | `conferences.yml` → `render_conferences.R` → `R/applications.R`; rebuilt by each `daily.yml` run from the nightly's snapshot — see **[docs/applications.md](docs/applications.md)**. The case pages' application outcomes use the same grammar (`application_profile()`) |
| The Court's order lists | `orders/` | `daily.yml` → `R/orders_list.R` — see **[docs/order-lists.md](docs/order-lists.md)** |
| The Justices (opinions by kind, agreement, splits, per Term; Opinion Watch — the undecided argued cases and likely authors by sitting) | `justices/` | `conferences.yml` / `render-justices.yml` → `render_justices.R` → `R/justices.R` — see **[docs/justices.md](docs/justices.md)**. Each Term page from OT2018 carries the grant pace (grants by day against the other Terms; the current Term's projected to July), and the current Term's page is drawn before its first decision — `R/grant_pace.R`, **[docs/grant-pace.md](docs/grant-pace.md)** |
| Argument pages (recording + transcript + the bench's post-argument lean) | `arguments/<yyyy>/<docket>.html` | `conferences.yml` → `render_arguments.R` → `R/argument_reader.R`; line times by `align-arguments.yml` — see **[docs/argument-transcripts.md](docs/argument-transcripts.md)** |
| Live argument audio (landing-page panel, shown only while the Court streams) | `index.html` | `build_dashboards.R` → `live_argument_panel()` + `/live.js` — see **[docs/live-argument.md](docs/live-argument.md)** |
| The Court's opinions as pages, with Markdown and EPUB of each | `opinions/` | `opinions.yml` → `build_opinions.R` → `R/opinion_page.R`, and two Python scripts in `.github/scripts/opinions/` that read the PDF — see **[docs/opinions.md](docs/opinions.md)**. Linked under "More" in the masthead. `extract_opinion.py` is the only reader of the PDF: fix a fault in the text there, not in a renderer |
| Question Presented search, and "Similar questions" on case pages | `questions/`, `/qp.js` | `R/qp_index.R`, from `daily.yml` and `conferences.yml` — see **[docs/qp-search.md](docs/qp-search.md)**. Linked under "More" in the masthead. A case page's neighbours load at read time from `questions/near/`; never make them a page input |
| Subject-area labels (case pages, daily docket column) | `cases/subjects.json` | Python classifier (Jev) in `.github/scripts/subject_area/`, called from `R/subject_area.R`; bulk via `subject-areas.yml` — see **[docs/subject-areas.md](docs/subject-areas.md)** |
| Link to the decision below (case pages, OT2025 on) | `cases/below/`, `/below.js` | `decision-below.yml` → `.github/scripts/decision_below.py`, from CourtListener — see **[docs/decision-below.md](docs/decision-below.md)**. Loaded at read time; never make it a page input or a model feature |

Every section is built and published by a GitHub Actions workflow. For the full
inventory — each workflow's triggers, whether it updates data and/or the public
site, and which pages it writes — see **[docs/workflows.md](docs/workflows.md)**.

## Architecture

- **Fetch** (`R/scotus_dash_new.R`): per-docket JSON fetch from supremecourt.gov,
  **one request at a time AND rate-paced** — these are two different things, and
  conflating them cost five degraded runs in four days. Sequential only means
  not concurrent; unpaced, it still sustained ~3 req/s, and Akamai limits on
  requests-per-second-per-IP, not concurrency. `scotus_pace()` holds it to
  `SCOTUS_FETCH_RPS` (default 2) with jitter, shared across the binary search and
  the docket fetch. Do not swap it for `httr2::req_throttle()`: that installs a
  fresh full token bucket on every call, so a per-docket builder silently
  defeats it. No persistent
  per-docket cache. Docket buckets per term: paid `NN-1..`, IFP `NN-5001..`,
  applications `NNA###` (note the "A", not a dash), and motions `NNM##`
  (leave to file under seal or out of time; full-term fetch only, typed
  `motion` -- never a petition, though the bare sequence number would say
  "paid"). The original docket `22O###`
  is not a term bucket and is sparse, so it is fetched by name from
  `cases/original.json` (`R/original_dockets.R`, **[docs/original-jurisdiction.md](docs/original-jurisdiction.md)**);
  `funnel_case_type()` types it `orig` and every petition-side consumer filters
  on `PETITION_TYPES`, never on "not an application". The daily fetches only the
  trailing ~50 dockets of each bucket; full-term fetches (`fetch_term.R`) hit
  thousands and run one term per runner for fresh IPs. `fetch_is_degraded()` refuses
  to publish a fetch that lost >10% of dockets to throttling.
- **Render**: R builds static HTML/`gt` tables. Docket pages are incremental via a
  content-hash manifest keyed by a `PAGE_TEMPLATE_VERSION` constant — bump it to
  force a full re-render after a markup/logic change (render-only, no re-fetch).
  Interactive leaves (conference reports, dashboards, argument navigators, the
  relist tracker) **link** the React/reactable libraries from `/lib/` and their
  theme from `/leaf.css` (`R/leaf_assets.R`) rather than inlining ~600 KB into
  each page; a render outside `SITE_DIR` falls back to inlining so it stays
  self-contained. `patch-leaf-chrome.yml` migrates the published archive onto the
  shared files, content-matched, so an unmatched library version stays inline
  rather than breaking.
- **Publish**: workflows check out gh-pages into `./site`, render, and push with a
  **rebase-and-retry** loop (daily/conferences/backfill can race). Each publish
  re-asserts `CNAME` = `supremecourt.report`.

## Rolling a template change across the whole back-catalog

The daily only rebuilds the current term's ~150 recent pages. To apply a
`PAGE_TEMPLATE_VERSION` bump to the full ~55k-page back-catalog:

- **`rerender-dockets.yml`** — full re-render. Fetch mode = per-term matrix →
  single render+commit. `reuse_from_runs` input = render-only from cached snapshot
  artifacts of prior runs (skip the ~3 h re-scrape; ~20 min).
- **`fill-throttled-dockets.yml`** — mop up dockets a full fetch lost to throttling
  (they keep a bare-`<li>` "pre-template" page). Fetches only each term's stale
  dockets. Re-dispatch until zero remain.

Details and gotchas (amicus coloring, stale-page detection, application dockets):
**[docs/docket-pages.md](docs/docket-pages.md)**.

## The cert model: four artifacts, two training frames

`train_cert_model.R` writes `cert_model_{baseline,conference,enhanced,gvr}.rds`
plus `counsel_index.rds`. Two things about it are load-bearing and easy to undo
by accident:

- **Two frames, not one.** The petition-stage model is fitted on the disposition
  corpus (one row per petition); everything served at a conference is fitted on
  the at-risk panel (one row per petition × conference). Fitting the conference
  tier on the disposition corpus is what made it answer "given the Court acts
  today, is this a grant?" while the page claimed otherwise.
- **`counsel_index.rds` is not optional.** The baseline model cannot be scored
  without it, and a missing index would rate every advocate first-time rather
  than error. `load_cert_models()` drops the model instead.

A fifth artifact, `cert_model_sg.rds`, is not a model of the petition at all:
once the Solicitor General has answered a CVSG, P(granted ever) is the grant
rate for what the SG recommended, replacing the at-risk number, which carries
no information on those petitions. The per-conference split (granted / GVR /
denied / relisted at the next conference) is replaced the same way, by what the
Court did at the first and at later conferences after such a brief. The labels are hand-checked in
`data-raw/sg_recommendations.json`, and the live ones are in
`conferences/sg_views_cache.json`. Read the view as `s[["sg_view"]]`: `s$sg`
partial-matches `sg_layer`. See
**[docs/sg-recommendation-spec.md](docs/sg-recommendation-spec.md)**.

`cert_model_daily.rds` is the day-indexed model running **in shadow**
(`R/cert_daily.R`, trained by `train_daily_model.R`). It is logged nightly to
`cases/headline_shadow.json` and is shown nowhere. Keep it out of
`load_cert_models()`: every case page's manifest key hashes that list, so
loading it there re-renders the whole back-catalog. The rule it must meet
before it replaces the headline is in docs/cert_model.md.

A feature that is constant in training aliases to an `NA` coefficient and then
contributes exactly zero at serve time, silently — this shipped undetected for
months. `fit_cert_model()` now fails on any aliased coefficient; do not relax it.

The conference model is fitted with a ridge penalty, `CONF_DECAY`, through
`fit_conference_multinom()` — the only place it is fitted, so an out-of-sample
evaluation cannot be of a different estimator than the one serving. The penalty
is what calibrates the "Granted here" column (rolling-origin slope 0.87 → 0.99);
a calibration map on top was measured and adds nothing. `load_cert_models()`
drops a conference artifact fitted at another value.

**A figure about the models is written down in one place: `data/model_facts.json`**,
which the trainer writes beside the artifacts (`R/model_facts.R`). The methods
note and the coefficient reference take every prose figure from it through
`fact_span()`, and `audit_site.R` FAILS on a percentage or decimal in their
prose that came from nowhere, on a figure that disagrees with its fact, and on
facts computed for other artifacts than the committed ones. Do not type a rate
into a sentence in `docs/make_methods_note.R` or `docs/make_model_reference.R`:
add a fact. See "The figures in their prose" in
**[docs/cert_model.md](docs/cert_model.md)**.

Findings, measured-and-rejected proposals, and open questions:
**[docs/cert_model_review_2026-07.md](docs/cert_model_review_2026-07.md)**.

## Colour: one source, and an audit check that keeps it that way

**`R/palette.R` is the only place a colour may be written down.** Every `:root`
block, every `gt` palette and every `var(--token, #fallback)` derives from it:

- `palette_root(nav_max, extra)` emits a page's `:root{}`. `nav_max` now defaults
  to **`SITE_NAV_MAX` (60rem) for every page** and no caller passes anything else.
  The masthead carries 7 primary links (`Docket`, `Conferences`, `Relists`,
  `Interim`, `Arguments`, `Justices`, `Counsel`) plus a zero-JS `<details>`
  "More" dropdown (`Orders`, `Opinions`, `Questions`, `Funnel`, `Model`,
  `About`) so the primary row stays comfortably single-line on 60rem with room
  for future sections (see **[docs/navigation.md](docs/navigation.md)**). The
  masthead is deliberately wider than the 40rem index, 44rem funnel and 54rem
  case columns.
- `fill_palette()` substitutes `@token@` (hex) and `@token:rgb@` (a bare `r,g,b`
  triplet, for the few rules that need partial alpha) in a stylesheet template.
  `NAV_CSS` is built this way, so its fallbacks cannot disagree with the tokens
  they back up.
- `pal()` **errors** on an unknown token rather than returning `NULL`. A `NULL`
  colour reaching `gt` is a cell that silently loses its shading.
- Data colours — `GRANT_RAMP`/`GRANT_DOMAIN`/`GRANT_NA`, `TYPE_CHIPS`,
  `STATUS_FILL` — are R values, not CSS: `gt` resolves them into inline styles
  where `var()` is unavailable. The grant ramp runs from `--paper` to
  `--accent`, so a recolour carries it along.

Before this, the palette lived in six `:root` blocks and 66 literals, half of
them fallbacks that would have gone on painting the *old* colours wherever a
token was missing — silently, and only on some pages. `audit_site.R` now FAILS
on any six-digit hex outside `palette.R` (`#fff`/`#000` are exempt as structural).

The palette is **Bone & Cochineal**: a plain near-white ground, neutral ink, and
one cold red. Its tightest text pair measures 5.37:1 — the parchment palette it
replaced passed at exactly 4.50:1, with no margin at all.

Two things about it are easy to misread as mistakes:

- **`--accent` and `--link` hold the same value on purpose.** One red, spent on
  editorial emphasis and on outbound document links, which never share a slot on
  a page. They are separate tokens so that giving links their own hue is a
  one-line change rather than a sweep. (They were `--oxblood`/`--sienna` until
  the recolour made those names describe nothing.)
- **`PALETTE_EVENTS` was not recoloured.** The ten docket-entry categories are a
  legend, not a scale, and they still separate on the new ground; their swatches
  carry a `--ink` border so even `--c-white` stays visible.

## Conventions

- Commit/push only when asked; branch off `main` for feature work. gh-pages is
  written only by CI workflows, never by hand.
- Workflows are dispatched with `gh workflow run <file> --ref main [-f k=v]` and are
  designed to be **re-dispatchable / resumable** (incremental manifest).
- Trigger workflows from the GitHub side (`gh`), not by editing gh-pages locally.
