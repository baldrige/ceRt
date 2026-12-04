# Sitewide navigation

Design system (components, states, mobile, foundations): the **Supreme Court Report**
project on [claude.ai/design](https://claude.ai/design).

## The problem

The site has no navigation. Not "thin" navigation — none. As of the gh-pages tip on
2026-07-28, the link graph runs one way and terminates:

| page type | count | internal links out |
| --- | --- | --- |
| `cases/*.html` | 55,167 | **0** |
| `methods.html` | 1 | **0** |
| `dashboards/index.html` | 1 | 1, mislabelled |
| `conferences/index.html` | 1 | 1, **wrong label + wrong target** |
| `arguments/index.html` | 1 | 1, **wrong label + wrong target** |
| `funnel/index.html` | 1 | 3 (hand-rolled footer) |
| dated leaf pages | ~299 | 6–62, all downward into `cases/` |

Every path through the site ends at a case page, and a case page's only anchors point
off-site to supremecourt.gov. 99.5% of the published site is a terminal node.

That is also the entire search surface. A reader arriving at `cases/24-1122.html` from
Google — which is how nearly everyone will arrive, because it is 55,167 of our 55,470
indexed pages — cannot reach the funnel explainer, the forecast model, the conference
reports, or the landing page, except by editing the URL bar.

The GA4 numbers corroborate it exactly. Over the 30 days to 2026-07-25: `/` 33 views,
`/funnel/` 15, `/methods.html` 13, top dated pages 7–9 each. Those are all top-entry
readers walking down. Case-page traffic exists — 22 distinct case pages drew views in
the window ending 07-27 — and none of it flows anywhere, because there is nowhere for
it to flow.

Two smaller defects found in the same audit:

- **`conferences/index.html` and `arguments/index.html` both ship the string
  `← All dashboards`, pointing at `/`.** Wrong label (the reader is in Conferences or
  Arguments) and wrong target (the site root is not the dashboards index). The string
  was copy-pasted from `dashboards/index.html`, which is the only place it reads
  correctly — the predictable outcome of three pages hand-rolling the same link with no
  shared component to inherit from.
- **`cases/` has no `index.html`.** Every other section has one. The directory holds
  55,167 files and returns a 404.

## Target information architecture

Three levels, no deeper. The site has no fourth level and a crumb trail that can grow
is one that eventually wraps.

```
/                                    landing — the five sections
├── /dashboards/     index → dash_YYYY-MM-DD.html      (dated leaf)
├── /conferences/    index → conf_YYYY-MM-DD.html      (dated leaf)
├── /arguments/      index → arg_YYYY.html             (dated leaf)
├── /cases/          index → NN-NNNN.html              (case page)  ← index is new
├── /funnel/         single page
└── /methods.html    single page
```

`cases/` gets an index because the breadcrumb needs a middle crumb to point at, and
because a browsable case list is the site's largest missing surface in its own right.
Scope it small: current term, split by the three docket buckets (paid, IFP,
applications), most recent first, with links to prior terms. It does not need to be
55,167 rows — it needs to not be a 404.

## Per-page-type specification

| page type | masthead | breadcrumb | prev/next | footer nav |
| --- | --- | --- | --- | --- |
| landing | ✓ | — | — | — |
| section index | ✓ active | — | — | — |
| dated leaf | ✓ active | ✓ | ✓ by date | — |
| case page | ✓ | ✓ | **no** | ✓ |
| funnel, methods | ✓ active | — | — | — |

The landing page carried no section links in its masthead while it *was* the section
list. Since the forecast moved to the top it carries them like every other page, and
the section list is a reference further down ("Explore the site", below).

### The landing page

Built by `build_dashboards.R` through `styled_index_page()`'s three landing-only
arguments (2026-11-11). Testers found the old page daunting: one 40rem column
five screens long, seven panels of equal weight, the forecast first and the map of
the site last.

- **Two columns from 62rem**, as wide as the masthead (60rem). The split is by
  length, not topic: the two longest panels, the forecast and Recent arguments,
  take the wide column; Recent decisions, Upcoming and Latest orders take the
  narrow one, so the columns end near one another (~1,760px against ~1,970px in
  the week measured; the wide column wraps less). Until 2026-11-12 the narrow column also held a Most-Read
  panel and Recent decisions stood in the wide one. (A past/future split was tried first: the
  forecast in the narrow column wrapped its question every 25 characters.)
- **One column below 62rem, in its own order** (`columns$phone`): decisions,
  forecast, orders, calendar, arguments. The columns become
  `display:contents`, so each panel's `.slot` is an item of one flex column and
  takes its `order`. On a phone Recent decisions leads because a first-time reader
  can follow it; on a wide screen the forecast still leads, on the first screen.
- **The page opens on the panels.** No visible title block (`title_block =
  FALSE`): no kicker, title, rule or dek. The masthead's wordmark names the site;
  the title stays as a visually hidden `<h1>` and the dek still writes the page's
  description.
- **The search box is in the masthead** (`search_masthead = TRUE`), in the
  wordmark's row, with the section links on their own row beneath; results drop
  over the page. On a phone the box is ~170px beside the wordmark and its results
  hang from the masthead at full width. `site_masthead(search=)` writes it; its CSS
  is in `INDEX_CSS`, not `NAV_CSS`, which every case page carries, and the
  masthead every other page gets is byte for byte unchanged. There is no
  questions-presented line in the masthead box; on this page the Question
  Presented search is linked from the newcomer line and from "Explore the
  site" (on the All Cases index and the 404 it is the line under the box).
- **"Live now"** stays full width above both columns.
- **A line for a newcomer** points at the Funnel explainer, and at the Question
  Presented search for a reader after an issue: a slot of its own
  (`start`) at the head of the narrow column, and first on a phone.
- **"Explore the site"** (`groups`): the section list in three groups (Follow the
  docket; Arguments and the Justices; How the forecasts work), side by side from
  48rem. The daily dashboards, the conference reports and the argument
  navigator keep their strip of the three latest pages under the row
  (`recent_grouped = TRUE` on the item, restored 2026-11-12); the Justices row
  does not. About is left out: the masthead carries it.
- The first panel starts about 115px down on a phone, just under the masthead (it
  was ~540px with the title block, and below the first screen before #312).

Every other caller of `styled_index_page()` passes none of these and renders as
before.

**Case pages get no prev/next.** Docket numbers are assigned in filing order, so
24-1121 and 24-1123 have nothing to do with 24-1122 — different parties, courts,
questions. The control would be cheap to build and would offer two doors that lead
nowhere the reader wanted, dressed as continuity. The sequence exists in the data but
not in the world. The meaningful adjacency for a case is its conference cohort; see
*Deferred* below.

## Components

Eight cards in the design system. Details, states and rationale live there; this is the
inventory.

- **Masthead** — wordmark + section links, `aria-current` on the active one,
  reuses the existing `.brule` double-rule as its divider. Reads `--nav-max`,
  which is now the single site-wide `SITE_NAV_MAX` (**60rem**) rather than each
  page's own container.

  It tracked the container until 2026-08-10, so the rule landed flush on the text
  column beneath it. That held at five links and failed at seven: measured in
  Chrome at 1440/1280/1024, the nav needs **654px**, a 40rem masthead offers
  **592px**, and every index page wrapped its nav onto a second line. The 44rem
  funnel fitted in exactly 654px — no slack, one label from the same fate. 54rem
  was already the widest value in use and left ~210px.

  It failed again at nine (2026-09-14, the Justices link): measured on the live
  page at 1440px, nine labels needed **833px** and the 54rem masthead offered
  **816px** inside its padding, so "About" wrapped on every page at every
  width. Two changes: "The Funnel" became "Funnel" (about 35px), and the
  masthead grew to **60rem**, 912px inside the padding, leaving ~115px — one
  more short label, not two. The widths that matter, for the next time:

  | links | nav needs | masthead inside padding | slack |
  | --- | --- | --- | --- |
  | seven (2026-08) | 654px | 54rem → 816px | 162px |
  | nine, "The Funnel" | 833px | 54rem → 816px | −17px, wraps |
  | nine, "Funnel" | ~798px | 60rem → 912px | ~115px |
  | ten, + "Interim" (2026-10-20) | 885px | 60rem → 912px | **~27px** |

  The tenth link spent most of what was left. Rather than widening the masthead
  further, `SITE_SECTIONS` now splits into **7 primary top-row links** (`Docket`,
  `Conferences`, `Relists`, `Interim`, `Arguments`, `Justices`, `Counsel`) plus
  a **zero-JS `<details class='snav-more'>` "More" menu** (`Orders`, `Opinions`,
  `Questions`, `Funnel`, `Model`, `About`). On mobile (`<= 640px`), `.snav`
  handles the horizontal scroll strip while `.snav-more` sits outside it inside
  `<nav class='snav-wrap'>` so the dropdown is never clipped by `overflow-x: auto`.
  When the active page lives inside "More", both its link (`aria-current='page'`)
  and the "More" summary (`.has-active`) carry the accent underline.

  Docket pages carry the masthead inline and pick the new label up on their next
  template bump; the width reaches them at once through `cases/style.css`.

  The cost, which is visible: on the 40rem index pages and the 44rem funnel the
  masthead and rule are now wider than the column beneath them. If that ever
  reads badly, the fix is to spend fewer characters on the nav, not to re-couple
  the width — recoupling just reintroduces the wrap at the next section.
- **Breadcrumb** — `Home › Cases › No. 24-1122`, plus a `BreadcrumbList` JSON-LD block.
  On a site whose search surface is 55k case pages, the JSON-LD is the highest-leverage
  200 bytes on the page and reuses the three strings the visible crumb already has.
- **Case footer** — keeps the supremecourt.gov link primary (it is what a practitioner
  came for), adds a labelled browse row beneath it.
- **Section nav** — section index header; the `← All dashboards` back-links are
  *deleted*, not corrected, because the masthead now says the same thing in one place.
- **Prev / next** — dated leaves only. Labels name the destination, never bare
  "Previous". Injected by `patch_prev_next()` as a **post-pass** after the section
  index is rebuilt, not at render time: no generator sees the complete sequence
  (the daily renders only the dates in the current fetch window,
  `render_conferences.R` only conferences on/after a cutoff), so computing
  neighbours during render would freeze each page's "next" at whatever existed the
  day it was written — every batch's newest page would permanently claim to be the
  most recent one. Each page emits an empty `<!--PNAV--><!--/PNAV-->` slot and the
  post-pass splices into it by string position, which makes it idempotent and
  self-healing. This is why dashboards get prev/next after all, rather than being
  the documented exception the first draft of this plan assumed.
- **Mobile patterns** — the whole stack at 390px, CSS only.
- **Type scale**, **Palette** — foundations.

### No JavaScript

The mobile nav is a horizontally scrolling strip under a mask-fade, not a drawer. A
drawer needs an open/close script, `aria-expanded`, a focus trap, `Escape` handling,
scroll locking and a resize reset — shipped to 55,167 static pages, and the site's
first render-blocking interactive element on exactly the pages Google measures for Core
Web Vitals. The strip costs six declarations, degrades to a wrapped list where
`mask-image` is unsupported, and leaves the two highest-traffic sections visible with no
tap. A drawer is what you reach for when the nav is too big to show; this nav is five
short words.

## Accessibility corrections to ride along

Measured against `--paper` `#f3ecdd`. Two shipping tokens fail WCAG AA (4.5:1) for
normal-size text:

| token | hex | ratio | used for | proposed | ratio |
| --- | --- | --- | --- | --- | --- |
| `--sienna` | `#b5651d` | **3.69** | every PDF link on every case page (`.tl-docs a`, 0.85rem) | `#a0591a` | 4.53 |
| `--faint` | `#8a8271` | **3.24** | timeline dates, refresh stamp, index counts | `#716b5d` | 4.50 |

`--sienna` is the more serious: it colours the links to the actual briefs, which for a
practitioner are the reason the page exists. Both replacements are the *lightest* value
that clears 4.5:1 — keeping 89% and 82% of the original lightness respectively, so
neither perceptibly changes the palette.

Also the token split, which turned out wider than the first audit showed —
**three** stylesheets, not two. `DOCKET_CSS` (`R/docket_page.R`) and `SCR_CSS`
(`R/interactive_theme.R`) both spelled the accent `--ox` and the muted ink
`--soft`; `INDEX_CSS` (`R/page_style.R`) spelled the same two values `--oxblood`
and `--ink-soft`. All three are now on the longer, self-describing pair.

Two `docs/` generators carried the palette too. `make_methods_note.R` writes
`docs/cert_model_methods.html`, which is copied to `site/methods.html` — so its
failing `--faint`/`--sienna` were shipping, at 8.5–9pt. Corrected.
`make_model_reference.R` output is not published; corrected anyway, so the
divergence has nowhere to creep back from.

`NAV_CSS` gives every `var()` a literal fallback (`var(--oxblood, var(--ox,
#8a2b2b))`), so a shared component renders correctly under either spelling. That is
what makes the migration safe to do incrementally rather than all at once.

All three are render-only one-line edits, and a `PAGE_TEMPLATE_VERSION` bump is already
required for the navigation work — so they cost nothing extra if done in the same pass.
That is the entire argument for doing them now rather than later.

## Rollout

All of the code shipped in one commit (`PAGE_TEMPLATE_VERSION` v14 → v15). What
remains is publishing, in two independent halves:

- **`daily.yml`** publishes the landing page, the three section indexes, the
  funnel, `methods.html`, the `/cases/` index, and the current term's recent case
  pages.
- **`rerender-dockets.yml`** publishes the back-catalogue at v15, then
  `fill-throttled-dockets.yml` mops up whatever throttling lost. Re-dispatch until
  zero remain.

**Order no longer matters.** The first draft of this plan made it matter: the case
breadcrumb links to `/cases/`, and only `build_dashboards.R` built that index, so
the daily had to run first or the re-render would publish tens of thousands of
links to a 404. That was a bad dependency and it bit immediately — the daily is
also the run that aborts on a throttled fetch, so the one workflow that could
create the index is the one that refuses to run on a bad day. `9e0a15c690` moved
`write_cases_index()` into `render_dockets_backfill.R` as well. Either workflow
can now go first; both are idempotent.

### The back-catalogue costs a full re-scrape, not a render-only pass

This plan originally called for `rerender-dockets.yml` with `reuse_from_runs` —
render-only from cached snapshots, ~20 minutes. **That option is usually not
available**, and the reason is worth writing down:

- `rerender-dockets.yml` uploads its term snapshots with `retention-days: 5`.
- A run dispatched *with* `reuse_from_runs` skips the fetch job entirely, so it
  uploads **nothing**. Two consecutive render-only runs leave no snapshot behind
  at all.

So by the time a template bump wants them, the snapshots are typically expired or
were never written. Budget for the full path: one runner per term, `max-parallel:
5`, ~3 hours, and re-dispatches for any term throttling takes out. `fail-fast:
false` and the render job is `if: always()`, so a lost term costs that term, not
the run.

If you want the cheap path to exist next time, dispatch a *fetching* re-render
(blank `reuse_from_runs`) within five days of needing it.

### Watch out

- The daily aborts before rendering when `fetch_is_degraded()` trips, and it does so
  often: 2026-07-27 04:11, 2026-07-29 03:47, and twice on 2026-07-30 (13:58 and
  14:13, losing 21.6% and 22.9% of 153 dockets). The exit is at the top of
  `build_dashboards.R`, *upstream* of `render_dockets_for()`, `write_cases_index()`,
  the landing-page render and the methods injection — so a degraded run publishes
  none of the navigation. Don't read an unchanged landing page as a broken template,
  and don't keep re-dispatching into an active throttling window; it is intermittent
  (2026-07-30 03:39 fetched 153/153 clean) and the next cron will usually get it.
- Verify step 3 on a handful of pages before dispatching the full re-render: an
  application docket (`NNA###`), a granted case, and a pre-template page that
  `fill-throttled-dockets.yml` has not yet reached.

## Deferred

**Contextual links on case pages** — "distributed for the conference of June 26, 2026",
linking to that conference report, plus the argument sitting for granted cases. This is
the strongest link the page could carry, and the edge already exists in the data:
`conf_2026-06-29.html` links out to 32 case pages. Inverting that index is cheap in
principle but needs conference membership threaded into `render_dockets_for()`, so it is
out of scope for this pass. It is the difference between a set of exits and an actual
graph — worth doing next.
