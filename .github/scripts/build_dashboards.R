# CI build: fetch the current term and render the daily petitions dashboards into
# $SITE_DIR/dashboards, then refresh the section index and the site landing page.
# Conferences are NOT rebuilt here (they need a multi-term case database); the
# existing conferences/ directory is preserved by the workflow's gh-pages
# checkout and simply linked from the landing page.
#
# Env: SITE_DIR (default "site"), TERM_YEAR (default "26").

suppressPackageStartupMessages({
  library(gt); library(gtExtras); library(tidyverse)
  library(httr2); library(jsonlite); library(pdftools); library(htmltools)
})

site_dir <- Sys.getenv("SITE_DIR", unset = "site")
term <- Sys.getenv("TERM_YEAR", unset = "26")
dash_dir <- file.path(site_dir, "dashboards")
dir.create(dash_dir, recursive = TRUE, showWarnings = FALSE)

# Keep the site's Google Analytics loader (referenced by every page's <head> as
# /analytics.js) in sync with the repo source. It persists on gh-pages between
# runs; re-asserting it here (like the workflow's CNAME) means a full rebuild
# can never silently drop tracking. Runs before the fetch so a throttle-degraded
# day (which exits early) still refreshes it.
if (file.exists("analytics.js"))
  file.copy("analytics.js", file.path(site_dir, "analytics.js"), overwrite = TRUE)
# The case-search matcher (/search.js), same reasoning: every page with the
# search box loads it, and the matcher is what makes the box worth typing in.
if (file.exists("search.js"))
  file.copy("search.js", file.path(site_dir, "search.js"), overwrite = TRUE)
# The landing page's live-argument panel (/live.js), same reasoning.
if (file.exists("live.js"))
  file.copy("live.js", file.path(site_dir, "live.js"), overwrite = TRUE)
# Client-side Saved Cases / Watchlist (/watch.js), same reasoning.
if (file.exists("watch.js"))
  file.copy("watch.js", file.path(site_dir, "watch.js"), overwrite = TRUE)
# The case pages' link to the decision under review (/below.js), same reasoning.
if (file.exists("below.js"))
  file.copy("below.js", file.path(site_dir, "below.js"), overwrite = TRUE)

# The social-card image, on the same re-assert-every-run principle. It is a
# committed static asset (docs/make_og_image.R regenerates it), and every page's
# og:image points at /og.png -- so a run that forgot it would leave the whole
# site advertising a card that 404s.
if (file.exists("og.png"))
  file.copy("og.png", file.path(site_dir, "og.png"), overwrite = TRUE)

# robots.txt, on the same re-assert-every-run principle and for the same reason:
# it is a root file nothing else writes, so a rebuild that forgot it would drop
# the only pointer crawlers have to the sitemap.
source("R/feeds.R")
write_robots(site_dir)


# The dashboard and fetch functions. A library: sourcing it runs nothing.
source("R/scotus_dash_new.R")

# Baseline (structural + Rule 10) cert-grant model for the per-petition forecast.
# Absent artifact -> NULL -> scotus_dash() simply omits the column.
source("R/cert_model.R")
source("R/petition_signals.R")   # resolve_petition_signals (Rule 10 from the petition PDF)
source("R/word_count.R")         # resolve_word_counts (the Rule 33.1(h) certificate)
source("R/argument_nav.R")       # classify_argument (for docket-page lifecycle)
source("R/docket_page.R")        # render_dockets_for
# classify_petition_events(), for the grants feed. argument_nav.R happens to pull
# cert_funnel.R in transitively, but three render entry points have already
# silently lost a feature by relying on transitive sourcing -- so it is named.
source("R/cert_funnel.R")
cert_models  <- load_cert_models("data")
grant_model  <- cert_models$baseline
counsel_ix   <- cert_models$counsel_index
cat("Baseline cert model:", if (is.null(grant_model)) "not found (no forecast column)" else "loaded", "\n")

# The daily fetches only the trailing ~50 dockets of each bucket, so `dates`
# below covers roughly the last fortnight and older dashboards are never
# re-rendered. That is right for a daily and wrong for a template or palette
# change: 18 dashboards from July 2026 sat on the old palette after the site was
# recoloured, because nothing had reason to rewrite them.
#
# DASH_FULL_TERM=1 fetches the whole term instead, which makes `dates` every
# docketing date in it and re-renders the lot. OT26 is ~600 requests, five
# minutes at the 2/s cap; an older, complete term is several thousand and should
# be paired with DASH_MIN_DATE.
#
# This is NOT a pure re-skin, and the dispatch description says so: a re-render
# recomputes every forecast against the current model and picks up dispositions
# that have landed since. The page keeps its date and gains today's estimates.
full_term <- tolower(Sys.getenv("DASH_FULL_TERM", "")) %in% c("1", "true", "yes")
cat("Fetching OT", term, if (full_term) "docket (FULL TERM)...\n" else "docket...\n")
ot <- if (full_term) get_scotus_term(term) else get_scotus_update(term)
cat("Cases fetched:", nrow(ot),
    "| unresolved:", attr(ot, "n_failed") %||% 0,
    "/", attr(ot, "n_attempted") %||% nrow(ot), "\n")

# Never publish a throttle-degraded fetch: exit cleanly and leave the site as-is.
if (fetch_is_degraded(ot)) {
  cat("Fetch degraded (throttling); not rendering. Existing site left unchanged.\n")
  quit(status = 0)
}

# Serve the cached fetch so per-date renders don't re-hit the API.
get_scotus_update <- function(year) ot
dates <- ot |> filter(!is.na(date)) |> distinct(date) |> arrange(date) |> pull(date)
# Floor for a full-term re-render, so a complete older term does not turn into a
# year of dashboards nobody asked for. Ignored on an ordinary daily, where the
# fetch window is already the limit.
dash_min <- Sys.getenv("DASH_MIN_DATE", "")
if (nzchar(dash_min)) {
  keep <- dates >= as.Date(dash_min)
  cat("Date floor", dash_min, "->", sum(keep), "of", length(dates), "date(s)\n")
  dates <- dates[keep]
}

# Resolve the Rule 10 signals (dissent below / circuit split) for the paid
# petitions in view, parsed from each petition PDF. The cache persists on the
# site so runs don't re-fetch. Defensive: any failure -> empty map -> score_case
# defaults the signals to FALSE, so a render never blocks on this.
signals_map <- list()
if (!is.null(grant_model)) {
  paid <- ot |> filter(type == "paid", !is.na(petition_url), nzchar(petition_url)) |>
    distinct(dkt, .keep_all = TRUE)
  sig <- tryCatch(resolve_petition_signals(
    paid$dkt, paid$petition_url,
    cache_path = file.path(dash_dir, "petition_signals_cache.json"),
    max_new = as.integer(Sys.getenv("PET_SIG_MAX_NEW", unset = "400")),
    refresh_v1_entries = TRUE),
    error = function(e) NULL)
  if (!is.null(sig)) signals_map <- setNames(
    lapply(seq_len(nrow(sig)), function(i) as.list(sig[i, ])), sig$dkt)
  cat("Petition Rule 10 signals resolved for", length(signals_map), "paid docket(s)\n")
  # The certified word count (Rule 33.1(h) certificate), read by the baseline's
  # word_band. Its own on-site cache, merged into each docket's signals entry.
  wc <- tryCatch(resolve_word_counts(
    paid$dkt, map_chr(paid$events, find_word_count_url),
    cache_path = file.path(dash_dir, "word_counts_cache.json"),
    max_new = as.integer(Sys.getenv("WORD_COUNT_MAX_NEW", unset = "400")),
    retry_unparsed = TRUE),
    error = function(e) NULL)
  if (!is.null(wc)) {
    signals_map <- attach_word_counts(signals_map, wc)
    cat("Word counts resolved for", sum(!is.na(wc$words)), "of", nrow(wc), "paid docket(s)\n")
  }
}

cat("Rendering", length(dates), "date(s) to", dash_dir, "\n")
for (i in seq_along(dates)) {
  d <- as.Date(dates[i], origin = "1970-01-01")
  scotus_dash(range = d, year = term, out_dir = dash_dir, model = grant_model,
              signals_map = signals_map, counsel_index = counsel_ix)
}
dashboard_index(dash_dir)

# The Court's order lists (R/orders_list.R, docs/order-lists.md). The daily owns
# orders/: two listing requests (current and prior Term), then only the PDFs the
# manifest does not hold -- on an ordinary day none, on a Monday one. The first
# run pulls a Term's worth (~100 documents), which ORDERS_MAX_NEW bounds. Never
# fatal: a throttled listing costs the panel a run, not the dashboards.
#
# Parsed BEFORE the docket pages render: each case page links the order lists
# that named it, and that link is in the page's manifest key. A Monday list
# parsed after the render would reach a denied docket's page only the next time
# some run happened to re-render it.
source("R/orders_list.R")
ord_terms <- trimws(strsplit(Sys.getenv("ORDERS_TERMS", ""), "[,[:space:]]+")[[1]])
ord_terms <- if (length(ord_terms) && any(nzchar(ord_terms))) ord_terms[nzchar(ord_terms)] else orders_terms()
ord <- tryCatch(update_orders(site_dir, terms = ord_terms,
                              max_new = as.integer(Sys.getenv("ORDERS_MAX_NEW", "250"))),
                error = function(e) { cat("Order lists: update failed:", conditionMessage(e), "\n"); NULL })
if (!is.null(ord)) cat(sprintf("Order lists: %d listed for Terms %s | %d new parsed | %d failed | %d in manifest\n",
                               ord$listed, paste(ord_terms, collapse = ","), ord$new, ord$failed, ord$total))

# Docket pages for the current-term cases just fetched (incremental: only dockets
# whose page changed are rewritten). Keeps /cases/ current for the daily links.
render_dockets_for(ot, site_dir)

# The watch list: dockets the weekly conferences run flagged as able to produce
# an opinion soon -- argued and undecided, or a live emergency application --
# fetched here by name so a Thursday opinion is on the landing page Thursday and
# not the following Monday. A few dozen requests at the June peak, zero in
# October, through the same paced fetcher as everything else. Never fatal: a
# throttled watch fetch costs the panel a day, not the dashboards.
# See R/site_decisions.R and docs/recent-decisions.md.
source("R/site_decisions.R")
watch <- setdiff(read_watch(file.path(site_dir, "arguments", WATCH_FILE)), ot$dkt)
watch_cases <- NULL
if (length(watch)) {
  cat("Watch list:", length(watch), "docket(s) to fetch by name\n")
  watch_cases <- tryCatch(fetch_cases(watch), error = function(e) {
    cat("watch fetch failed:", conditionMessage(e), "-- panel falls back to the weekly manifest\n")
    NULL
  })
  if (!is.null(watch_cases) && nrow(watch_cases)) {
    cat("Watch fetched:", nrow(watch_cases), "of", length(watch),
        "| unresolved:", attr(watch_cases, "n_failed") %||% 0, "\n")
    # Their case pages too, so /cases says "Decided" the same day the panel does.
    render_dockets_for(watch_cases, site_dir)
  }
}
# The original-jurisdiction docket (22O###): the LIVE ones -- any activity in
# the last two years, from the manifest the weekly run writes -- fetched by name
# so their pages keep up between weekly runs, plus a three-number probe above
# the highest known docket. A dozen requests at most; none until the weekly has
# seeded cases/original.json. The daily never writes that manifest. Never
# fatal. See R/original_dockets.R and docs/original-jurisdiction.md.
source("R/original_dockets.R")
orig_dkts <- setdiff(originals_to_fetch(site_dir, live_only = TRUE), watch)
orig_cases <- NULL
if (length(orig_dkts)) {
  cat("Original docket:", length(orig_dkts), "live docket(s) to fetch by name\n")
  orig_cases <- tryCatch(fetch_cases(orig_dkts), error = function(e) {
    cat("original docket fetch failed:", conditionMessage(e), "-- pages left as they are\n")
    NULL
  })
  if (!is.null(orig_cases) && nrow(orig_cases)) {
    cat("Original docket fetched:", nrow(orig_cases), "of", length(orig_dkts),
        "| unresolved:", attr(orig_cases, "n_failed") %||% 0, "\n")
    render_dockets_for(orig_cases, site_dir)
  }
}
# Dockets named in the last two days' order lists and miscellaneous orders,
# fetched by name so a grant (or a denial) of an older petition reaches its case
# page the day it is ordered rather than at the next weekly run. Grants and GVRs
# first, capped (R/orders_list.R, recent_order_dockets). Never fatal.
ord_dkts <- tryCatch(recent_order_dockets(site_dir,
                       max_n = as.integer(Sys.getenv("ORDERS_REFETCH_MAX", "300"))),
                     error = function(e) { cat("Order dockets: listing failed:", conditionMessage(e), "\n"); character() })
ord_dkts <- setdiff(ord_dkts, c(ot$dkt, watch, orig_dkts))
if (length(ord_dkts)) {
  cat("Order dockets:", length(ord_dkts), "docket(s) named in recent orders to fetch by name\n")
  ord_cases <- tryCatch(fetch_cases(ord_dkts), error = function(e) {
    cat("order docket fetch failed:", conditionMessage(e), "-- pages left as they are\n")
    NULL
  })
  if (!is.null(ord_cases) && nrow(ord_cases)) {
    cat("Order dockets fetched:", nrow(ord_cases), "of", length(ord_dkts),
        "| unresolved:", attr(ord_cases, "n_failed") %||% 0, "\n")
    render_dockets_for(ord_cases, site_dir)
  }
}
# The daily's own manifest: decisions among the watch dockets AND among the
# trailing fetch (a fast emergency application can be decided inside it). Kept
# separate from the weekly run's file -- two pipelines writing one path on
# different schedules is a race -- and merged at read time below.
seen <- bind_rows(ot, watch_cases, orig_cases, if (exists("ord_cases")) ord_cases)
# The Granted & Noted List manifest the weekly wrote, for the separate-writings
# line on an argued decision (R/granted_noted.R). Read only; never fetched here.
source("R/granted_noted.R")
daily_dec <- recent_decisions(seen, gn = read_granted_noted(site_dir))
write_decided(daily_dec, file.path(dash_dir, DECIDED_FILE))
cat("Decisions seen by the daily:", nrow(daily_dec), "\n")

# Opinion Watch (R/opinion_watch.R): refresh on the daily run using the Granted
# & Noted manifest overlaid with dashboards/decided.json so a 10 a.m. opinion
# drops off the watch list and credits its author the same morning. Never fatal.
tryCatch({
  source("R/justices.R")
  source("R/opinion_watch.R")
  gn_ow <- read_granted_noted(site_dir)
  if (nrow(gn_ow)) {
    ow <- write_opinion_watch(site_dir, gn_ow)
    if (!is.null(ow)) cat("Opinion Watch refreshed:", nrow(ow$out), "case(s) awaiting decision\n")
  }
}, error = function(e) cat("Opinion Watch refresh skipped:", conditionMessage(e), "\n"))

# The Interim page (R/applications.R): rebuilt from the nightly's snapshot,
# with every application it lists as undecided re-read by name -- a few dozen
# requests -- and the applications this run already holds laid over it. Their
# case pages too, so a ruling reaches both the same day. Never fatal: the
# nightly's page stands.
tryCatch({
  source("R/counsel_table.R")   # petitioner_gov_side(): the applicant's side
  source("R/applications.R")
  ad <- applications_daily(site_dir, bind_rows(ot, watch_cases, if (exists("ord_cases")) ord_cases))
  if (!is.null(ad)) {
    cat(sprintf("Interim applications: %d undecided re-read (%d fetched) | %d fresh row(s) | %d pending\n",
                ad$refetched, ad$got, ad$fresh, ad$pending))
    if (!is.null(ad$cases) && nrow(ad$cases)) render_dockets_for(ad$cases, site_dir)
  }
}, error = function(e) cat("Interim applications skipped:", conditionMessage(e), "\n"))

# The /cases/ browse index. Must exist before any page links to it: the case
# breadcrumb's middle crumb points at /cases/, which returned a 404 until now.
write_cases_index(file.path(site_dir, "cases"))

# Client-side Saved Cases status index (cases/watch_status.json). Refreshed
# incrementally from every docket this run fetched so /saved.html and index.html
# show live posture, upcoming Court dates and "Updated" badges without a server.
source("R/watch_list.R")
tryCatch({
  w_cases <- bind_rows(
    seen,
    if (exists("ord_cases") && !is.null(ord_cases)) ord_cases,
    if (exists("ad") && !is.null(ad) && !is.null(ad$cases)) ad$cases
  )
  n_ws <- update_watch_status(w_cases, site_dir, models = cert_models,
                              signals_map = signals_map)
  cat("Watchlist status index:", n_ws, "docket(s)\n")
}, error = function(e) cat("Watchlist status index skipped:", conditionMessage(e), "\n"))

# Question Presented search and the case pages' "Similar questions"
# (R/qp_index.R, docs/qp-search.md): /questions/ and /qp.js. After the docket
# pages, since a question is indexed only if its case page exists; a no-op when
# no cache, caption or subject label changed since the last build.
source("R/qp_index.R")
write_qp_index(site_dir)

# Refresh the site landing page (links the sections that exist). Each category
# also shows its three most recent pages in a compact strip beneath the link.
# Date-keyed sections (daily, conferences) sort by their YYYY-MM-DD; the
# argument navigator is one page per Term, keyed by year.
date_key   <- function(f) as.Date(str_extract(f, "\\d{4}-\\d{2}-\\d{2}"))
year_key   <- function(f) as.integer(str_extract(f, "\\d{4}"))
short_date <- function(f) { d <- date_key(f)
  paste(format(d, "%b"), as.integer(format(d, "%d"))) }  # "Jul 14", "Jul 3"
arg_label  <- function(f) paste0("OT", str_extract(f, "\\d{4}"))

items <- list(list(href = "dashboards/", label = "Daily Petitions & Applications",
                   meta = "new filings", group = "docket", recent_grouped = TRUE,
                   recent = recent_children(
                     dash_dir, "^dash_\\d{4}-\\d{2}-\\d{2}\\.html$",
                     date_key, short_date, "dashboards/")))
if (dir.exists(file.path(site_dir, "conferences"))) {
  items <- c(items, list(list(href = "conferences/", label = "Conference Reports",
                              meta = "cases distributed for consideration", group = "docket",
                              recent_grouped = TRUE,
                              recent = recent_children(
                                file.path(site_dir, "conferences"),
                                "^conf_\\d{4}-\\d{2}-\\d{2}\\.html$",
                                date_key, short_date, "conferences/"))))
}
# Directly after the conference reports, which is what it is a view onto: the
# reports are one conference at a time, this is every petition still in the pile.
#
# Guarded on the FILE, not the directory. relist_watch() deliberately writes
# nothing when no petition is currently relisted -- a page reading "0 cases" is
# worse than no page -- so an empty relists/ directory can outlive its index, and
# a dir.exists() guard would link to a 404. Every other section here is guarded
# the same way for the same reason, except the ones whose renderer always emits.
if (file.exists(file.path(site_dir, "relists", "index.html"))) {
  items <- c(items, list(list(href = "relists/", label = "Relist Tracker",
                              meta = "still under consideration", group = "docket")))
}
# The other half of the Court's docket: stays, injunctions and the rest of the
# interim ("emergency") docket. Written by the nightly conferences run, so
# guarded on the file like the Relist Tracker.
if (file.exists(file.path(site_dir, "applications", "index.html"))) {
  items <- c(items, list(list(href = "applications/", label = "Emergency Applications",
                              meta = "requests for stays and injunctions", group = "docket")))
}
if (dir.exists(file.path(site_dir, "arguments"))) {
  items <- c(items, list(list(href = "arguments/", label = "Oral Argument Navigator",
                              meta = "granted cases by sitting", group = "court",
                              recent_grouped = TRUE,
                              recent = recent_children(
                                file.path(site_dir, "arguments"),
                                "^arg_\\d{4}\\.html$",
                                year_key, arg_label, "arguments/"))))
}
# The Justices, directly after the arguments they decide. Guarded on the
# index file like the others: the section is written by the weekly and by
# render-justices.yml, never by this run.
if (file.exists(file.path(site_dir, "justices", "index.html"))) {
  items <- c(items, list(list(href = "justices/", label = "The Justices",
                              meta = "opinions and agreement by Term", group = "court",
                              recent = recent_children(
                                file.path(site_dir, "justices"),
                                "^ot\\d{4}\\.html$",
                                year_key, arg_label, "justices/"))))
}
if (file.exists(file.path(site_dir, "cases", "index.html"))) {
  items <- c(items, list(list(href = "cases/", label = "All Cases",
                              meta = "browse by Term", group = "docket")))
}
# The Question Presented search, beside All Cases: that finds a case by name,
# this finds petitions by issue. Written above by write_qp_index().
if (file.exists(file.path(site_dir, "questions", "index.html"))) {
  items <- c(items, list(list(href = "questions/", label = "Search by Issue",
                              meta = "search by question presented", group = "docket")))
}
# The advocates, after the case-shaped sections and before the two explainers:
# it is a view onto the same petitions cut a different way, not a guide to the
# site.
if (file.exists(file.path(site_dir, "counsel", "index.html"))) {
  items <- c(items, list(list(href = "counsel/", label = "The Counsel Table",
                              meta = "who files, who wins", group = "forecast")))
}
if (dir.exists(file.path(site_dir, "funnel"))) {
  items <- c(items, list(list(href = "funnel/", label = "The Cert Funnel",
                              meta = "the explainer", group = "forecast")))
}
# Publish the self-contained model methods note and link it last.
if (file.exists("docs/cert_model_methods.html")) {
  file.copy("docs/cert_model_methods.html", file.path(site_dir, "methods.html"),
            overwrite = TRUE)
  # Patch the nav in at copy time, not in the checked-in source: that file is a
  # hand-maintained document, and this way a regenerated one picks the masthead
  # up automatically rather than silently losing it. methods.html was one of the
  # two page types with zero internal links.
  inject_masthead(file.path(site_dir, "methods.html"), active = "/methods.html")
  items <- c(items, list(list(href = "methods.html", label = "The Forecast Model",
                              meta = "methods & validation", group = "forecast")))
}
# The Forecast Scorecard: written further down this script and by the nightly
# conferences run, so on the very first publish it is not there yet and is
# listed from the next run on.
if (file.exists(file.path(site_dir, "scorecard", "index.html"))) {
  items <- c(items, list(list(href = "scorecard/", label = "Forecast Scorecard",
                              meta = "grading the forecasts", group = "forecast")))
}
# The About page: authorship, the repository, and the address to send corrections
# to. Written unconditionally (it has no external dependency) and listed last, so
# the sections a reader came for stay above it.
write_about_page(file.path(site_dir, "about.html"))
write_saved_page(file.path(site_dir, "saved.html"))

# The 404. GitHub Pages serves it for any path it cannot resolve, so it is a
# root file nothing else writes -- same re-assert-every-run reasoning as
# robots.txt and og.png. Deliberately NOT added to `items`: it is not a section
# a reader chooses, and listing it on the landing page would be odd.
write_404_page(file.path(site_dir, "404.html"))
items <- c(items, list(list(href = "saved.html", label = "Saved Cases",
                            meta = "your browser watchlist", group = "docket"),
                       list(href = "about.html", label = "About",
                            meta = "who makes this")))
# There is no most-read panel (removed 2026-11-12, at the editor's request).
# R/site_analytics.R and most_read_panel() remain, unused, should it return.

# Likeliest grants: the week's newly-docketed paid-docket cases the baseline
# structural model rates furthest above its base rate. Same model and the same
# score_case() call the daily dashboard's "Grant forecast" column uses, so the
# home page and the dashboard cannot show different numbers for one case.
source("R/site_forecast.R")
source("R/site_calendar.R")
# Two windows, scored separately. The wider one is not a superset that could be
# filtered down: top_forecast_cases() applies its own lift floor and suppression
# rule per call, so 28 days can carry a panel on a week when 7 days cannot.
# "All pending": every pending paid-docket case the site holds, from the manifest
# the weekly conferences run writes (write_pending_forecasts, R/site_forecast.R).
# Re-checked here by name -- a Monday order list denies dozens of the petitions
# it names -- before the top rows are shown. A couple of dozen paced requests,
# skipping any docket this run has already fetched. Never fatal.
#
# Plus this run's own window. The manifest is as old as the last weekly, and
# a case docketed after that fetch is not in it: 26-304 was docketed on
# September 8, led the 7-day window at 80% that evening, and was absent from
# the "All pending" window beside it. The daily's ~150 fresh dockets are scored
# with the same function the weekly uses and merged in ahead of the manifest,
# so the window is never a week behind the one next to it. Those rows need no
# re-fetch: they were fetched this run.
pend_all <- tryCatch({
  pf <- read_pending_forecasts(file.path(site_dir, "conferences", PENDING_FORECASTS))
  cat("Pending forecasts manifest:", nrow(pf), "row(s)\n")
  # The same signals map as the 7- and 28-day windows, word counts included,
  # so one case cannot read two numbers on one page (see score_pending_cases).
  fresh <- tryCatch(score_pending_cases(ot, grant_model, site_dir, counsel_index = counsel_ix,
                                        signals_map = signals_map),
                    error = function(e) { cat("pending window scoring failed:", conditionMessage(e), "\n"); NULL })
  if (!is.null(fresh) && nrow(fresh))
    cat("This run's window:", nrow(fresh), "pending paid-docket case(s) scored; top",
        fresh$dkt[1], sprintf("(%.1f%%)", 100 * fresh$prob[1]), "\n")
  pf <- merge_pending_forecasts(pf, fresh)
  if (nrow(pf)) {
    cand <- head(pf, PENDING_VERIFY)
    have <- bind_rows(ot, watch_cases, orig_cases)
    need <- setdiff(cand$dkt, have$dkt)
    got <- if (length(need)) tryCatch(fetch_cases(need), error = function(e) {
      cat("pending re-fetch failed:", conditionMessage(e), "\n"); NULL }) else NULL
    fetched <- bind_rows(have[have$dkt %in% cand$dkt, ], got)
    pending_forecast_rows(verify_pending(cand, fetched), site_dir)
  } else pending_forecast_rows(pf, site_dir)
}, error = function(e) { cat("All-pending window failed:", conditionMessage(e), "\n"); NULL })
cat("All-pending window:", if (is.null(pend_all) || !nrow(pend_all)) "none" else paste(nrow(pend_all), "row(s)"), "\n")

sharpest <- top_forecast_cases(ot, grant_model, site_dir,
                               signals_map = signals_map,
                               counsel_index = counsel_ix, n = 5L)
sharpest_long <- top_forecast_cases(ot, grant_model, site_dir,
                                    signals_map = signals_map,
                                    counsel_index = counsel_ix, n = 5L,
                                    days = FORECAST_WINDOW_LONG)

# One-line questions for the rows, from the QP caches already on the site. Read
# AFTER scotus_dash() has run, so dashboards/qp_cache.json holds this run's
# freshly-extracted petitions; the conference cache backs it for anything older
# than the daily's fetch window, which is most of the 28-day list.
qp_lines <- tryCatch(qp_lines_from_cache(c(
  file.path(site_dir, "conferences", "qp_cache.json"),
  file.path(site_dir, "arguments",   "qp_cache.json"),
  file.path(site_dir, "dashboards",  "qp_cache.json"))), error = function(e) character())
cat("Front-page questions available for", length(qp_lines), "docket(s)\n")

note_for <- function(days) sprintf(paste0(
  # "paid-docket cases", not "paid petitions": the paid docket carries 28 U.S.C.
  # 1253 direct appeals alongside petitions, and the first two entries this panel
  # ever published were the Allen redistricting APPEALS. Calling them petitions
  # on the front page was wrong in the same way the model's cue text was.
  "The paid-docket cases filed in the last %d days with the highest odds of being granted. ",
  "The average is %.1f%%."),
  days, 100 * grant_model$base_rate)

# "Upcoming at the Court". Read from manifests the conference and argument
# renderers wrote -- see R/site_calendar.R for why this is a file and not a
# computation. Filtered against today on every build, so a manifest written a
# week ago cannot advertise a conference that has already happened.
#
# Opinion days live in dashboards/upcoming_opinions.json (owned exclusively by
# daily.yml, which runs three times a day): the Court often adds "The Court may
# announce opinions" to a sitting day's "Today at the Court" panel the afternoon
# before, while leaving the calendar grid label as "Argument Day".
source("R/court_calendar.R")
up_op_path <- file.path(dash_dir, "upcoming_opinions.json")
up_op <- tryCatch(
  upcoming_opinions(fetch_upcoming_opinions(cal = read_court_calendar(site_dir))),
  error = function(e) { cat("Upcoming opinion days skipped:", conditionMessage(e), "\n"); NULL }
)
if (!is.null(up_op)) {
  write_upcoming(up_op, up_op_path)
  cat("Upcoming opinion days:", nrow(up_op),
      if (nrow(up_op)) paste0(" (next ", format(up_op$date[1], "%b %e"), ")") else "", "\n")
}
upcoming <- tryCatch(read_upcoming(c(
  file.path(site_dir, "conferences", "upcoming.json"),
  file.path(site_dir, "conferences", "upcoming_orders.json"),
  up_op_path,
  file.path(site_dir, "arguments",   "upcoming.json"))), error = function(e) NULL)
cat("Upcoming events on the landing page:",
    if (is.null(upcoming)) 0 else nrow(upcoming), "\n")
calendar <- calendar_panel(
  upcoming,
  note = "The next conferences, order lists, opinion days and argument days on the Court's calendar.")

# New oral arguments, the day they are heard. The Court posts each transcript
# that afternoon; the weekly conferences run builds the argument pages, so an
# argument used to wait up to a week. Here the daily reads the current Term's
# transcript feed (two requests), parses any new transcript, fetches its docket
# by name, writes just those argument pages and arguments/recent.json (the
# homepage panel below), and asks align-arguments.yml to time the lines now
# rather than at its next six-hourly slot. Never fatal: a failure here costs the
# panel a run, not the dashboards. See docs/argument-transcripts.md.
source("R/argument_transcript.R")
source("R/argument_lean.R")
source("R/argument_sides.R")
source("R/argument_reader.R")
new_args <- tryCatch({
  before <- names(read_transcript_index(site_dir))
  upd <- update_transcripts(site_dir, argument_term(Sys.Date()),
                            max_new = as.integer(Sys.getenv("TRANSCRIPTS_MAX_NEW", unset = "12")))
  idx_now <- read_transcript_index(site_dir)
  # New arguments, and existing ones whose transcript the Court re-posted
  # (update_transcripts() reports every key it wrote).
  nk <- union(setdiff(names(idx_now), before), intersect(attr(upd, "parsed") %||% character(), names(idx_now)))
  if (length(nk)) {
    need <- setdiff(unique(unlist(lapply(idx_now[nk], function(e) c(e$dkt, unlist(e$dkts))))), ot$dkt)
    got <- if (length(need)) tryCatch(fetch_cases(need), error = function(e) NULL) else NULL
    # Score newly parsed arguments with Jev (incremental, never fatal).
    tryCatch(refresh_lean_scores(site_dir, max_new = 12L), error = function(e) NULL)
    render_argument_readers(site_dir, bind_rows(ot, got), only_keys = nk, fetch_max = 0L)
    # Their case pages, now that readers.json names the argument page: the link
    # ("Argued ... Listen and read") is in a case page's render key, but nothing
    # re-renders an argued docket's page until the weekly run -- the trailing
    # fetch rendered its own dockets above, before readers.json had the entry.
    # 25-170 and 25-735 went a day without the link (5 Oct 2026).
    argued <- unique(unlist(lapply(idx_now[nk], function(e) c(e$dkt, unlist(e$dkts)))))
    held <- bind_rows(ot, got)
    render_dockets_for(held[held$dkt %in% argued, , drop = FALSE], site_dir)
    # Line times: tell daily.yml there is something to align. It dispatches
    # align-arguments.yml AFTER its publish step, so the aligner finds the new
    # transcript on gh-pages; dispatching from here raced the publish.
    go <- Sys.getenv("GITHUB_OUTPUT")
    if (nzchar(go)) cat("new_args=true\n", file = go, append = TRUE)
    cat("Alignment to be dispatched after publish for:", paste(nk, collapse = ", "), "\n")
  }
  nk
}, error = function(e) { cat("New arguments skipped:", conditionMessage(e), "\n"); character() })
cat("New oral arguments this run:", if (length(new_args)) paste(new_args, collapse = ", ") else "none", "\n")
recent_args <- tryCatch(arguments_panel(site_dir), error = function(e) {
  cat("Recent arguments panel failed:", conditionMessage(e), "\n"); NULL })
cat("Recent arguments on the landing page:", if (is.null(recent_args)) "none in window" else "yes", "\n")
# The live-audio panel: written hidden for the argument days of the next three
# weeks; /live.js shows it only while the Court's stream is live. Each case
# names its counsel from the Court's Day Call, read fresh here for the window
# (R/argument_calendar.R, day_calls_ahead -- read-only; the weekly run owns
# daycalls.json).
source("R/argument_calendar.R")
live_dc <- tryCatch(day_calls_ahead(site_dir), error = function(e) {
  cat("Day Calls for the live panel unavailable:", conditionMessage(e), "\n"); NULL })
cat("Day Call rows for the live panel:", if (is.null(live_dc)) 0 else nrow(live_dc), "\n")
live_arg <- tryCatch(live_argument_panel(site_dir, daycalls = live_dc), error = function(e) {
  cat("Live argument panel failed:", conditionMessage(e), "\n"); NULL })
cat("Live argument panel:", if (is.null(live_arg)) "no argument day in window" else "armed", "\n")

# "Recent decisions". The daily's manifest first, so a decision it fetched today
# outranks the weekly run's copy of the same docket; the window and the row cap
# are applied here, on every build.
decided <- tryCatch(read_decided(c(
  file.path(dash_dir, DECIDED_FILE),
  file.path(site_dir, "arguments", DECIDED_FILE))), error = function(e) NULL)
cat("Recent decisions on the landing page:",
    if (is.null(decided)) 0 else length(unique(decided$group)), "\n")
# The site's own opinion pages, where built (opinions/index.json): the panel
# links those and keeps the Court's PDF beside them. Read from the checkout, so
# a page built by tonight's conferences run is linked by the next daily.
opinion_pages <- tryCatch({
  oi <- jsonlite::fromJSON(file.path(site_dir, "opinions", "index.json"), simplifyVector = FALSE)
  hrefs <- vapply(oi, function(e) e$href %||% NA_character_, character(1))
  # Only what is on disk: the panel must not link a page that is not there.
  hrefs[!is.na(hrefs) & file.exists(file.path(site_dir, sub("^/", "", hrefs)))]
}, error = function(e) character())
cat("Opinion pages the panel can link:", length(opinion_pages), "\n")
decisions <- decisions_panel(
  decided,
  opinions = as.list(opinion_pages),
  note = "The Court's most recent written opinions.",
  more = "<a href='arguments/'>All argued cases &rarr;</a>")

# The Court's order lists: fetched and parsed further up, before the docket
# pages, and rendered here, after them, so an order page links every case page
# this run wrote.
tryCatch(render_orders(site_dir), error = function(e) cat("Order lists: render failed:", conditionMessage(e), "\n"))
orders <- tryCatch(orders_panel(site_dir), error = function(e) { cat("Order lists: panel failed:", conditionMessage(e), "\n"); NULL })
cat("Latest orders on the landing page:", if (is.null(orders)) "none in window" else "yes", "\n")

# The Forecast Scorecard (R/scorecard.R), rebuilt from the order lists just
# parsed, so a conference is scored the day its list is released rather than
# at the next nightly run. The daily holds no distributions, so case details
# carry forward from the last scorecard.json the conferences run wrote.
tryCatch({
  source("R/forecast_log.R")
  source("R/scorecard.R")
  sc <- write_scorecard(site_dir)
  cat(sprintf("Scorecard: %s | %d conference(s), %d scored | %d ledger row(s)\n",
              sc$term %||% "-", sc$conferences, sc$decided %||% 0L, sc$cases))
}, error = function(e) cat("Scorecard: skipped:", conditionMessage(e), "\n"))

# Subject areas for the two ranked panels (R/subject_area.R). scotus_dash() and
# the docket render above have already classified this run's new QPs, so this
# only reads the file.
subjects <- tryCatch(load_subjects(site_dir), error = function(e) character())

sharpest_panel <- forecast_panel(
  sharpest, sharpest_long,
  qp = qp_lines,
  subjects = subjects,
  heading = "Likeliest grants",
  note_short = note_for(FORECAST_WINDOW_DAYS),
  note_long  = note_for(FORECAST_WINDOW_LONG),
  all = pend_all,
  note_all = sprintf(paste0(
    "The pending paid-docket cases with the highest odds of being granted. ",
    "The average is %.1f%%."),
    100 * grant_model$base_rate),
  links = paste0(
    "<a href='dashboards/'>All petitions this week &rarr;</a>",
    "&nbsp;&middot;&nbsp;<a href='methods.html'>How the forecast works &rarr;</a>"))

styled_index_page(
  file.path(site_dir, "index.html"),
  title = "Supreme Court Report",
  kicker = "A window on the Court's docket",
  heading = "Supreme Court Report",
  # Concrete rather than aspirational: testers could not tell what the page was
  # FOR. This says what it holds, in the order the page now presents it.
  #
  # A literal em dash, not "&mdash;". styled_index_page() puts the dek through
  # tags$p(), and htmltools escapes the text children of a tag -- an entity here
  # ships as "&amp;mdash;" and prints itself at the reader. smarten() converts
  # quotes, not dashes, so it will not rescue one either.
  dek = paste("Every case the Supreme Court is asked to hear, what it asks, and the odds",
              "it is granted \u2014 rebuilt three times a day from the Court's own docket."),
  items = items,
  new_tab = FALSE,
  search = TRUE,
  # The box stands in the masthead, beside the wordmark (2026-11-11): the
  # search is the door to 56,000 case pages and a returning reader wants a case
  # before a forecast, and there it costs the page no height at all, so the page
  # opens on the panels.
  search_masthead = TRUE,
  # The section nav rides at the top here as it does everywhere else. It used to
  # be suppressed -- "this page IS the section list, and repeating it 200px above
  # itself is noise" -- and that was right while the section list WAS the
  # navigation. Leading with the forecast inverts it: the nav is now how a reader
  # leaves this page, and the list below is a reference with descriptions the
  # nav's one-word labels cannot carry. Testers reported not knowing what to do
  # with the page; having somewhere to go, above the fold, is most of the answer.
  wordmark_only = FALSE,
  # The visible follow-by-feed line. Only the landing page carries it: the feeds
  # were shipped with autodiscovery alone, which made them findable by software
  # and invisible to readers. The section indexes are deliberately left alone --
  # one quiet line where people arrive, not a subscribe prompt on every page.
  feeds = TRUE,
  # "Live now" leads, full width, and is hidden unless the Court is streaming an
  # argument at the moment the page is read (/live.js decides).
  #
  # The other panels stand in two columns from 62rem (2026-11-11; docs/
  # navigation.md, "The landing page"): testers found the one long column
  # daunting. The two longest panels, the forecast and Recent arguments, take
  # the wide column; Recent decisions, the calendar and the orders take the
  # narrow one, which keeps the columns near one length (2026-11-12, when the
  # most-read panel went: ~1,760px against ~1,970px in the week measured). The forecast still leads the wide
  # column, on the first screen. On a phone Recent decisions leads instead:
  # it is the panel a first-time reader can follow without knowing what a paid
  # docket or a base rate is. Any panel may be NULL (a quiet week, the summer
  # recess) and its slot is simply left out.
  panel_top = live_arg,
  # No visible title block (2026-11-11): the masthead's wordmark already names
  # the site, and the kicker, a 3.6rem title and the dek cost a first screen
  # that the search box and the panels can use. The title stays as a hidden
  # <h1>; the dek above still writes the page's description.
  title_block = FALSE,
  groups = c(docket = "Follow the docket", court = "Arguments and the Justices",
             forecast = "How the forecasts work"),
  columns = list(
    main = list(forecast = sharpest_panel, arguments = recent_args),
    # The newcomer's line heads the narrow column, beside the forecast's
    # heading; on a phone it is the first thing under the masthead. The
    # Question Presented search shares it: the masthead box finds a case by
    # name and cannot carry the line the in-page box does.
    side = list(start = tags$p(class = "start", HTML(paste0(
                  "New to the Court? <a href='funnel/'>Start with how a case reaches it</a>,",
                  " or read what it did this week.",
                  " Looking for an issue rather than a case?",
                  " <a href='questions/'>Search the questions presented</a>."))),
                watch = watch_home_panel(),
                decisions = decisions, calendar = calendar, orders = orders),
    phone = c("start", "watch", "decisions", "forecast", "orders", "calendar", "arguments")),
  # Canonical URL for this page (see social_meta()).
  path = "/"
)

# Feeds and sitemaps, last: both enumerate what is on disk, so they have to run
# after every renderer above has finished writing.
#
# Neither is allowed to take the daily down. A malformed feed is a bad day for
# feed readers; a failed publish is a bad day for the site, and the dashboards
# are the reason anyone is here.
tryCatch({
  # The daily can only ever see a grant on a case still inside its trailing-51
  # fetch window -- a cert-before-judgment grant, say. The weekly conferences run
  # is what populates this properly, from full-term data. Contributing here too
  # costs nothing and occasionally catches one a week early.
  n_new <- update_grants_cache(site_dir, ot)
  fw <- write_site_feeds(site_dir)
  cat("Feeds:", paste(basename(unlist(Filter(Negate(is.null), fw))), collapse = ", "),
      sprintf("(+%d grant(s) into %s)\n", n_new, GRANTS_CACHE))
  # A source that failed is left out of the feeds rather than sinking them; say
  # so where it will be seen. `::warning::` is a GitHub annotation -- it shows on
  # the run's summary page, not only deep in this step's log.
  for (f in attr(fw, "failed")) cat("::warning title=Feed source skipped::", f, "\n", sep = "")
}, error = function(e) {
  # Still non-fatal to the daily, but no longer silent: both feeds sat frozen for
  # 26 days (2026-09-03 to 09-29) behind a plain message() nobody read.
  message("Feeds skipped: ", conditionMessage(e))
  cat("::warning title=Feeds not written::", conditionMessage(e), "\n", sep = "")
})

tryCatch({
  sm <- write_sitemaps(site_dir)
  cat("Sitemaps:", length(sm), "child file(s) + sitemap.xml index\n")
}, error = function(e) message("Sitemaps skipped: ", conditionMessage(e)))

cat("Done.\n")
