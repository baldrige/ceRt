# Combine the per-term case artifacts in $CASES_DIR, then render the conferences
# on/after $MIN_CONF_DATE into $SITE_DIR/conferences and rebuild the index over
# the whole directory (so the refreshed conferences merge with the archive).
# Each case's Question Presented is resolved through a persistent, incremental
# cache (site/conferences/qp_cache.json) so the petition PDFs are only ever
# fetched once; QP_MAX_NEW caps how many uncached petitions are pulled per run.
#
# Env: SITE_DIR (default "site"), CASES_DIR (default "cases"), MIN_CONF_DATE,
#      QP_MAX_NEW (default 600).

suppressPackageStartupMessages({
  library(gt); library(gtExtras); library(tidyverse)
  library(jsonlite); library(htmltools); library(pdftools)
})

site_dir <- Sys.getenv("SITE_DIR", unset = "site")
cases_dir <- Sys.getenv("CASES_DIR", unset = "cases")
min_conf <- as.Date(Sys.getenv("MIN_CONF_DATE"))
if (is.na(min_conf)) stop("MIN_CONF_DATE not set / invalid")
qp_max_new <- as.integer(Sys.getenv("QP_MAX_NEW", unset = "600"))
conf_dir <- file.path(site_dir, "conferences")
dir.create(conf_dir, recursive = TRUE, showWarnings = FALSE)

source("R/qp_extract.R")
source("R/conference_dash.R")
source("R/site_calendar.R")   # upcoming_conferences(), write_upcoming()
source("R/court_calendar.R")  # update_court_calendar(), expected_order_lists()
source("R/cert_funnel.R")   # classify_petition_events (relist grammar)
source("R/cert_model.R")    # score_disposition + load_cert_models
source("R/petition_signals.R")  # resolve_petition_signals (Rule 10 cues for the at-risk model)
source("R/word_count.R")        # resolve_word_counts / attach_word_counts (the certified length)
source("R/argument_nav.R")  # classify_argument (docket-page lifecycle)
source("R/docket_page.R")   # render_dockets_for
cert_models <- load_cert_models("data", site_dir)
cat("Cert models loaded:", paste(names(cert_models), collapse = ", "),
    if (length(cert_models) == 0) "(none — forecast column omitted)" else "", "\n")

files <- list.files(cases_dir, pattern = "\\.rds$", full.names = TRUE, recursive = TRUE)
if (length(files) == 0) stop("no case artifacts found in ", cases_dir)
cat("Loading", length(files), "term file(s):", paste(basename(files), collapse = ", "), "\n")

# Refuse a snapshot set with a HOLE in it.
#
# conference_distributions() counts distributions across the whole `combined`
# history (see below), so a term missing from the middle of the range does not
# merely omit pages -- it silently under-counts relists for every case whose
# distributions straddle the hole, and a relist count is the headline number on
# a conference report. That is a wrong page, not a stale one.
#
# This became reachable when the fetch matrix moved to fail-fast: false and
# gained reuse_from_runs: the publish job now assembles snapshots from more than
# one run, so "did every artifact arrive" is no longer implied by "the matrix
# succeeded". Contiguity is the invariant that matters and it is cheap to check.
#
# NOT checked: that the set reaches back to OT17. The scheduled weekly run
# deliberately loads only the current and prior term, so a case relisted out of
# an older term already has its early distributions under-counted there. That is
# a pre-existing property of the design, not something reuse introduced, and
# enforcing full history here would break the weekly cron. Worth revisiting --
# it means "Relists" on a recent conference page is a floor, not a count.
.terms_present <- sort(unique(suppressWarnings(as.integer(
  sub("^cases-(\\d+)\\.rds$", "\\1", basename(files))))))
.terms_present <- .terms_present[!is.na(.terms_present)]
if (length(.terms_present) > 1) {
  .gaps <- setdiff(min(.terms_present):max(.terms_present), .terms_present)
  if (length(.gaps))
    stop("snapshot set has gap(s) at term(s) ", paste(.gaps, collapse = ", "),
         " (have ", paste(.terms_present, collapse = ", "), "). Refusing to ",
         "render: a missing term silently under-counts relists for cases that ",
         "span it. Re-dispatch with terms=", paste(.gaps, collapse = ","),
         " and reuse_from_runs=<this run id>.")
}
cat("Terms loaded:", paste(.terms_present, collapse = ", "), "(contiguous)\n")

combined <- files |> map(readRDS) |> bind_rows()

# cases-pending.rds names out-of-window stragglers by docket, and the fetch that
# builds it filters to Terms the matrix does not cover -- so an overlap should be
# impossible. Deduped anyway: a `reuse_from_runs` set can carry a Term artifact
# from an older run alongside a fresh straggler for the same docket, and a
# duplicated row would double-count that case's conference distributions. Keeps
# the copy with the most docket entries, i.e. the freshest fetch.
.n_before <- nrow(combined)
combined <- combined |>
  mutate(.n_ev = map_int(events, ~ if (is.data.frame(.x)) nrow(.x) else 0L)) |>
  arrange(dkt, desc(.n_ev)) |>
  distinct(dkt, .keep_all = TRUE) |>
  select(-.n_ev)
if (.n_before != nrow(combined))
  cat("Deduped", .n_before - nrow(combined), "duplicate docket row(s)\n")
cat("Combined cases:", nrow(combined), "\n")

# distribution_no is computed across the full combined history, then we keep only
# the target conference-date range to render.
#
# dist_all is kept unfiltered for Relist Tracker: a case's relist count and its
# last/next conference are properties of the CASE, and computing them from a
# date-windowed slice would compute them from a fragment.
dist_all <- conference_distributions(combined)

# The landing page's "Upcoming at the Court" list. dist_all, not the windowed
# `dist` below: the render window starts at min_conf and a FUTURE conference is
# always inside it, but the window is an argument the caller controls and this
# should not silently depend on it.
up_conf <- upcoming_conferences(dist_all)
write_upcoming(up_conf, file.path(conf_dir, "upcoming.json"))
cat("Upcoming conferences:", nrow(up_conf),
    if (nrow(up_conf)) paste0(" (next ", format(up_conf$date[1], "%b %e"), ")") else "", "\n")

# The order lists those conferences will produce, from the Court's own calendar
# (R/court_calendar.R). Its own manifest, like every other event type: a home
# page that will not answer costs the panel its order lists and nothing else.
up_ord <- tryCatch(upcoming_order_lists(expected_order_lists(update_court_calendar(site_dir))),
                   error = function(e) { cat("Order-list calendar failed:", conditionMessage(e), "\n"); NULL })
if (!is.null(up_ord)) write_upcoming(up_ord, file.path(conf_dir, "upcoming_orders.json"))
cat("Upcoming order lists:", if (is.null(up_ord)) 0 else nrow(up_ord), "\n")
dist <- dist_all |> filter(conf_date >= min_conf)
dates <- dist |> distinct(conf_date) |> arrange(conf_date) |> pull(conf_date)

# Resolve the QP for each distinct distributed docket (cache-backed).
#
# The set is the UNION of what the conference pages need and what the Relist
# Tracker needs, because the Tracker's rows are not a subset of the conference
# pages'. `dist` is windowed to conf_date >= min_conf; the Tracker reads
# dist_all. A petition that has been relisted and NOT yet re-scheduled has no
# distribution in the window at all, so it never entered `uniq` and rendered an
# em dash: 11 of the Tracker's first 20 rows, and precisely the interesting
# half -- a case relisted repeatedly with no next conference set is the one worth
# looking at (24-1030 has been sitting since January).
#
# min_conf is 20{max(term)}-08-01, so this would have recurred every August and
# starved the Tracker of QPs for months at a time.
#
# Bounded on purpose: only the live relisted dockets are added, not all of
# dist_all -- that would be every distribution across two terms, thousands of
# petitions, and would exhaust QP_MAX_NEW to no page's benefit.
source("R/relist_watch.R")
qp_src <- tryCatch({
  rw_dkt <- relist_watch_table(dist_all)$dkt
  bind_rows(dist |> distinct(dkt, .keep_all = TRUE),
            dist_all |> filter(dkt %in% rw_dkt) |> distinct(dkt, .keep_all = TRUE)) |>
    distinct(dkt, .keep_all = TRUE)
}, error = function(e) {
  message("QP union fell back to conference dockets only: ", conditionMessage(e))
  dist |> distinct(dkt, .keep_all = TRUE)
})
# Plus every pending paid docket and every granted or summarily decided
# petition in the two Terms, whatever conference it was distributed to. 25-845
# (Abbott v. LULAC, an appeal distributed for the April 2026 conference) had no
# QP anywhere: its April conference fell before the August min_conf, it was
# never relisted, and the daily's window had long passed it -- while the
# landing page's All-pending forecast window ranked it first. Then the funnel
# learned to read its summary reversal, and as a decided case it fell out of a
# pending-only rule on the very run meant to fetch it. Pending, granted and
# GVR'd cases are the ones a reader is sent to, from the front page or the
# Navigator, so they get their question. ~500 dockets the first time, a
# handful a week after, inside the same QP_MAX_NEW budget.
qp_src <- tryCatch({
  pend <- classify_petitions(combined) |>
    filter((type == "paid" & outcome %in% "pending") |
           (type %in% PETITION_TYPES & outcome %in% c("granted", "gvr"))) |>
    pull(dkt)
  extra <- combined |> filter(dkt %in% pend, !dkt %in% qp_src$dkt) |> distinct(dkt, .keep_all = TRUE) |>
    mutate(petition_url = map_chr(events, find_petition_url))
  bind_rows(qp_src, extra |> select(any_of(names(qp_src)))) |> distinct(dkt, .keep_all = TRUE)
}, error = function(e) { message("QP union: pending-docket extension skipped: ", conditionMessage(e)); qp_src })
uniq <- qp_src
cat("QP set:", nrow(uniq), "docket(s) (conference window + live relisted + pending paid)\n")
qp_raw <- resolve_qps(uniq$dkt, uniq$petition_url,
                      cache_path = file.path(conf_dir, "qp_cache.json"),
                      max_new = qp_max_new)
qp_map <- setNames(
  ifelse(qp_raw == "-", NA_character_, qp_details(qp_raw)),
  uniq$dkt
)
cat("QP resolved:", sum(!is.na(qp_map)), "of", length(qp_map), "distinct dockets\n")

# The Rule 10 cues for the same dockets, read by the at-risk grant model (issue
# #15). Three layers, later ones winning: the committed enrichment of the closed
# terms (data-raw/petition_signals.json), the daily's on-site cache for the
# current term (dashboards/petition_signals_cache.json), and this script's own
# cache, which resolves whatever is still missing -- the same petition PDFs the
# QP step just fetched, inside PET_SIG_MAX_NEW per run. A docket left unresolved
# scores as an unresolved petition does in training, so partial coverage
# degrades honestly; the coverage line below is what to watch, because a cue
# that is present for 98% of training rows and 60% of served rows is a bias, not
# an omission.
signals_map <- tryCatch({
  m <- tryCatch(jsonlite::fromJSON("data-raw/petition_signals.json", simplifyVector = FALSE),
                error = function(e) list())
  daily <- file.path(site_dir, "dashboards", "petition_signals_cache.json")
  if (file.exists(daily)) {
    fresh <- tryCatch(jsonlite::fromJSON(daily, simplifyVector = FALSE), error = function(e) NULL)
    if (length(fresh)) m[names(fresh)] <- fresh
  }
  # The certified word counts FIRST: a certificate is a page, a petition is a
  # hundred, and the runner's IP has a per-request budget that the QP fetch
  # above has already drawn on. The first run to reach this step after ~1,200
  # petition PDFs got 595 empty certificates in a row (2026-09-12). Layered the
  # same way as the cues (committed file, the daily's cache, then this script's
  # own cache for what is still missing -- empties retried each run, and the
  # resolver stops itself once it sees it is being throttled) and merged into
  # each entry as `words` for the baseline's word_band.
  m <- attach_word_counts(m, load_word_counts())
  dwc <- file.path(site_dir, "dashboards", "word_counts_cache.json")
  if (file.exists(dwc)) {
    fresh <- tryCatch(jsonlite::fromJSON(dwc, simplifyVector = FALSE), error = function(e) NULL)
    # word_count_of(), not as.integer(.x$words): a cache entry can be
    # {"words": {}} (an empty download the daily parsed to an empty list), and
    # map_int() on that is "Result must be length 1, not 0" -- which on
    # 2026-09-16 (26-289) threw out of this whole block, so the conference
    # report was served with NO petition cues for any of its 663 paid dockets.
    # The docket-page renderer had guarded this shape since 09-14; this did not.
    if (length(fresh)) m <- attach_word_counts(m, tibble(
      dkt = names(fresh), words = vapply(fresh, word_count_of, integer(1), USE.NAMES = FALSE)))
  }
  if ("events" %in% names(uniq)) {
    wc <- resolve_word_counts(
      uniq$dkt, map_chr(uniq$events, find_word_count_url),
      cache_path = file.path(conf_dir, "word_counts_cache.json"),
      max_new = as.integer(Sys.getenv("WORD_COUNT_MAX_NEW", unset = "600")),
      retry_unparsed = TRUE)
    m <- attach_word_counts(m, wc)
  }
  own <- resolve_petition_signals(
    uniq$dkt, uniq$petition_url,
    cache_path = file.path(conf_dir, "petition_signals_cache.json"),
    max_new = as.integer(Sys.getenv("PET_SIG_MAX_NEW", unset = "600")),
    refresh_v1_entries = TRUE)
  own <- own[!is.na(own$pet_chars), ]
  # MERGE into the entry, never replace it: the word count was attached above,
  # and `m[own$dkt] <- list(...)` dropped `words` from every docket this cache
  # resolved, so those scored in the "unknown" band -- the "word counts for N"
  # line below is where that showed. Seen 2026-09-15, chasing 26-304's two
  # numbers on the landing page.
  for (i in seq_len(nrow(own))) {
    d <- own$dkt[i]
    m[[d]] <- utils::modifyList(if (is.list(m[[d]])) m[[d]] else list(), as.list(own[i, ]))
  }
  m
}, error = function(e) { message("petition signals skipped: ", conditionMessage(e)); list() })
paid_dkts <- if ("type" %in% names(uniq)) unique(uniq$dkt[uniq$type %in% "paid"]) else unique(uniq$dkt)
has_cue <- vapply(paid_dkts, function(d) !is.null(signals_map[[d]]$pet_chars), logical(1))
has_wc  <- vapply(paid_dkts, function(d) !is.null(signals_map[[d]]$words), logical(1))
cat("Petition signals: resolved for", sum(has_cue), "of", length(paid_dkts),
    "paid docket(s) in the QP set; word counts for", sum(has_wc), "\n")

# The Solicitor General's answers to CVSGs (R/sg_views.R). Read here, once a
# week at most a handful of new briefs, into conferences/sg_views_cache.json;
# then the labels are reloaded so the conference reports, the relist tracker,
# the ledger and the case pages all score an answered petition from what the SG
# recommended. Never fatal: without a label the model's number stands.
if (!is.null(cert_models$sg)) {
  n_sg <- tryCatch(resolve_sg_views(combined, site_dir), error = function(e) {
    message("SG briefs skipped: ", conditionMessage(e)); 0L })
  cert_models$sg_views <- load_sg_views(site_dir)
  cat("SG recommendations: ", length(cert_models$sg_views), " labelled brief(s) (",
      n_sg, " read this run)\n", sep = "")
}

# Subject areas (R/subject_area.R) for the table's Subject column. Classified
# here, after the QP step, because this run is where a distributed IFP petition
# first gets its questions -- the daily never extracts those -- and a report
# built before classifying would carry a blank for it until next week's run.
# Never fatal: without the key the labels already on file are used.
refresh_subjects(site_dir)
subject_map <- tryCatch(load_subjects(site_dir), error = function(e) character())
cat("Subject areas: labels for", length(subject_map), "docket(s)\n")

cat("Rendering", length(dates), "conference(s) on/after", format(min_conf), "\n")
for (i in seq_along(dates)) {
  conference_dash(dist, dates[i], out_dir = conf_dir, qp_map = qp_map,
                  models = cert_models, signals_map = signals_map,
                  subject_map = subject_map)
}
conference_index(conf_dir)

# Relist Tracker. Built from the UNFILTERED distributions, and after the conference
# loop so it shares the resolved QP cache. Never allowed to break a conference
# refresh -- the reports are the product, this is a view onto them.
tryCatch({
  # Already sourced above, for the QP union.
  rp <- relist_watch(dist_all, file.path(site_dir, "relists"),
                     qp_map = qp_map, models = cert_models, signals_map = signals_map,
                     subject_map = subject_map)
  cat("Relist Tracker:", if (is.null(rp)) "no live relisted petitions -- not written"
      else paste(nrow(relist_watch_table(dist_all)), "live relisted petition(s)"), "\n")
}, error = function(e) message("Relist Tracker skipped: ", conditionMessage(e)))

# Emergency applications (R/applications.R). `combined` is the only place the
# whole application bucket is loaded -- the daily sees its trailing ~50 dockets,
# about two weeks of filings, and an application can sit for months -- so the
# tracker is built here. The archives (data-raw/ot_*.rds, in the main checkout)
# supply the by-Term history. Like the Tracker, never allowed to break the run.
app_h <- NULL
tryCatch({
  source("R/counsel_table.R")   # petitioner_gov_side(): the applicant's side
  source("R/applications.R")
  app_live <- classify_applications(combined)
  app_h <- application_history(app_live)
  ap <- application_tracker(app_h, file.path(site_dir, "applications"))
  # The snapshot the daily rebuilds the page from between nightlies
  # (applications_daily()).
  app_snapshot_write(site_dir, app_live)
  cat("Emergency applications:", if (is.null(ap)) "nothing in the window -- not written"
      else paste(sum(app_h$live & app_h$interim & app_h$outcome %in% "pending"),
                 "pending;", nrow(app_h), "applications in the history"), "\n")
}, error = function(e) message("Emergency applications skipped: ", conditionMessage(e)))

# Docket pages for the fetched OT-sitting cases (incremental). Keeps /cases/
# current for the conference Case links.
render_dockets_for(combined, site_dir)

# Client-side Saved Cases status index (cases/watch_status.json): refresh from
# full-term conference data so pending, relisted and granted dockets stay live.
tryCatch({
  source("R/watch_list.R")
  n_ws <- update_watch_status(combined, site_dir, models = cert_models,
                              signals_map = signals_map)
  cat("Watchlist status index:", n_ws, "docket(s)\n")
}, error = function(e) message("Watchlist status index skipped: ", conditionMessage(e)))

# Question Presented search and "Similar questions" (R/qp_index.R): this run
# has just added to conferences/qp_cache.json, the largest of its three inputs.
source("R/qp_index.R")
write_qp_index(site_dir)

# The landing page's "All pending" forecast window: every pending paid-docket
# case in `combined`, scored with the baseline model, the top rows written as a
# manifest the daily reads and re-checks. See R/site_forecast.R.
tryCatch({
  source("R/site_forecast.R")
  n_pf <- write_pending_forecasts(combined, cert_models$baseline, site_dir,
                                  counsel_index = cert_models$counsel_index,
                                  signals_map = signals_map)   # word counts included
  cat("Pending forecasts manifest:", n_pf, "row(s) written\n")
}, error = function(e) message("Pending forecasts manifest skipped: ", conditionMessage(e)))

# The grants cache, which feeds grants.xml and the site feed.
#
# This is where grants are actually visible. The daily fetches only the trailing
# ~51 dockets of each bucket, and a petition is granted months after it is
# docketed -- so by the time it is granted its number is long outside that window.
# `combined` is the full current + prior term, which is why the cache is populated
# from here even though the feeds themselves are written by the daily.
#
# The feeds are NOT written here: they also enumerate dashboards/, which this run
# does not touch, and having one owner for the files keeps publish conflicts to
# the docket-keyed cache that publish_site.sh already knows how to union.
source("R/feeds.R")
cat("Grants cache: +", update_grants_cache(site_dir, combined), " new grant(s)\n",
    sep = "")

# The prospective forecast log: what this site says about conferences that have
# NOT happened yet, written down before the Court acts. See R/forecast_log.R --
# the future-only rule is the whole integrity of it, and it is enforced there.
#
# Never allowed to break a conference refresh: the log is a research artifact,
# the conference reports are the product.
tryCatch({
  source("R/forecast_log.R")
  # The same cues the reports and case pages are scored with, so the log
  # records what the site said (it was scored without them until 2026-10-20).
  fl <- append_forecasts(site_dir, dist, cert_models, signals_map = signals_map)
  cat(sprintf("Forecast log: +%d of %d live row(s), %d final(s) refreshed, across %s | %d past conf row(s) skipped | %d total\n",
              fl$added, fl$considered, fl$finals %||% 0L,
              if (length(fl$conferences)) paste(fl$conferences, collapse = ", ") else "no future conference",
              fl$skipped_past, fl$total))
}, error = function(e) message("Forecast log skipped: ", conditionMessage(e)))

# The day model in shadow (R/cert_daily.R): every DAILY_GRID_DAYS, each pending
# paid petition's published headline, the hybrid recalibrated per stage and the
# day model, logged before the Court acts. No page reads it; docs/cert_model.md
# says what it must show before it replaces the headline. Same rule as the log:
# never allowed to break the refresh.
tryCatch({
  source("R/cert_daily.R")
  dm <- load_daily_model()
  if (is.null(dm)) message("Headline shadow skipped: no ", DAILY_MODEL_PATH) else {
    hs <- append_headline_shadow(site_dir, combined, cert_models, dm, signals_map = signals_map)
    cat(sprintf("Headline shadow: +%d of %d pending paid petition(s) | %d total\n",
                hs$added, hs$considered, hs$total))
    sc_hs <- score_headline_shadow(read_headline_shadow(site_dir), classify_petitions(combined))
    if (length(sc_hs$overall))
      cat(sprintf("Headline shadow so far (%d decided petitions, NOT the verdict): log loss head %.4f | hyb %.4f | day %.4f\n",
                  sc_hs$n_petitions, sc_hs$overall$ll_head, sc_hs$overall$ll_hyb, sc_hs$overall$ll_day))
  }
}, error = function(e) message("Headline shadow skipped: ", conditionMessage(e)))

# The Forecast Scorecard (R/scorecard.R): the log above held to the order lists.
# Run here, right after the log, so a conference that just entered the ledger is
# on the page's On deck panel tonight; and with `dist`, which is the only source
# of each case's court below and counsel. The daily rebuilds it too, the day an
# order list lands. Same rule as the log: never allowed to break the refresh.
tryCatch({
  source("R/scorecard.R")
  sc <- write_scorecard(site_dir, dist)
  cat(sprintf("Scorecard: %s | %d conference(s), %d scored | %d ledger row(s)\n",
              sc$term %||% "-", sc$conferences, sc$decided %||% 0L, sc$cases))
}, error = function(e) message("Scorecard skipped: ", conditionMessage(e)))

# The live-docket cache, which is how the NEXT run knows which out-of-window
# stragglers to name. Written from everything this run classified, and rewritten
# wholesale rather than merged -- a docket disposed of since last week has to stop
# being listed, or the fetch list only ever grows.
source("R/pending_dockets.R")
# Plus the archive's undecided interim applications (application_history()'s
# non-live rows), so the next run fetches them by name: an archive is frozen when
# it is written, and its undecided rows are the stale ones. See update_pending().
.app_stale <- NULL
if (!is.null(app_h) && nrow(app_h))
  .app_stale <- filter(app_h, !live, interim, outcome %in% c("pending", "deferred")) |>
    select(dkt, events)
if (!is.null(.app_stale) && nrow(.app_stale))
  cat("Archived interim applications offered to the pending cache:", nrow(.app_stale), "\n")
ps <- update_pending(site_dir, bind_rows(combined, .app_stale))
cat(sprintf("Pending cache: %d live docket(s) [resolved since last run: %d | aged out: %d | carried unseen: %d]\n",
            ps$kept, ps$dropped_resolved, ps$dropped_idle, ps$carried))
# The out-of-window slice is the actual fetch list for next time. Printed because
# it is the number that says whether this mechanism is doing anything, and
# because a sudden jump means the classifier has stopped recognising a
# disposition form.
nxt <- pending_to_fetch(site_dir, .terms_present)
cat("Next run will name", length(nxt), "out-of-window docket(s)",
    if (length(nxt)) paste0(": ", paste(head(nxt, 20), collapse = ", "),
                            if (length(nxt) > 20) ", ..." else "") else "", "\n")

# The original-jurisdiction manifest (cases/original.json): every 22O### docket
# this run fetched, with its last activity and outcome. The weekly's by-name
# fetch list, and the daily's (live dockets only). Rewritten wholesale, like the
# pending cache, and only ever from here. See R/original_dockets.R.
source("R/original_dockets.R")
os <- update_originals(site_dir, combined)
cat(sprintf("Original docket manifest: %d docket(s) [fetched this run: %d | carried unseen: %d]\n",
            os$total, os$fetched, os$carried))
cat("Done.\n")
