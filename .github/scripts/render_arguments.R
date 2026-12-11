# CI render: build the Oral Argument Navigator into $SITE_DIR/arguments.
# Combines the historical archive (data-raw/ot_*.rds) with the freshly fetched
# per-term artifacts ($CASES_DIR/cases-NN.rds) so every argument Term is complete
# -- a sitting draws cases from multiple docket-number terms. Question Presented
# is attached read-only from the conference QP cache (no petition fetching here).
#
# Env: SITE_DIR (default "site"), CASES_DIR (default "cases").

suppressPackageStartupMessages({
  library(gt); library(gtExtras); library(tidyverse); library(lubridate)
  library(jsonlite); library(htmltools); library(pdftools)
})

site_dir <- Sys.getenv("SITE_DIR", unset = "site")
cases_dir <- Sys.getenv("CASES_DIR", unset = "cases")
arg_dir <- file.path(site_dir, "arguments")
dir.create(arg_dir, recursive = TRUE, showWarnings = FALSE)

source("R/qp_extract.R")
source("R/argument_nav.R")   # sources cert_funnel.R + page_style.R
source("R/site_calendar.R")   # upcoming_arguments(), write_upcoming()
source("R/site_decisions.R")  # recent_decisions(), decisions_watch() -- landing page
source("R/cert_model.R")     # score_case (docket-page forecast)
source("R/docket_page.R")    # render_dockets_for

# Combine, deduping by docket with a freshness preference:
#   arg_refresh.rds (re-fetched historical grants, freshest for OT17-23)
#   > cases-NN.rds  (JSON artifacts, freshest for the fetched terms)
#   > ot_*.rds      (historical snapshots, may predate a Term's decisions)
refresh <- list.files("data-raw", pattern = "^arg_refresh\\.rds$", full.names = TRUE)
# cases-pending.rds is included alongside the per-Term artifacts: an old docket
# fetched by name because it was still live can since have been GRANTED, and it
# would otherwise be missing from the Navigator while appearing everywhere else on
# the site. `distinct(dkt)` below already dedupes, and the file-order precedence
# above still holds -- this is appended after the Term artifacts, so a Term copy
# of the same docket wins.
art <- c(list.files(cases_dir, pattern = "^cases-\\d{2}\\.rds$",
                    full.names = TRUE, recursive = TRUE),
         list.files(cases_dir, pattern = "^cases-pending\\.rds$",
                    full.names = TRUE, recursive = TRUE),
         # The original docket (22O###), fetched by name alongside the pending
         # stragglers. 16 of its 44 cases have been argued, and a sitting that
         # hears one should name it. See R/original_dockets.R.
         list.files(cases_dir, pattern = "^cases-original\\.rds$",
                    full.names = TRUE, recursive = TRUE))
hist <- list.files("data-raw", pattern = "^ot_\\d+\\.rds$", full.names = TRUE)
files <- c(refresh, art, hist)
if (length(files) == 0) stop("no case data found (artifacts or data-raw)")
cat("Loading", length(files), "file(s):", paste(basename(files), collapse = ", "), "\n")
combined <- files |> map(readRDS) |> bind_rows() |> distinct(dkt, .keep_all = TRUE)
cat("Combined cases:", nrow(combined), "\n")

# Argued dockets the case data lacks. The archive starts with the 2017 docket
# year, but OT2017's fall sittings were argued from 2016 dockets (and Jennings
# and Dimaya from 2015): 46 of OT2017's 63 arguments were missing, so the
# Navigator dropped the Term and their argument pages read "16-1011" for a
# caption. The transcript index (R/argument_transcript.R) lists every argument
# since OT2017, so what it names and `combined` lacks is fetched by name --
# about fifty dockets, every run, through the paced fetcher in its own
# environment, so its helpers do not shadow this script's.
source("R/argument_transcript.R")
tx_idx <- read_transcript_index(site_dir)
argued_missing <- setdiff(unique(unlist(lapply(tx_idx, function(e) c(e$dkt, unlist(e$dkts))))), combined$dkt)
if (length(argued_missing)) {
  cap <- as.integer(Sys.getenv("ARGUED_FETCH_MAX", unset = "150"))
  fx <- new.env()
  got <- tryCatch({
    sys.source("R/scotus_dash_new.R", envir = fx)
    fx$fetch_cases(head(argued_missing, cap))
  }, error = function(e) { cat("Argued-docket fetch skipped:", conditionMessage(e), "\n"); NULL })
  if (!is.null(got) && nrow(got)) {
    combined <- bind_rows(combined, got) |> distinct(dkt, .keep_all = TRUE)
    cat("Argued dockets fetched by name:", nrow(got), "of", length(argued_missing), "missing\n")
  }
}

# Every cert grant these dockets record, by date, for the Justices pages' grant
# pace (R/grant_pace.R, docs/grant-pace.md). Written here because this is the
# run that holds the dockets; render_justices.R has none of its own, and joins
# this file with the order lists' grants when it draws. Never fatal.
source("R/grant_pace.R")
tryCatch({
  gd <- grant_dates(combined)
  write_grant_dates(site_dir, gd)
  cat("Grant dates:", nrow(gd), "granted docket(s) ->", GRANT_DATES_FILE, "\n")
}, error = function(e) cat("Grant dates skipped:", conditionMessage(e), "\n"))

# Build the argument table once; attach QP from the Court's dedicated
# Questions-Presented PDFs (clean text, present for granted cases across all
# Terms). Cached in the argument section's own qp_cache.json. QP_MAX_NEW>0 fetches
# uncached PDFs this run (they are small text PDFs, no OCR); default 0 stays
# read-only. The publish runner is fresh, so a full backfill is safe there.
# The Court's monthly argument calendars and Day Calls (R/argument_calendar.R):
# one index-page request, the calendars for sittings from six weeks ago on, and
# every Day Call the manifest lacks. The calendar schedules a case the docket
# has not yet set and cross-checks the ones it has; the Day Call names who
# argues before the docket does. Never fatal.
source("R/argument_calendar.R")
cal_idx <- tryCatch(fetch_calendar_index(), error = function(e) { cat("Calendar index unavailable:", conditionMessage(e), "\n"); NULL })
cal <- tryCatch(update_argument_calendar(site_dir, cal_idx), error = function(e) { cat("Argument calendar skipped:", conditionMessage(e), "\n"); read_calendar(site_dir) })
dcs <- tryCatch(update_day_calls(site_dir, cal_idx), error = function(e) { cat("Day Calls skipped:", conditionMessage(e), "\n"); read_day_calls(site_dir) })
# The Court's transcript feeds (OT17 on), which date an argument a docket does not
# record -- United States v. Texas (21-588). The same feeds attach_media() reads
# for the links, memoised, so this costs no extra requests. Never fatal.
tr <- tryCatch(transcript_arguments(2017:argument_term(Sys.Date())), error = function(e) {
  cat("Transcript feeds unavailable:", conditionMessage(e), "\n"); NULL })
cat("Transcripts on file:", if (is.null(tr)) 0 else nrow(tr), "argued docket(s)\n")
tbl <- build_argument_table(combined, calendar = cal, daycalls = dcs, transcripts = tr)
cat("Argued/scheduled grants:", nrow(tbl), "\n")
qp_max <- as.integer(Sys.getenv("QP_MAX_NEW", unset = "0"))
cache <- file.path(arg_dir, "qp_cache.json")
if (nrow(tbl) > 0) {
  qp_raw <- resolve_granted_qps(tbl$dkt, cache_path = cache, max_new = qp_max)
  qp_clean <- ifelse(qp_raw == "-", NA_character_, qp_raw)
  tbl <- tbl |> mutate(
    qp_raw = qp_clean,
    qp_short = ifelse(is.na(qp_clean), NA_character_,
                      vapply(qp_clean, function(x) tryCatch(qp_line(x), error = function(e) NA_character_), character(1))),
    qp = ifelse(is.na(qp_clean), NA_character_, qp_details(qp_clean))
  )
  cat("QP attached for", sum(!is.na(tbl$qp_raw)), "of", nrow(tbl), "cases",
      if (qp_max > 0) paste0(" (fetched up to ", qp_max, " new)") else " (cache-only)", "\n")
}

# The Court's Granted & Noted List (R/granted_noted.R): the current and prior
# Terms every week, plus any Term the manifest lacks (all of them, once). Joined
# to the argument table for the Navigator's "Separate writings" column, and
# handed to the decisions writer below for the same line on the landing page.
source("R/granted_noted.R")
gn <- tryCatch({
  gn_new <- fetch_granted_noted(gn_terms_to_fetch(site_dir))
  n_gn <- write_granted_noted(site_dir, gn_new)
  cat("Granted & Noted List:", nrow(gn_new), "row(s) fetched for Term(s)",
      paste(sort(unique(gn_new$term)), collapse = ", "), "|", n_gn, "in manifest\n")
  read_granted_noted(site_dir)
}, error = function(e) { cat("Granted & Noted List skipped:", conditionMessage(e), "\n"); read_granted_noted(site_dir) })
if (nrow(gn)) {
  tbl <- tbl |> left_join(gn |> distinct(dkt, .keep_all = TRUE) |>
                            transmute(dkt, gn_writings = writings, gn_result = result, gn_decided = decided,
                                      gn_author = author, gn_flag = flag), by = "dkt")
  cat("Separate writings known for", sum(!is.na(tbl$gn_writings)), "of", nrow(tbl), "Navigator row(s)\n")
}

# The landing page's "Upcoming at the Court" list. Written here because this is
# the only place that knows the argument calendar: a sitting draws cases from
# several docket terms, and the daily fetches one.
up <- upcoming_arguments(tbl)
write_upcoming(up, file.path(arg_dir, "upcoming.json"))
cat("Upcoming argument days:", nrow(up),
    if (nrow(up)) paste0(" (next ", format(up$date[1], "%b %e"), ")") else "", "\n")

# The landing page's "Recent decisions" list, and the watch list the daily
# fetches by name between these weekly runs. Written here for the same reason as
# upcoming.json: this is the run that holds every docket a decision can land on
# -- argued cases from several Terms, the emergency docket, the cert docket --
# and the daily holds a fortnight of filings. See R/site_decisions.R.
dec <- recent_decisions(combined, gn = gn)
write_decided(dec, file.path(arg_dir, DECIDED_FILE))
cat("Recent decisions (", DECIDED_KEEP_DAYS, " days): ", nrow(dec),
    if (nrow(dec)) paste0(" -- ", paste(sprintf("%s %d", names(table(dec$kind)),
                                              as.integer(table(dec$kind))), collapse = ", ")),
    "\n", sep = "")
watch <- decisions_watch(combined)
write_watch(watch, file.path(arg_dir, WATCH_FILE))
cat("Watch list for the daily:", nrow(watch), "docket(s)",
    if (nrow(watch)) paste0(" (", sum(watch$kind == "argued"), " argued, ",
                            sum(watch$kind == "application"), " referred applications)"), "\n")

# The argument pages (R/argument_reader.R): the Court's transcripts fetched and
# parsed once each (newest first, TRANSCRIPTS_MAX_NEW a run -- the back-catalogue
# fills over a few runs), then one page per argument with the recording, the
# transcript and the bench's lean. Before the Navigator, which links them, and
# before the docket pages below, which link them too. Never fatal: a failure
# costs the links, not the Navigator.
source("R/argument_transcript.R")
source("R/argument_lean.R")
source("R/justices.R")         # decision_votes(), term_court() for the Justices' votes
source("R/argument_sides.R")     # which side each advocate argued for, when unnamed
source("R/argument_reader.R")
rd <- tryCatch({
  update_transcripts(site_dir, 2017:argument_term(Sys.Date()),
                     max_new = as.integer(Sys.getenv("TRANSCRIPTS_MAX_NEW", unset = "150")))
  # Incrementally score newly parsed arguments with Jev before rendering pages.
  # Never fatal: missing key falls back to Option A inside justice_leans().
  tryCatch(refresh_lean_scores(site_dir, max_new = as.integer(Sys.getenv("LEAN_SCORE_MAX_NEW", unset = "60"))),
           error = function(e) cat("Argument lean Jev refresh skipped:", conditionMessage(e), "\n"))
  render_argument_readers(site_dir, combined,
                          fetch_max = as.integer(Sys.getenv("JUDGMENTS_MAX_FETCH", unset = "400")))
}, error = function(e) { cat("Argument pages skipped:", conditionMessage(e), "\n"); NULL })
if (!is.null(rd) && nrow(rd)) {
  tbl <- tbl |> left_join(rd |> transmute(dkt, term, reader_href = href, lean_p = p), by = c("dkt", "term"))
  cat("Argument pages:", nrow(rd), "|", sum(!is.na(tbl$reader_href)), "Navigator row(s) linked\n")
}

# Enrich Navigator rows with Subject Area, HTML opinion page links (where built
# on disk), and Reporter holdings from the decision manifests. Never fatal.
tryCatch({
  source("R/subject_area.R")
  subjects <- load_subjects(site_dir)
  if (length(subjects)) {
    tbl$subject <- unname(subjects[tbl$dkt])
    cat("Subjects attached for", sum(!is.na(tbl$subject)), "Navigator row(s)\n")
  }
}, error = function(e) cat("Subjects skipped:", conditionMessage(e), "\n"))

opinion_pages <- tryCatch({
  oi <- jsonlite::fromJSON(file.path(site_dir, "opinions", "index.json"), simplifyVector = FALSE)
  hrefs <- vapply(oi, function(e) e$href %||% NA_character_, character(1))
  hrefs[!is.na(hrefs) & file.exists(file.path(site_dir, sub("^/", "", hrefs)))]
}, error = function(e) character())
if (length(opinion_pages)) {
  tbl$opinion_page <- unname(opinion_pages[tbl$dkt])
  cat("Opinion pages linked for", sum(!is.na(tbl$opinion_page)), "Navigator row(s)\n")
}

dec_all <- tryCatch(read_decided(c(
  file.path(site_dir, "dashboards", DECIDED_FILE),
  file.path(arg_dir, DECIDED_FILE)), n = 1000L, days = 4000L), error = function(e) NULL)
if (!is.null(dec_all) && nrow(dec_all)) {
  dec_arg <- dec_all |> filter(kind == "argued") |> distinct(dkt, .keep_all = TRUE)
  if (nrow(dec_arg)) {
    idx_m <- match(tbl$dkt, dec_arg$dkt)
    hit <- which(!is.na(idx_m) & tbl$status != "Reargued")
    if (!("holding" %in% names(tbl))) tbl$holding <- NA_character_
    for (i in hit) {
      j <- idx_m[i]
      if (!is.na(dec_arg$holding[j]) && nzchar(dec_arg$holding[j])) tbl$holding[i] <- dec_arg$holding[j]
      # Ahead-of-docket slip opinion fallback (e.g. 10 a.m. opinion before docket JSON updates)
      if (!identical(tbl$status[i], "Decided")) {
        tbl$status[i] <- "Decided"
        tbl$decided_date[i] <- dec_arg$date[j]
      }
      if ((is.na(tbl$opinion_author[i]) || !nzchar(tbl$opinion_author[i])) && !is.na(dec_arg$author[j]))
        tbl$opinion_author[i] <- dec_arg$author[j]
      if ((is.na(tbl$opinion_url[i]) || !nzchar(tbl$opinion_url[i])) && !is.na(dec_arg$opinion_url[j]))
        tbl$opinion_url[i] <- dec_arg$opinion_url[j]
    }
    cat("Holdings attached for", sum(!is.na(tbl$holding)), "Navigator row(s)\n")
  }
}

# The Navigator starts with the first Term the transcripts cover (OT2017): the
# Terms before it hold only cases reargued later (Jennings, Dimaya), never a
# whole Term.
tx_first <- suppressWarnings(min(vapply(tx_idx, function(e) as.integer(e$term), 1L)))
terms <- render_argument_nav(out_dir = arg_dir, tbl = tbl,
                             first_term = if (is.finite(tx_first)) tx_first else NULL)
# Typographic (smart) quotes across the per-Term argument pages (the index is
# already smartened by styled_index_page). smarten_html skips <style>/<script>/
# tags, so the static gt tables' data and CSS are untouched but prose is fixed.
for (f in list.files(arg_dir, pattern = "^arg_\\d+\\.html$", full.names = TRUE)) {
  writeLines(enc2utf8(smarten_html(paste(readLines(f, warn = FALSE, encoding = "UTF-8"),
                                          collapse = "\n"))), f, useBytes = TRUE)
}
cat("Rendered argument Terms:", paste(map_chr(terms, ~ term_label(.x - 2000L)), collapse = ", "), "\n")

# Docket pages for the granted cases (freshest data -> carry the opinion links).
render_dockets_for(combined |> filter(dkt %in% tbl$dkt), site_dir)
cat("Done.\n")
