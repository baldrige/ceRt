# scotus_dash_new.R -----------------------------------------------------------
# Daily Supreme Court docketing dashboard, powered by supremecourt.gov's
# per-docket JSON API (R/scotus_fetch.R). Sourced by dashboard renderers;
# pure fetch scripts source R/scotus_fetch.R directly so they do not pull in
# gt, gtExtras, pdftools, or htmltools.

suppressPackageStartupMessages({
  library(gt)
  library(gtExtras)
  library(tidyverse)
  library(httr2)
  library(jsonlite)
  library(pdftools)
  library(htmltools)
})

# ---- shared modules ---------------------------------------------------------
# Fetch helpers live in R/scotus_fetch.R, extract_qp()/get_qp() in
# R/qp_extract.R, and page-presentation helpers (gtsave_titled,
# styled_index_page) in R/page_style.R. Sourced relative to this file's location.
local({
  here <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NA)
  find <- function(f) {
    if (!is.na(here) && file.exists(file.path(here, f))) file.path(here, f)
    else if (file.exists(file.path("R", f))) file.path("R", f)
    else f
  }
  sys.source(find("scotus_fetch.R"), envir = globalenv())
  sys.source(find("qp_extract.R"), envir = globalenv())
  sys.source(find("page_style.R"), envir = globalenv())
  sys.source(find("interactive_theme.R"), envir = globalenv())
})

# ---- render -----------------------------------------------------------------

scotus_dash <- function(range = today() - 1, year = "26",
                        out_dir = path.expand("~/public_html/dashboards"),
                        model = NULL, signals_map = NULL, counsel_index = NULL) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  ot <- get_scotus_update(year = year)
  # Never overwrite a good dashboard with a throttle-degraded fetch.
  if (fetch_is_degraded(ot)) {
    warning("Degraded fetch (", attr(ot, "n_failed"), "/", attr(ot, "n_attempted"),
            " dockets unresolved -- server throttling); leaving existing dashboard ",
            "for ", range, " untouched.")
    return(invisible(NULL))
  }

  hits <- if (nrow(ot) == 0) ot else filter(ot, date == range)
  # Baseline (structural, pre-conference) P(grant) per paid docket. Defensive:
  # no model, non-paid, or a scoring error -> NA (rendered as an em dash).
  grant_map <- setNames(rep(NA_real_, nrow(hits)), hits$dkt)
  if (!is.null(model) && nrow(hits) > 0 && exists("score_case")) {
    ph <- hits |> filter(type == "paid")
    for (i in seq_len(nrow(ph))) {
      grant_map[ph$dkt[i]] <- tryCatch(
        score_case(model, ph$caption[i], ph$lower[i], ph$parties[[i]],
                   ph$date[i], ph$lower_date[i], ph$related[i],
                   signals = signals_map[[ph$dkt[i]]],
                   counsel_index = counsel_index)$prob,
        error = function(e) NA_real_)
    }
  }
  # A petition already granted by the time this page renders gets no forecast:
  # an application the Court treats as a petition and grants arrives on the
  # docket granted (26-426, docketed and granted 29 Sep 2026 from 26A406), and
  # a pre-conference estimate beside it -- "4%" for a grant -- reads as
  # nonsense. The docket line says what happened instead.
  granted_now <- if (nrow(hits) && exists("classify_petitions")) tryCatch({
    cl <- classify_petitions(hits |> filter(type %in% c("paid", "ifp")))
    cl$dkt[cl$outcome %in% c("granted", "gvr")]
  }, error = function(e) character()) else character()
  grant_map[names(grant_map) %in% granted_now] <- NA_real_
  if (nrow(hits) == 0) {
    empty <- paste0(
      "<!DOCTYPE html><html lang='en'><head><script async src='/analytics.js'></script><meta charset='utf-8'>",
      "<meta name='viewport' content='width=device-width, initial-scale=1'>",
      "<link rel='icon' href='/favicon.svg' type='image/svg+xml'><link rel='alternate icon' href='/favicon.ico' sizes='any'>",
      "<title>The Daily Docket &mdash; ", format(range, "%B %d, %Y"), "</title>",
      "<link rel='preconnect' href='https://fonts.googleapis.com'>",
      "<link rel='stylesheet' href='", SCR_FONTS, "'>",
      "<style>", SCR_CSS, "</style></head><body><main class='wrap'>",
      "<p class='kicker'>Supreme Court of the United States</p>",
      "<h1>The Daily Docket</h1>",
      "<p class='dek'>No petitions or applications were docketed on ",
      format(range, "%B %d, %Y"), ".</p><hr class='brule'>",
      "<p class='back'><a href='index.html'>&larr; All daily dashboards</a></p>",
      "</main></body></html>")
    writeLines(enc2utf8(empty),
               file.path(out_dir, str_c("dash_", range, ".html")), useBytes = TRUE)
    return(invisible(NULL))
  }

  # Questions Presented (petition text layer first, OCR fallback). Wrap real QP
  # text in a collapsible <details> cell; show a bare em dash where unavailable
  # (so a missing QP isn't an empty expander).
  # Cache-backed so the QP is (a) extracted once, not re-fetched every run, and
  # (b) PERSISTED to dashboards/qp_cache.json, which render_dockets_for() reads so
  # a recent paid petition's docket page shows the same QP as the dashboard.
  qp_raw <- resolve_qps(hits$dkt, hits$petition_url,
                        cache_path = file.path(out_dir, "qp_cache.json"),
                        max_new = as.integer(Sys.getenv("QP_MAX_NEW", unset = "600")))
  qp_html <- qp_details(qp_raw)
  qps <- ifelse(is.na(qp_raw) | qp_raw == "" | qp_raw == "-", "—", qp_html)

  # Subject area (R/subject_area.R), from the QPs just resolved: classify the new
  # ones, then read the labels. Both never fatal, and absent functions (a render
  # outside build_dashboards.R) just leave the column blank.
  site_dir <- dirname(out_dir)
  if (exists("refresh_subjects")) refresh_subjects(site_dir)
  subj <- if (exists("load_subjects")) tryCatch(load_subjects(site_dir), error = function(e) character())
          else character()

  # One editorial row per docket. Grant stays NUMERIC so the column sorts by
  # value; Type/Grant get color scales, everything else is markdown/HTML.
  tbl <- tibble(
    Type = factor(hits$type, levels = c("paid", "ifp", "app"),
                  labels = c("Paid", "IFP", "Application")),
    # The docket number rides under the caption instead of holding open a column
    # of its own, as it does on the conference reports. It stays searchable --
    # the search box matches rendered cell text -- and it points at the same case
    # page the caption links to, so a column whose entire content was a duplicate
    # link target is gone.
    Case = sprintf(
      "<a href='../cases/%s.html' target='_blank'>%s</a><span class='cdk'>No. %s%s</span>",
      hits$dkt,
      strip_caption_roles(hits$caption),
      hits$dkt, ifelse(hits$dkt %in% granted_now, " &middot; granted", "")),
    # Plain text, so the column's filter box matches it ("Criminal", "First").
    # NA -- no QP yet, an unreadable one, or a low-confidence pick -- shows a dash.
    Subject = unname(subj[hits$dkt]),
    Grant = unname(grant_map[hits$dkt]),
    # No str_trunc(30) -- the same call the conference reports already dropped,
    # for the same reason. A truncated court name loses exactly the part that
    # distinguishes it: at 30 characters "Court of Appeal of California, Second
    # Appellate District" and its First, Third, Fourth and Sixth siblings all
    # render as the identical "Court of Appeal of Californ...", and the
    # ellipsis is not recoverable by hovering, sorting or searching, because the
    # truncation happens before the value ever reaches the page. It bit 12.4% of
    # rows in OT2024 -- state courts almost exclusively, since the federal
    # circuits are shortened to "Ninth Circuit" and fit. The column wraps
    # instead; two lines cost less than a lost name.
    Court = str_replace(coalesce(hits$lower, "—"),
              "^United States Court of Appeals for the (.+?Circuit)$", "\\1"),
    Counsel = map_chr(hits$parties, petitioner_counsel_html),
    Documents = map_chr(hits$events, function(e)
                  case_documents(e, c("Petition", "Application", "Appendix"))),
    QP = qps
  ) |>
    # Group by type (Paid -> IFP -> Application), then by grant forecast within
    # each group so a paid petition with no forecast stays with the paid block
    # rather than sinking below the IFP/application rows.
    arrange(Type, desc(Grant))

  # Drop the Grant column entirely on days with no paid petitions (all NA).
  has_grant <- any(!is.na(tbl$Grant))
  if (!has_grant) tbl <- select(tbl, -Grant)
  # Clamped companion for the heat map; hidden before the table renders. See the
  # data_color() call below for why the real column cannot be shaded directly.
  # Clamped to the TOP of the shading domain, from palette.R, so the ceiling
  # cannot drift apart from the scale it is clamping to.
  if (has_grant) tbl$.grant_shade <- pmin(tbl$Grant, GRANT_DOMAIN[2])

  # Data cells that read better left-aligned (headers stay centered via CSS).
  left_cols <- match(intersect(c("Case", "Subject", "Court", "Counsel", "Documents", "QP"),
                               names(tbl)), names(tbl))

  t <- tbl |>
    gt() |>
    fmt_markdown(columns = any_of(c("Case", "Counsel", "Documents", "QP"))) |>
    data_color(columns = Type, method = "factor",
      palette = TYPE_CHIPS) |>
    cols_align("center", columns = everything()) |>
    # "Subject": "Subject area" wrapped to two lines at 120px (as on the
    # conference reports, which use the same header).
    cols_label(QP = "Questions Presented", Subject = "Subject") |>
    sub_missing(columns = Subject, missing_text = "—") |>
    # Type holds three short words and was sized by its header, not its data.
    # Case gains the 10px the docket line needs. Both match the conference
    # reports, which is the point -- the two tables show the same kind of row.
    # Court needs an explicit width now that it is no longer truncated: without
    # one it sizes to its longest value, and a 73-character court name widens the
    # table instead of wrapping inside it. 160px is the conference reports' width.
    cols_width(Case ~ px(230), Type ~ px(76), Subject ~ px(120), Court ~ px(160), QP ~ px(190))
  if (has_grant) {
    t <- t |>
      fmt_percent(columns = Grant, decimals = 0) |>
      # NA grant (non-paid rows) displays as an em dash, not a literal "NA"; the
      # raw value stays numeric so the column still sorts by value.
      sub_missing(columns = Grant, missing_text = "—") |>
      # Shade from a CLAMPED copy, not from Grant itself. gt treats a value
      # outside `domain` as NA and hands it na_color, so a forecast above 60%
      # came out the same pale tone as a row with no forecast at all -- the
      # strongest petitions on the page were the ones that looked like blanks,
      # which is exactly backwards. Anything at or above the top of the domain
      # now takes the darkest stop. Grant itself is untouched, so the printed
      # percentage and the column's numeric sort are unaffected.
      data_color(columns = .grant_shade, target_columns = Grant,
                 palette = GRANT_RAMP,
                 domain = GRANT_DOMAIN, na_color = GRANT_NA) |>
      cols_hide(columns = .grant_shade) |>
      cols_label(Grant = "Grant forecast")
  }

  footer <- if (has_grant) paste0(
    "<em>Grant forecast</em> is a calibrated, pre-conference estimate of plenary ",
    "certiorari for paid petitions (base rate ~4%), from case structure alone ",
    "(who is involved, the court below, counsel). It sharpens once a case is ",
    "distributed for conference. An estimate, not a prediction about any case."
  ) else ""

  dek <- paste0(
    "Petitions and applications docketed <strong>", format(range, "%B %d, %Y"),
    "</strong> &mdash; sortable and filterable. ",
    if (has_grant) "Sort by <em>Grant forecast</em>, or expand" else "Expand",
    " a row&rsquo;s <em>Questions Presented</em>.")

  scr_interactive(t, n_rows = nrow(tbl)) |>
    scr_write_page(
      file.path(out_dir, str_c("dash_", range, ".html")),
      kicker = "Supreme Court of the United States",
      title = "The Daily Docket",
      dek = dek,
      n_rows = nrow(tbl), left_cols = left_cols, footer = footer,
      active = "/dashboards/",
      crumb = list(label = format(range, "%B %d, %Y"),
                   section = list(href = "/dashboards/", label = "Docket")),
      back = list(href = "index.html", label = "&larr; All daily dashboards"))
  invisible(file.path(out_dir, str_c("dash_", range, ".html")))
}

# Regenerate index.html for the daily-dashboard directory, listing every
# dash_YYYY-MM-DD.html newest-first.
dashboard_index <- function(out_dir = path.expand("~/public_html/dashboards")) {
  files <- list.files(out_dir, pattern = "^dash_\\d{4}-\\d{2}-\\d{2}\\.html$")
  if (length(files) == 0) return(invisible(NULL))
  dates <- as.Date(str_extract(files, "\\d{4}-\\d{2}-\\d{2}"))
  ord <- order(dates, decreasing = TRUE)
  files <- files[ord]
  dates <- dates[ord]

  items <- purrr::map2(files, dates, function(f, d) {
    list(href = f, label = format(d, "%B %d, %Y"))
  })
  styled_index_page(
    file.path(out_dir, "index.html"),
    title = "Daily Petitions & Applications — SCOTUS",
    kicker = "Supreme Court of the United States",
    heading = "The Daily Docket",
    dek = "Every petition and application, the day it arrives.",
    items = items,
    # No back-link: the masthead's wordmark goes home and the active section is
    # marked, so a bespoke one here would be a third way of saying the same
    # thing. This link previously read "← All dashboards" and pointed at "/" --
    # copy-pasted verbatim into the conference and argument indexes, where the
    # label was simply wrong. That is what having no shared nav cost.
    active = "/dashboards/",
    # Canonical URL for this page (see social_meta()).
    path = "/dashboards/"
  )
  patch_prev_next(out_dir, "^dash_\\d{4}-\\d{2}-\\d{2}\\.html$", "day",
                  key   = function(f) as.Date(str_extract(f, "\\d{4}-\\d{2}-\\d{2}")),
                  label = function(f) format(as.Date(str_extract(f, "\\d{4}-\\d{2}-\\d{2}")),
                                             "%B %d, %Y"))
  invisible(file.path(out_dir, "index.html"))
}

# No call at the bottom. This file is a library: it used to end with
# scotus_dash(range = today(), year = "26"), so a plain source() fetched the
# current Term's trailing window -- 153 requests to supremecourt.gov -- and
# rendered a dashboard as a side effect. Every entry point worked around it by
# reading the file, grepping that line out and eval()ing the rest, and anything
# that forgot paid the requests silently. To build a day's dashboard by hand:
#   source("R/scotus_dash_new.R"); scotus_dash(range = Sys.Date(), year = "26")
