# court_calendar.R --------------------------------------------------------------
# The Court's own calendar, read from the widget on the supremecourt.gov home
# page, and the order-list dates that follow from it.
#
# WHY THE HOME PAGE.
#
# The Court publishes its Term calendar as a PDF with no text layer
# (/oral_arguments/2026TermCourtCalendar.pdf), and publishes no list of upcoming
# order lists at all -- only a July press release naming the three summer ones.
# But the home page's month calendar is the same data as the PDF, and the page
# carries it as text: a Telerik RadCalendar whose `specialDaysArray` names every
# marked day of the month in view ("Conference Day", "Argument Day", "Columbus
# Day" ...). It runs from September 2021 to the end of the announced Term.
#
# The widget shows one month. Another month is an ASP.NET postback of the page's
# own hidden fields with __EVENTARGUMENT "n:k", which moves the view k months
# (k may be negative, and need not be 1 -- "n:6" is one request, not six).
#
# WHAT THE COURT MARKS, AND WHEN.
#
# "Order List Issuance Day" is a category, but the Court fills it in after the
# fact: June 2026 has its four Mondays tagged, October 2026 has none. A day also
# holds ONE label, so a first-Monday order list that is also an argument day
# shows as "Argument Day" even in retrospect, and the summer lists are never
# tagged. So future order lists are inferred, by the Court's stated rule
# ("issued on each Monday that the Court sits") as it actually operates: the
# Monday after a conference, or the Tuesday when that Monday is a holiday. The
# holidays come from the widget too, so the rule needs no holiday table.
#
# Measured on OT2025 (2026-09-21): the rule names 27 dates and the Court issued
# an order list on all 27. It issued four more that no conference predicts --
# the three summer lists, and the 30 June clean-up list that follows the last
# opinions rather than a conference. Expect one of those each Term.

suppressPackageStartupMessages({ library(jsonlite) })

if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

COURT_CAL_URL    <- "https://www.supremecourt.gov/"
COURT_CAL_TARGET <- "ctl00$MainEditable$Cal"
COURT_CAL_FILE   <- "court_calendar.json"   # under conferences/

# The labels the Court uses for its own business. Anything else on the calendar
# is a holiday: the widget names each one ("Labor Day") rather than typing it.
.court_cal_kind <- function(label) {
  conf <- grepl("Conference", label, fixed = TRUE)
  ifelse(grepl("Order List", label, fixed = TRUE), "orders",
  ifelse(conf, "conference",
  ifelse(grepl("Non-argument", label, fixed = TRUE), "nonargument",
  ifelse(grepl("Argument", label, fixed = TRUE), "argument",
  ifelse(grepl("Opinion", label, fixed = TRUE), "opinion", "holiday")))))
}

.court_cal_df <- function(date = as.Date(character()), label = character())
  data.frame(date = as.Date(date), label = label, kind = .court_cal_kind(label),
             stringsAsFactors = FALSE)

# ---- parse ----------------------------------------------------------------------

#' The marked days of the month in view: (date, label, kind).
#'
#' A combined label ("Conference/Non-argument Day", the June Thursdays) is typed
#' `conference`, because a conference is what an order list follows.
parse_court_calendar <- function(html) {
  # Cut the array out first and match inside it; the page is ~130 KB of
  # viewstate and the entry pattern has no business running across that.
  a <- regmatches(html, regexpr('"specialDaysArray":\\[.*?\\],"stylesHash"', html, perl = TRUE))
  if (!length(a)) stop("court calendar: no specialDaysArray on the page")
  m <- regmatches(a, gregexpr('\\[(\\d{4}),(\\d{1,2}),(\\d{1,2})\\],(?:-?\\d+,){6}"([^"]*)"', a, perl = TRUE))[[1]]
  if (!length(m)) return(.court_cal_df())
  p <- regmatches(m, regexec('\\[(\\d{4}),(\\d{1,2}),(\\d{1,2})\\].*"([^"]*)"$', m, perl = TRUE))
  d <- as.Date(vapply(p, function(x) sprintf("%s-%02d-%02d", x[2], as.integer(x[3]), as.integer(x[4])), ""))
  .court_cal_df(d, vapply(p, `[`, "", 5L))
}

# The first of the month in view, and the last month the widget will show.
.court_cal_view <- function(html) {
  t <- regmatches(html, regexec('id="ctl00_MainEditable_Cal_Title"[^>]*>([^<]+)<', html, perl = TRUE))[[1]]
  if (length(t) < 2L) stop("court calendar: no month title on the page")
  as.Date(paste("1", trimws(t[2])), "%d %B %Y")
}
.court_cal_max <- function(html) {
  r <- regmatches(html, regexec('Cal_AD" value="\\[\\[[^]]*\\],\\[(\\d{4}),(\\d{1,2}),', html, perl = TRUE))[[1]]
  if (length(r) < 3L) return(as.Date(NA))
  as.Date(sprintf("%s-%02d-01", r[2], as.integer(r[3])))
}

.court_cal_hidden <- function(html) {
  tags <- regmatches(html, gregexpr('<input type="hidden"[^>]*>', html, perl = TRUE))[[1]]
  nm <- sub('.*\\sname="([^"]*)".*', "\\1", tags)
  has_val <- grepl('\\svalue="', tags)
  val <- ifelse(has_val, sub('.*\\svalue="([^"]*)".*', "\\1", tags), "")
  ok <- grepl('\\sname="', tags)
  # The only entities a hidden value carries; viewstate itself is base64.
  val <- gsub("&quot;", '"', gsub("&amp;", "&", val, fixed = TRUE), fixed = TRUE)
  stats::setNames(as.list(val[ok]), nm[ok])
}

# ---- Today at the Court (daily notice panel) -----------------------------------

#' Plain text inside the home page's "Today at the Court" panel
#' (`#ctl00_MainEditable_RadEditToday`), or "" when absent. Reading only this
#' container avoids false positives from the static Calendar Info/Key legend
#' lower on the page.
parse_court_today <- function(html) {
  if (is.null(html) || !length(html) || is.na(html[1]) || !nzchar(html[1])) return("")
  m <- regmatches(html[1], regexpr(
    '(?s)<div[^>]*id="ctl00_MainEditable_RadEditToday"[^>]*>.*?</div>',
    html[1], perl = TRUE, ignore.case = TRUE
  ))
  if (!length(m)) return("")
  txt <- gsub("<[^>]+>", " ", m[1])
  txt <- gsub("&nbsp;", " ", txt, fixed = TRUE)
  txt <- gsub("&amp;", "&", txt, fixed = TRUE)
  txt <- gsub("&quot;", '"', txt, fixed = TRUE)
  trimws(gsub("\\s+", " ", txt))
}

#' True when a "Today at the Court" panel announces that opinions may or will be
#' issued on that day.
court_today_has_opinions <- function(text) {
  if (is.null(text) || !length(text) || is.na(text[1]) || !nzchar(text[1])) return(FALSE)
  grepl(
    "\\b(?:(?:may|will)\\s+announce|announc(?:e|ing|ement\\s+of)|issu(?:e|ing|ance\\s+of))\\s+opinions?\\b",
    text[1], perl = TRUE, ignore.case = TRUE
  )
}

#' Opinion days directly marked on a court calendar: explicit "Opinion" labels
#' (including combined "Conference/Opinion Issuance Day") and standalone
#' "Non-argument Day" entries. Excludes "Conference/Non-argument Day" slots
#' printed months ahead on the Term calendar (those are only counted once the
#' Court announces opinions in "Today at the Court").
expected_opinion_days <- function(cal, as_of = Sys.Date()) {
  empty <- data.frame(date = as.Date(character()), detail = character(),
                      source = character(), stringsAsFactors = FALSE)
  if (is.null(cal) || !nrow(cal)) return(empty)
  kind <- if ("kind" %in% names(cal)) cal$kind else .court_cal_kind(cal$label)
  hit <- !is.na(cal$date) & cal$date >= as.Date(as_of) &
    (kind %in% c("opinion", "nonargument") | grepl("Opinion", cal$label, ignore.case = TRUE))
  if (!any(hit)) return(empty)
  d <- cal[hit, , drop = FALSE]
  d <- d[order(d$date), , drop = FALSE]
  d <- d[!duplicated(d$date), , drop = FALSE]
  data.frame(
    date = as.Date(d$date),
    detail = rep("Expected at 10 a.m.", nrow(d)),
    source = rep("calendar", nrow(d)),
    stringsAsFactors = FALSE
  )
}

# ---- fetch ----------------------------------------------------------------------

.months_between <- function(a, b) {
  a <- as.POSIXlt(a); b <- as.POSIXlt(b)
  (b$year - a$year) * 12L + (b$mon - a$mon)
}

.court_cal_perform <- function(req) {
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  resp <- if (exists("scotus_perform")) scotus_perform(req) else { Sys.sleep(1); httr2::req_perform(req) }
  if (httr2::resp_status(resp) != 200L) stop("court calendar: HTTP ", httr2::resp_status(resp))
  httr2::resp_body_string(resp)
}

#' Every marked day from the month of `from` to the month of `to`, one request a
#' month plus one to open. `to` is clamped to the last month the widget offers
#' (the end of the announced Term), so the default asks for "everything ahead".
fetch_court_calendar <- function(from = Sys.Date(), to = as.Date("2100-01-01")) {
  base <- if (exists("scotus_req")) scotus_req(COURT_CAL_URL)
          else httr2::req_user_agent(httr2::request(COURT_CAL_URL), "ceRt SCOTUS docketing dashboard (httr2)")
  jar <- tempfile(fileext = ".cookies"); on.exit(unlink(jar), add = TRUE)
  base <- httr2::req_cookie_preserve(base, jar)
  html <- .court_cal_perform(base)
  first <- function(d) as.Date(format(as.Date(d), "%Y-%m-01"))
  last <- min(first(to), .court_cal_max(html), na.rm = TRUE)
  want <- first(from)
  out <- list()
  repeat {
    view <- .court_cal_view(html)
    if (view == want) {
      # Keep the month in view only: a postback page still carries the marked
      # days of the month the session opened on (today's) beside the month asked
      # for, so September 2026 rides along on every page of a 2025 backfill.
      m <- parse_court_calendar(html)
      out[[length(out) + 1L]] <- m[format(m$date, "%Y-%m") == format(want, "%Y-%m"), , drop = FALSE]
      if (want >= last) break
      want <- seq(want, by = "month", length.out = 2L)[2]
    }
    k <- .months_between(view, want)
    form <- .court_cal_hidden(html)
    form[["__EVENTTARGET"]] <- COURT_CAL_TARGET
    form[["__EVENTARGUMENT"]] <- sprintf("n:%d", k)
    html <- .court_cal_perform(do.call(httr2::req_body_form, c(list(base), form)))
    # A postback the server ignores returns the same month; without this the
    # loop would ask for it forever.
    if (.court_cal_view(html) != want)
      stop("court calendar: asked for ", format(want, "%B %Y"), ", got ", format(.court_cal_view(html), "%B %Y"))
  }
  cal <- do.call(rbind, out)
  cal <- cal[order(cal$date), , drop = FALSE]
  rownames(cal) <- NULL
  cal
}

#' Upcoming opinion days from two sources combined:
#'   1. Standalone/combined "Opinion" and "Non-argument" days in the calendar.
#'   2. The home page's "Today at the Court" notice (`RadEditToday`) for every
#'      marked sitting/conference day in `[as_of, as_of + days]` -- the only
#'      place the Court announces that an Argument Day (whose single calendar
#'      label stays "Argument Day") may also begin with opinions.
#'
#' Makes 1 GET plus 1 postback per upcoming marked day in the window (typically
#' 2-5 requests). Returns `(date, detail, source)` sorted by date.
fetch_upcoming_opinions <- function(as_of = Sys.Date(), days = 14L, cal = NULL) {
  as_of <- as.Date(as_of)
  until <- as_of + as.integer(days)
  base <- if (exists("scotus_req")) scotus_req(COURT_CAL_URL)
          else httr2::req_user_agent(httr2::request(COURT_CAL_URL), "ceRt SCOTUS docketing dashboard (httr2)")
  jar <- tempfile(fileext = ".cookies"); on.exit(unlink(jar), add = TRUE)
  base <- httr2::req_cookie_preserve(base, jar)
  html <- .court_cal_perform(base)

  first <- function(d) as.Date(format(as.Date(d), "%Y-%m-01"))
  months_want <- unique(c(first(as_of), first(until)))

  live_cal_parts <- list()
  found <- list()
  add_hit <- function(d, detail, source) {
    k <- format(as.Date(d), "%Y-%m-%d")
    if (is.null(found[[k]])) found[[k]] <<- list(date = as.Date(d), detail = detail, source = source)
  }

  # Helper: check one day's RadEditToday panel (reusing the current HTML if already selected).
  cur_selected <- function(h) {
    m <- regmatches(h, regexec('Cal_SD"[^>]*value="\\[\\[(\\d{4}),(\\d{1,2}),(\\d{1,2})\\]\\]"', h, perl = TRUE))[[1]]
    if (length(m) < 4L) return(as.Date(NA))
    as.Date(sprintf("%s-%02d-%02d", m[2], as.integer(m[3]), as.integer(m[4])))
  }
  post_cal <- function(req_base, form_fields) {
    req <- do.call(httr2::req_body_form, c(list(req_base), form_fields))
    req <- httr2::req_headers(req, Referer = COURT_CAL_URL, Origin = "https://www.supremecourt.gov")
    .court_cal_perform(req)
  }

  for (mi in seq_along(months_want)) {
    mon <- months_want[mi]
    view <- .court_cal_view(html)
    if (view != mon) {
      k <- .months_between(view, mon)
      form <- .court_cal_hidden(html)
      form[["__EVENTTARGET"]] <- COURT_CAL_TARGET
      form[["__EVENTARGUMENT"]] <- sprintf("n:%d", k)
      html <- post_cal(base, form)
      if (.court_cal_view(html) != mon) next
    }
    m <- parse_court_calendar(html)
    m <- m[format(m$date, "%Y-%m") == format(mon, "%Y-%m"), , drop = FALSE]
    live_cal_parts[[length(live_cal_parts) + 1L]] <- m

    # Every marked non-holiday day in [as_of, until] inside this month (plus today if in this month).
    cand <- sort(unique(c(
      m$date[m$kind != "holiday" & m$date >= as_of & m$date <= until],
      if (format(as_of, "%Y-%m") == format(mon, "%Y-%m")) as_of else as.Date(character())
    )))
    for (ci in seq_along(cand)) {
      d <- cand[ci]
      if (!identical(cur_selected(html), d)) {
        form <- .court_cal_hidden(html)
        form[["ctl00_MainEditable_Cal_SD"]] <- sprintf("[[%d,%d,%d]]",
          as.integer(format(d, "%Y")), as.integer(format(d, "%m")), as.integer(format(d, "%d")))
        form[["__EVENTTARGET"]] <- COURT_CAL_TARGET
        form[["__EVENTARGUMENT"]] <- paste0("d:", format(d, "%Y-%m-%d"))
        html <- post_cal(base, form)
      }
      sel <- cur_selected(html)
      txt <- parse_court_today(html)
      has_op <- identical(sel, d) && court_today_has_opinions(txt)
      cat(sprintf("Court calendar day %s: selected=%s, opinion_notice=%s (%d chars)\n",
                  format(d), if (is.na(sel)) "NA" else format(sel), has_op, nchar(txt)))
      if (has_op) {
        is_may <- grepl("\\bmay\\s+announce\\s+opinions?\\b", txt, perl = TRUE, ignore.case = TRUE)
        add_hit(d, if (is_may) "May be announced at 10 a.m." else "Expected at 10 a.m.", "today_notice")
      }
    }
  }

  # Also include any standalone Opinion / Non-argument day from live or cached calendar.
  all_cal <- do.call(rbind, c(live_cal_parts, if (is.data.frame(cal) && nrow(cal)) list(cal) else list()))
  if (!is.null(all_cal) && nrow(all_cal)) {
    cal_ops <- expected_opinion_days(all_cal, as_of = as_of)
    for (i in seq_len(nrow(cal_ops))) add_hit(cal_ops$date[i], cal_ops$detail[i], cal_ops$source[i])
  }

  if (!length(found)) {
    return(data.frame(date = as.Date(character()), detail = character(),
                      source = character(), stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, lapply(found, function(x) {
    data.frame(date = x$date, detail = x$detail, source = x$source, stringsAsFactors = FALSE)
  }))
  out <- out[order(out$date), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# ---- the order lists ------------------------------------------------------------

#' Order-list dates implied by a court calendar: (date, conference, source).
#'
#' One list per conference, on the first Monday after it -- strictly after, so
#' the opening conference, itself a Monday, reports on the first Monday of the
#' Term -- moved to Tuesday when the widget marks that Monday a holiday. Two
#' conferences that resolve to one date (none has yet) collapse to the later.
#'
#' `source` is "court" where the widget tags the date "Order List Issuance Day"
#' and "inferred" otherwise. The Court tags only in retrospect and one label a
#' day, so "inferred" on a past date is not a miss -- see the head of this file.
#' The summer lists follow no conference and are not here; they come from the
#' July press release.
expected_order_lists <- function(cal) {
  empty <- data.frame(date = as.Date(character()), conference = as.Date(character()),
                      source = character(), stringsAsFactors = FALSE)
  if (is.null(cal) || !nrow(cal)) return(empty)
  conf <- sort(unique(cal$date[cal$kind == "conference"]))
  if (!length(conf)) return(empty)
  hol <- cal$date[cal$kind == "holiday"]
  wd <- as.integer(format(conf, "%u"))            # 1 = Monday
  d <- conf + (8L - wd)
  d <- d + (d %in% hol)
  out <- data.frame(date = d, conference = conf, stringsAsFactors = FALSE)
  out <- out[!duplicated(out$date, fromLast = TRUE), , drop = FALSE]
  out$source <- ifelse(out$date %in% cal$date[cal$kind == "orders"], "court", "inferred")
  rownames(out) <- NULL
  out
}

# ---- manifest -------------------------------------------------------------------

read_court_calendar <- function(site_dir) {
  p <- file.path(site_dir, "conferences", COURT_CAL_FILE)
  if (!file.exists(p)) return(.court_cal_df())
  j <- tryCatch(fromJSON(p, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (is.null(j) || !is.data.frame(j) || !nrow(j) || !all(c("date", "label") %in% names(j))) return(.court_cal_df())
  .court_cal_df(j$date, as.character(j$label))
}

#' Refresh the manifest from the month of `as_of` on, keeping earlier months as
#' held. The calendar is fixed for a Term and amended rarely, so a failed fetch
#' returns what was there: a week-old calendar is still the calendar.
update_court_calendar <- function(site_dir, as_of = Sys.Date()) {
  old <- read_court_calendar(site_dir)
  new <- tryCatch(fetch_court_calendar(from = as_of),
                  error = function(e) { cat("Court calendar unavailable:", conditionMessage(e), "\n"); NULL })
  if (is.null(new) || !nrow(new)) return(old)
  keep <- old[old$date < min(new$date), , drop = FALSE]
  all <- rbind(keep, new)
  p <- file.path(site_dir, "conferences", COURT_CAL_FILE)
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  w <- all; w$date <- format(w$date, "%Y-%m-%d")
  write_json(w, p, auto_unbox = TRUE, dataframe = "rows")
  cat(sprintf("Court calendar: %d marked day(s), %s to %s; %d conference(s) ahead\n", nrow(all),
              format(min(all$date)), format(max(all$date)),
              sum(all$kind == "conference" & all$date >= as_of)))
  all
}
