# watch_list.R -----------------------------------------------------------------
# Client-side Saved Cases / Watchlist:
#   * cases/watch_status.json -- compact static status index for active and
#     recently decided dockets, refreshed incrementally on every daily and
#     conference build so /saved.html and index.html can show live posture,
#     upcoming Court dates, grant forecasts, and "Updated since last seen"
#     badges with zero backend, zero logins, and zero cookies.
#   * saved.html              -- dedicated watchlist manager with quick-add
#     search across the 55k-case corpus, private local notes, shareable URL
#     hash lists (#cases=...), .ics calendar export, and JSON backup/import.
#   * watch_home_panel()      -- hidden-until-nonempty "Following" card on the
#     landing page.

local({
  here <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NA)
  find <- function(f) {
    if (!is.na(here) && file.exists(file.path(here, f))) file.path(here, f)
    else if (file.exists(file.path("R", f))) file.path("R", f) else f
  }
  if (!exists("fill_palette")) sys.source(find("palette.R"), envir = globalenv())
  if (!exists("site_masthead")) sys.source(find("site_nav.R"), envir = globalenv())
  if (!exists("social_meta")) sys.source(find("site_meta.R"), envir = globalenv())
})

WATCH_STATUS_FILE    <- "watch_status.json"
WATCH_RETENTION_DAYS <- 540L

.w_clean_text <- function(x, max_chars = 160L) {
  if (is.null(x) || !length(x) || is.na(x[1])) return(NA_character_)
  s <- as.character(x[1])
  s <- gsub("[\x01-\x1f]+", " ", s, perl = TRUE)
  s <- trimws(gsub("[[:space:]]+", " ", s))
  if (!nzchar(s)) return(NA_character_)
  if (nchar(s) > max_chars) {
    cut <- substr(s, 1L, max_chars - 1L)
    cut <- sub("\\s+\\S*$", "", cut)
    s <- paste0(if (nzchar(cut)) cut else substr(s, 1L, max_chars - 1L), "\u2026")
  }
  s
}

.w_parse_event_dates <- function(ev) {
  if (!is.data.frame(ev) || !nrow(ev) || !("Date" %in% names(ev))) return(as.Date(character()))
  raw <- as.character(ev$Date)
  d <- suppressWarnings(lubridate::mdy(raw))
  # Fallback for ISO YYYY-MM-DD dates in synthetic/test fixtures.
  miss <- is.na(d) & grepl("^\\d{4}-\\d{2}-\\d{2}$", raw)
  if (any(miss)) d[miss] <- suppressWarnings(as.Date(raw[miss]))
  d
}

.w_compact <- function(x) {
  keep <- !vapply(x, function(v) {
    is.null(v) || length(v) == 0L || (is.atomic(v) && length(v) == 1L && is.na(v)) ||
      (is.character(v) && length(v) == 1L && !nzchar(v))
  }, logical(1))
  x[keep]
}

#' Summarize one docket row into a compact status entry for cases/watch_status.json.
#'
#' Pure and network-free: mirrors the classification rules in docket_page() so
#' the watchlist never disagrees with a case's own page.
summarize_watch_case <- function(cx, today = Sys.Date(), cls_row = NULL,
                                 models = NULL, signals = NULL,
                                 opinion = NA_character_, reader = NA_character_) {
  today <- as.Date(today)
  dkt <- as.character(cx$dkt[1])
  ev  <- if ("events" %in% names(cx) && length(cx$events)) cx$events[[1]] else NULL
  par <- if ("parties" %in% names(cx) && length(cx$parties)) cx$parties[[1]] else NULL
  rel <- if ("related" %in% names(cx) && !is.na(cx$related[1])) as.character(cx$related[1]) else ""
  ty  <- if ("type" %in% names(cx) && !is.na(cx$type[1]) && nzchar(cx$type[1])) as.character(cx$type[1]) else "paid"
  is_app  <- identical(ty, "app")
  is_orig <- identical(ty, "orig") || (exists("is_original_docket") && isTRUE(is_original_docket(dkt)))
  if (is_orig) ty <- "orig"

  raw_cap <- if ("caption" %in% names(cx) && !is.na(cx$caption[1])) as.character(cx$caption[1]) else dkt
  cap <- trimws(gsub("[[:space:]]+", " ", gsub(",\\s*Petitioners?|,\\s*Respondents?", "", raw_cap, perl = TRUE)))
  if (!nzchar(cap)) cap <- dkt

  if (is.null(cls_row) && !is_app && !is_orig && exists("classify_petitions"))
    cls_row <- tryCatch(classify_petitions(cx)[1, ], error = function(e) NULL)

  outcome <- if (!is.null(cls_row) && "outcome" %in% names(cls_row)) as.character(cls_row$outcome[1]) else NA_character_
  ev_dates <- .w_parse_event_dates(ev)
  ev_txt   <- if (is.data.frame(ev) && "Proceedings and Orders" %in% names(ev))
    as.character(ev[["Proceedings and Orders"]]) else character()

  arg <- if (exists("classify_argument")) {
    tryCatch(classify_argument(ev), error = function(e) NULL)
  } else NULL
  if (is.null(arg)) {
    arg <- list(argued_date = as.Date(NA), decided_date = as.Date(NA),
                scheduled_date = as.Date(NA), dismissed_date = as.Date(NA))
  }

  if (is_app && is.na(outcome) && is.data.frame(ev) && exists("classify_application_events")) {
    ac <- tryCatch(classify_application_events(ev_txt, ev_dates, dkt), error = function(e) NULL)
    if (!is.null(ac)) outcome <- ac$outcome
  }
  if (is_orig && is.data.frame(ev) && exists("classify_original_events")) {
    oc <- tryCatch(classify_original_events(ev_txt, ev_dates), error = function(e) NULL)
    if (!is.null(oc)) outcome <- oc$outcome
  }

  # Distinct conference distributions from the docket text.
  cds <- if (exists("conference_dates_from_events") && is.data.frame(ev)) {
    tryCatch(conference_dates_from_events(ev), error = function(e) as.Date(character()))
  } else as.Date(character())
  cds <- sort(unique(cds[!is.na(cds)]))
  n_conf <- length(cds)

  # Human status label (`s`) and active/decided bucket (`k`).
  status <- "Pending"
  kind   <- "active"
  if (is_app) {
    if (identical(outcome, "granted")) {
      status <- "Granted (app)"; kind <- "decided"
    } else if (identical(outcome, "denied")) {
      status <- "Denied (app)"; kind <- "decided"
    } else if (identical(outcome, "dismissed")) {
      status <- "Dismissed"; kind <- "decided"
    } else if (identical(outcome, "deferred")) {
      status <- "Referred to Court"; kind <- "active"
    } else {
      status <- "Application"; kind <- "active"
    }
  } else if (is_orig) {
    if (!is.na(arg$decided_date)) {
      status <- "Decided"; kind <- "decided"
    } else if (identical(outcome, "denied")) {
      status <- "Leave denied"; kind <- "decided"
    } else if (identical(outcome, "dismissed")) {
      status <- "Dismissed"; kind <- "decided"
    } else if (!is.na(arg$argued_date)) {
      status <- "Argued"; kind <- "active"
    } else if (identical(outcome, "granted")) {
      status <- "Leave granted"; kind <- "active"
    } else {
      status <- "Original"; kind <- "active"
    }
  } else {
    if (identical(outcome, "denied")) {
      status <- "Denied"; kind <- "decided"
    } else if (identical(outcome, "gvr")) {
      status <- "GVR"; kind <- "decided"
    } else if (identical(outcome, "dismissed")) {
      status <- "Dismissed"; kind <- "decided"
    } else if (!is.na(arg$decided_date)) {
      status <- "Decided"; kind <- "decided"
    } else if (!is.na(arg$argued_date)) {
      status <- "Argued"; kind <- "active"
    } else if (identical(outcome, "granted")) {
      status <- "Granted"; kind <- "active"
    } else if (identical(outcome, "relisted") ||
               (n_conf >= 2L && (is.na(outcome) || identical(outcome, "pending")))) {
      status <- "Relisted"; kind <- "active"
    } else {
      status <- "Pending"; kind <- "active"
    }
  }

  # Upcoming milestone (only future / today dates).
  next_date <- as.Date(NA)
  next_lab  <- NA_character_
  if (identical(kind, "active")) {
    if (!is.na(arg$scheduled_date) && arg$scheduled_date >= today) {
      next_date <- arg$scheduled_date
      next_lab  <- "Argument"
    } else if (length(cds) && any(cds >= today) && !identical(status, "Granted") && !identical(status, "Argued")) {
      next_date <- min(cds[cds >= today])
      next_lab  <- "Conference"
    }
  }

  # Latest proceedings entry (the change-detection anchor for "Updated" badges).
  last_date  <- as.Date(NA)
  last_entry <- NA_character_
  if (length(ev_dates) && any(!is.na(ev_dates))) {
    ok <- which(!is.na(ev_dates))
    best_d <- max(ev_dates[ok])
    # Ties broken by LAST row on that date (proceedings run chronologically).
    idx_best <- max(ok[ev_dates[ok] == best_d])
    last_date  <- best_d
    last_entry <- .w_clean_text(ev_txt[idx_best], max_chars = 160L)
  } else if ("date" %in% names(cx) && !is.na(cx$date[1])) {
    last_date <- as.Date(cx$date[1])
  }

  # Cert-grant probability for active pending/relisted paid petitions.
  prob <- NA_real_
  if (identical(ty, "paid") && identical(kind, "active") &&
      !(status %in% c("Granted", "Argued")) && !is.null(models) && !is.null(models$baseline) &&
      exists("score_case")) {
    as_of <- if (length(cds)) {
      ahead <- cds[cds >= today]
      if (length(ahead)) min(ahead) else max(cds)
    } else as.Date(NA)
    if (!is.na(as_of) && exists("score_conference")) {
      sc_c <- tryCatch(score_conference(models, cx$caption[1], cx$lower[1], par,
                                        cx$date[1], cx$lower_date[1], rel,
                                        events = ev, as_of = as_of, signals = signals),
                       error = function(e) NULL)
      if (!is.null(sc_c) && !is.null(sc_c$p_grant_ever) && !is.na(sc_c$p_grant_ever))
        prob <- round(as.numeric(sc_c$p_grant_ever), 3L)
    }
    if (is.na(prob)) {
      sc_b <- tryCatch(score_case(models$baseline, cx$caption[1], cx$lower[1], par,
                                  cx$date[1], cx$lower_date[1], rel,
                                  signals = signals, counsel_index = models$counsel_index),
                       error = function(e) NULL)
      if (!is.null(sc_b) && !is.null(sc_b$prob) && !is.na(sc_b$prob))
        prob <- round(as.numeric(sc_b$prob), 3L)
    }
  }

  .w_compact(list(
    c  = cap,
    t  = ty,
    s  = status,
    k  = kind,
    rl = if (identical(kind, "active") && n_conf >= 2L && !is_app && !is_orig &&
             !(status %in% c("Granted", "Argued"))) as.integer(n_conf - 1L) else NULL,
    nd = if (!is.na(next_date)) format(next_date, "%Y-%m-%d") else NULL,
    nl = next_lab,
    ld = if (!is.na(last_date)) format(last_date, "%Y-%m-%d") else NULL,
    le = last_entry,
    p  = prob,
    op = if (!is.na(opinion) && nzchar(opinion)) opinion else NULL,
    ar = if (!is.na(reader)  && nzchar(reader))  reader  else NULL
  ))
}

#' Incrementally update cases/watch_status.json for active and recently-decided
#' cases. Byte-stable when nothing changed, and prunes closed entries older than
#' `retention_days` so the file stays fast to fetch on /saved.html and /.
update_watch_status <- function(cases, site_dir, today = Sys.Date(),
                                models = NULL, signals_map = NULL,
                                opinion_map = NULL, reader_map = NULL,
                                retention_days = WATCH_RETENTION_DAYS) {
  today <- as.Date(today)
  cutoff <- today - as.integer(retention_days)
  cases_dir <- file.path(site_dir, "cases")
  dir.create(cases_dir, recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(cases_dir, WATCH_STATUS_FILE)

  idx <- if (file.exists(out_path)) {
    tryCatch(jsonlite::fromJSON(out_path, simplifyVector = FALSE), error = function(e) list())
  } else list()
  if (!is.list(idx)) idx <- list()

  # Load on-site opinion and argument reader maps if not supplied.
  if (is.null(opinion_map)) {
    op_p <- file.path(site_dir, "opinions", "index.json")
    opinion_map <- if (file.exists(op_p)) {
      tryCatch({
        oi <- jsonlite::fromJSON(op_p, simplifyVector = FALSE)
        vapply(oi, function(e) e$href %||% NA_character_, character(1))
      }, error = function(e) character())
    } else character()
  }
  if (is.null(reader_map)) {
    rd_p <- file.path(site_dir, "arguments", "readers.json")
    reader_map <- if (file.exists(rd_p)) {
      tryCatch(unlist(jsonlite::fromJSON(rd_p, simplifyVector = FALSE)), error = function(e) character())
    } else character()
  }

  if (!is.null(cases) && is.data.frame(cases) && nrow(cases) > 0L) {
    # Deduplicate by docket (last row wins when a batch combines snapshots).
    keep_i <- !duplicated(cases$dkt, fromLast = TRUE)
    cases <- cases[keep_i, , drop = FALSE]

    cls_tbl <- if (exists("classify_petitions")) {
      tryCatch(classify_petitions(cases), error = function(e) NULL)
    } else NULL
    cls_ix <- if (!is.null(cls_tbl) && nrow(cls_tbl)) match(cases$dkt, cls_tbl$dkt) else rep(NA_integer_, nrow(cases))

    for (i in seq_len(nrow(cases))) {
      dkt <- as.character(cases$dkt[i])
      if (is.na(dkt) || !nzchar(dkt)) next
      crow <- if (!is.na(cls_ix[i])) cls_tbl[cls_ix[i], , drop = FALSE] else NULL
      sig  <- if (!is.null(signals_map)) signals_map[[dkt]] else NULL
      op   <- if (dkt %in% names(opinion_map)) unname(opinion_map[[dkt]]) else NA_character_
      ar   <- if (dkt %in% names(reader_map))  unname(reader_map[[dkt]])  else NA_character_

      rec <- summarize_watch_case(cases[i, , drop = FALSE], today = today,
                                  cls_row = crow, models = models, signals = sig,
                                  opinion = op, reader = ar)
      rec_ld <- if (!is.null(rec$ld)) suppressWarnings(as.Date(rec$ld)) else as.Date(NA)
      # Keep every active docket and every recently-decided docket; skip old
      # back-catalog closed dockets so a bulk re-render never bloats the index.
      if (identical(rec$k, "active") || is.na(rec_ld) || rec_ld >= cutoff) {
        idx[[dkt]] <- rec
      } else {
        idx[[dkt]] <- NULL
      }
    }
  }

  # Refresh stale upcoming dates & prune aged-out decided entries.
  if (length(idx)) {
    keep_names <- character()
    for (dkt in names(idx)) {
      rec <- idx[[dkt]]
      if (!is.list(rec)) next
      if (!is.null(rec$nd)) {
        nd <- suppressWarnings(as.Date(rec$nd))
        if (!is.na(nd) && nd < today) {
          rec$nd <- NULL; rec$nl <- NULL
        }
      }
      rec_ld <- if (!is.null(rec$ld)) suppressWarnings(as.Date(rec$ld)) else as.Date(NA)
      if (identical(rec$k, "decided") && !is.na(rec_ld) && rec_ld < cutoff) next
      idx[[dkt]] <- rec
      keep_names <- c(keep_names, dkt)
    }
    idx <- idx[sort(keep_names)]
  }

  payload <- if (length(idx)) {
    jsonlite::toJSON(idx, auto_unbox = TRUE, pretty = FALSE)
  } else "{}"
  new_txt <- paste0(as.character(payload), "\n")
  old_txt <- if (file.exists(out_path)) paste(readLines(out_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n") else ""
  if (!identical(paste0(old_txt, "\n"), new_txt) && !identical(old_txt, as.character(payload))) {
    writeLines(enc2utf8(as.character(payload)), out_path, useBytes = TRUE)
  }
  invisible(length(idx))
}

# ---- Homepage panel (hidden until localStorage holds >= 1 saved case) --------

watch_home_panel <- function() {
  htmltools::tagList(
    htmltools::tags$section(
      id = "watch-home",
      class = "wpanel",
      hidden = "hidden",
      `aria-label` = "Saved cases",
      htmltools::tags$div(
        class = "wpanel-head",
        htmltools::tags$h2("Saved cases"),
        htmltools::tags$span(id = "watch-home-meta", class = "wpanel-meta"),
        htmltools::tags$a(href = "/saved.html", class = "wpanel-all",
                          htmltools::HTML("Manage all &rarr;"))
      ),
      htmltools::tags$ul(id = "watch-home-list", class = "wpanel-list")
    ),
    htmltools::tags$script(src = "/watch.js", defer = "defer")
  )
}

# ---- /saved.html page --------------------------------------------------------

WATCH_CSS <- "
/* ---- /saved.html ---- */
.w-add{margin:1.5rem 0 1.2rem;position:relative}
.w-add label{display:block;font:600 .7rem/1 'Newsreader',Georgia,serif;
  letter-spacing:.16em;text-transform:uppercase;color:var(--faint,@faint@);margin:0 0 .45rem}
.w-add-row{position:relative}
.w-add input{width:100%;font:400 1rem/1.35 'Newsreader',Georgia,serif;
  padding:.58rem .8rem;background:var(--panel,@panel@);color:var(--ink,@ink@);
  border:1px solid var(--rule,@rule@);border-radius:0}
.w-add input:focus{outline:none;border-color:var(--accent,@accent@)}
.w-add-res{position:absolute;left:0;right:0;top:100%;z-index:20;margin:0;padding:0;
  list-style:none;background:var(--panel,@panel@);border:1px solid var(--rule,@rule@);
  border-top:0;box-shadow:0 8px 20px rgba(@ink:rgb@,.08);max-height:20rem;overflow-y:auto}
.w-add-res li{display:flex;align-items:baseline;justify-content:space-between;gap:.8rem;
  padding:.5rem .8rem;border-bottom:1px solid var(--rule,@rule@);cursor:pointer}
.w-add-res li:last-child{border-bottom:0}
.w-add-res li:hover,.w-add-res li[aria-selected='true']{background:rgba(@accent:rgb@,.06)}
.w-add-cap{font-weight:600;color:var(--ink,@ink@);font-size:.96rem}
.w-add-dkt{font-size:.82rem;color:var(--faint,@faint@);font-variant-numeric:tabular-nums;white-space:nowrap}
.w-add-tag{font:600 .68rem/1 'Newsreader',Georgia,serif;letter-spacing:.14em;
  text-transform:uppercase;color:var(--accent,@accent@);white-space:nowrap;flex:none}
.w-shared{background:var(--panel,@panel@);border:1px solid var(--rule,@rule@);
  border-left:4px solid var(--accent,@accent@);padding:1rem 1.2rem;margin:0 0 1.4rem}
.w-shared h2{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.05rem;
  color:var(--accent,@accent@);margin:0 0 .35rem;letter-spacing:0;text-transform:none;border:0;padding:0}
.w-shared-dek{font-size:.92rem;color:var(--ink-soft,@ink-soft@);margin:0 0 .75rem}
.w-shared-list{list-style:none;margin:0 0 .85rem;padding:0;border-top:1px solid var(--rule,@rule@)}
.w-shared-list li{display:flex;justify-content:space-between;align-items:baseline;gap:.8rem;
  padding:.42rem 0;border-bottom:1px solid var(--rule,@rule@);font-size:.94rem}
.w-shared-list a{color:var(--ink,@ink@);text-decoration:none;font-weight:600}
.w-shared-list a:hover{color:var(--accent,@accent@)}
.w-shared-acts{display:flex;flex-wrap:wrap;gap:.6rem;align-items:center}
.w-bar{display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;
  gap:.65rem 1rem;padding-bottom:.65rem;border-bottom:1px solid var(--rule,@rule@);margin:1.2rem 0 0}
.w-tabs{display:flex;flex-wrap:wrap;gap:.25rem .85rem}
.w-tab{background:none;border:0;border-bottom:2px solid transparent;padding:.3rem 0;
  cursor:pointer;font:600 .72rem/1 'Newsreader',Georgia,serif;letter-spacing:.14em;
  text-transform:uppercase;color:var(--faint,@faint@)}
.w-tab:hover{color:var(--accent,@accent@)}
.w-tab[aria-pressed='true']{color:var(--accent,@accent@);border-bottom-color:var(--accent,@accent@)}
.w-controls{display:flex;flex-wrap:wrap;align-items:center;gap:.6rem}
.w-sort{font:400 .86rem/1.2 'Newsreader',Georgia,serif;padding:.3rem .5rem;
  background:var(--panel,@panel@);color:var(--ink,@ink@);border:1px solid var(--rule,@rule@)}
.w-btn{font:600 .7rem/1 'Newsreader',Georgia,serif;letter-spacing:.14em;text-transform:uppercase;
  padding:.48rem .78rem;background:var(--panel,@panel@);color:var(--ink,@ink@);
  border:1px solid var(--rule,@rule@);cursor:pointer;text-decoration:none;display:inline-flex;
  align-items:center;gap:.35rem}
.w-btn:hover{border-color:var(--accent,@accent@);color:var(--accent,@accent@)}
.w-btn:focus-visible{outline:2px solid var(--accent,@accent@);outline-offset:2px}
.w-btn.pri{background:var(--accent,@accent@);border-color:var(--accent,@accent@);color:var(--panel,@panel@)}
.w-btn.pri:hover{opacity:.9;color:var(--panel,@panel@)}
.w-btn.quiet{border:0;padding:.3rem .2rem;color:var(--faint,@faint@);background:none}
.w-btn.quiet:hover{color:var(--accent,@accent@)}
.w-list{list-style:none;margin:0;padding:0}
.w-item{padding:1rem 0;border-bottom:1px solid var(--rule,@rule@)}
.w-item.is-upd{border-left:3px solid var(--accent,@accent@);padding-left:.85rem;margin-left:-.85rem}
.w-top{display:flex;align-items:baseline;justify-content:space-between;gap:.8rem}
.w-title{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.12rem;line-height:1.25;
  color:var(--ink,@ink@);text-decoration:none}
.w-title:hover{color:var(--accent,@accent@)}
.w-dkt{font-family:'Newsreader',Georgia,serif;font-weight:400;font-size:.86rem;
  color:var(--faint,@faint@);font-variant-numeric:tabular-nums;margin-left:.45rem;white-space:nowrap}
.w-meta{display:flex;flex-wrap:wrap;align-items:baseline;gap:.35rem .75rem;
  margin:.3rem 0 0;font-size:.86rem;color:var(--ink-soft,@ink-soft@);font-variant-numeric:tabular-nums}
.w-chip{font:600 .66rem/1 'Newsreader',Georgia,serif;letter-spacing:.14em;text-transform:uppercase;
  padding:.22rem .45rem;border:1px solid var(--rule,@rule@);color:var(--ink-soft,@ink-soft@);
  background:var(--panel,@panel@)}
.w-chip.act{border-color:rgba(@accent:rgb@,.45);color:var(--accent,@accent@)}
.w-upd{font:600 .66rem/1 'Newsreader',Georgia,serif;letter-spacing:.14em;text-transform:uppercase;
  color:var(--panel,@panel@);background:var(--accent,@accent@);padding:.22rem .45rem}
.w-entry{margin:.42rem 0 0;font-size:.92rem;color:var(--ink-soft,@ink-soft@);line-height:1.45}
.w-entry time{color:var(--faint,@faint@);font-variant-numeric:tabular-nums;margin-right:.4rem}
.w-links{margin:.32rem 0 0;font-size:.84rem;color:var(--faint,@faint@)}
.w-links a{color:var(--accent,@accent@);text-decoration:none;border-bottom:1px solid rgba(@accent:rgb@,.35)}
.w-links a:hover{border-bottom-color:var(--accent,@accent@)}
.w-note-row{margin:.45rem 0 0;display:flex;align-items:baseline;gap:.5rem}
.w-note-in{width:100%;font:italic .9rem/1.4 'Newsreader',Georgia,serif;color:var(--ink-soft,@ink-soft@);
  background:transparent;border:0;border-bottom:1px dashed transparent;padding:.15rem 0}
.w-note-in::placeholder{color:var(--faint,@faint@);font-style:italic;opacity:.75}
.w-note-in:hover{border-bottom-color:var(--rule,@rule@)}
.w-note-in:focus{outline:none;border-bottom-color:var(--accent,@accent@);background:var(--panel,@panel@);
  padding:.2rem .4rem;font-style:normal;color:var(--ink,@ink@)}
.w-empty{background:var(--panel,@panel@);border:1px solid var(--rule,@rule@);padding:1.4rem 1.5rem;margin:1.2rem 0}
.w-empty h2{font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.15rem;
  color:var(--ink,@ink@);margin:0 0 .4rem;letter-spacing:0;text-transform:none;border:0;padding:0}
.w-empty p{margin:.4rem 0;font-size:.96rem;color:var(--ink-soft,@ink-soft@)}
.w-tools{margin:1.6rem 0 0;padding:1rem 1.2rem;background:var(--panel,@panel@);
  border:1px solid var(--rule,@rule@)}
.w-tools-h{font:600 .7rem/1 'Newsreader',Georgia,serif;letter-spacing:.16em;
  text-transform:uppercase;color:var(--faint,@faint@);margin:0 0 .7rem}
.w-tools-row{display:flex;flex-wrap:wrap;gap:.55rem;align-items:center}
.w-title-in{font:400 .9rem/1.2 'Newsreader',Georgia,serif;padding:.42rem .6rem;
  background:var(--paper,@paper@);color:var(--ink,@ink@);border:1px solid var(--rule,@rule@);
  min-width:12rem;flex:1 1 12rem;max-width:20rem}
.w-title-in:focus{outline:none;border-color:var(--accent,@accent@)}
.w-toast{margin:.85rem 0 0;min-height:1.4rem;font-size:.9rem;color:var(--accent,@accent@)}
.w-toast button{margin-left:.6rem;font:600 .7rem/1 'Newsreader',Georgia,serif;letter-spacing:.12em;
  text-transform:uppercase;background:none;border:0;border-bottom:1px solid var(--accent,@accent@);
  color:var(--accent,@accent@);cursor:pointer;padding:0}
.w-foot{margin:1.8rem 0 0;padding-top:1rem;border-top:1px solid var(--rule,@rule@);
  font-size:.86rem;color:var(--faint,@faint@);line-height:1.55}
@media(max-width:640px){
  .w-top{flex-direction:column;gap:.35rem}
  .w-item.is-upd{margin-left:0;padding-left:.7rem}
  .w-bar{flex-direction:column;align-items:flex-start}
}
" |> fill_palette()

#' Write the dedicated /saved.html watchlist page.
write_saved_page <- function(out_path) {
  body <- htmltools::tags$body(
    htmltools::HTML(site_masthead(active = "/saved.html")),
    htmltools::tags$main(
      id = "main", class = "wrap",
      htmltools::tags$p(class = "kicker", "Watchlist"),
      htmltools::tags$h1("Saved Cases"),
      htmltools::tags$hr(class = "brule"),
      htmltools::tags$p(class = "dek", smarten(paste(
        "Follow Supreme Court cases in this browser. Live posture, upcoming",
        "Court dates and recent docket activity refresh with each build \u2014",
        "no account or cookies required."))),
      # Shared-list preview (#cases=...) populated by watch.js when present.
      htmltools::tags$section(
        id = "w-shared", class = "w-shared", hidden = "hidden",
        `aria-label` = "Shared watchlist preview",
        htmltools::tags$h2(id = "w-shared-title", "Shared watchlist"),
        htmltools::tags$p(id = "w-shared-dek", class = "w-shared-dek"),
        htmltools::tags$ul(id = "w-shared-list", class = "w-shared-list"),
        htmltools::tags$div(
          class = "w-shared-acts",
          htmltools::tags$button(id = "w-shared-add", type = "button", class = "w-btn pri",
                                 "Add to my saved cases"),
          htmltools::tags$button(id = "w-shared-dismiss", type = "button", class = "w-btn",
                                 "Dismiss")
        )
      ),
      # Quick-add search box backed by /cases/search.json.
      htmltools::tags$div(
        class = "w-add",
        htmltools::tags$label(`for` = "w-add-in", "Add a case by name or docket number"),
        htmltools::tags$div(
          class = "w-add-row",
          htmltools::tags$input(
            id = "w-add-in", type = "search", autocomplete = "off",
            placeholder = "Search 56,000+ dockets (e.g. 25-123 or Skrmetti)\u2026",
            role = "combobox", `aria-autocomplete` = "list",
            `aria-controls` = "w-add-res", `aria-expanded` = "false"
          ),
          htmltools::tags$ul(id = "w-add-res", class = "w-add-res", role = "listbox", hidden = "hidden")
        )
      ),
      # Filter + sort toolbar (shown once >= 1 case is saved).
      htmltools::tags$div(
        id = "w-toolbar", class = "w-bar", hidden = "hidden",
        htmltools::tags$div(
          class = "w-tabs", role = "group", `aria-label` = "Filter saved cases",
          htmltools::tags$button(type = "button", class = "w-tab", `data-filter` = "all",     `aria-pressed` = "true",  "All"),
          htmltools::tags$button(type = "button", class = "w-tab", `data-filter` = "updated", `aria-pressed` = "false", "Updated"),
          htmltools::tags$button(type = "button", class = "w-tab", `data-filter` = "active",  `aria-pressed` = "false", "Active"),
          htmltools::tags$button(type = "button", class = "w-tab", `data-filter` = "decided", `aria-pressed` = "false", "Decided")
        ),
        htmltools::tags$div(
          class = "w-controls",
          htmltools::tags$button(id = "w-mark-seen", type = "button", class = "w-btn quiet", hidden = "hidden",
                                 "Mark all seen"),
          htmltools::tags$label(`for` = "w-sort", class = "vh", "Sort saved cases"),
          htmltools::tags$select(
            id = "w-sort", class = "w-sort",
            htmltools::tags$option(value = "priority", "Upcoming & updated"),
            htmltools::tags$option(value = "recent",   "Recently updated"),
            htmltools::tags$option(value = "saved",    "Recently saved"),
            htmltools::tags$option(value = "docket",   "Docket number")
          )
        )
      ),
      htmltools::tags$div(id = "w-toast", class = "w-toast", role = "status", `aria-live` = "polite"),
      htmltools::tags$ul(id = "w-list", class = "w-list"),
      htmltools::tags$div(
        id = "w-empty", class = "w-empty",
        htmltools::tags$h2("No saved cases yet"),
        htmltools::tags$p(smarten(paste(
          "Click Follow on any case page, or search above to add cases here.",
          "Whenever a followed case picks up a new filing, conference date,",
          "order or opinion, it will be highlighted at the top of this page."))),
        htmltools::tags$p(
          htmltools::tags$button(id = "w-empty-import", type = "button", class = "w-btn",
                                 "Import saved list (JSON)")
        )
      ),
      # Tier 2: share link, calendar (.ics), backup/import.
      htmltools::tags$section(
        id = "w-tools", class = "w-tools", hidden = "hidden",
        `aria-label` = "Share and export watchlist",
        htmltools::tags$p(class = "w-tools-h", "Share, calendar & backup"),
        htmltools::tags$div(
          class = "w-tools-row",
          htmltools::tags$label(`for` = "w-share-title", class = "vh", "Optional title for shared link"),
          htmltools::tags$input(id = "w-share-title", type = "text", class = "w-title-in",
                                maxlength = "80", placeholder = "Optional list title for link\u2026"),
          htmltools::tags$button(id = "w-copy-link", type = "button", class = "w-btn", "Copy share link"),
          htmltools::tags$button(id = "w-export-ics", type = "button", class = "w-btn", "Calendar (.ics)"),
          htmltools::tags$button(id = "w-export-json", type = "button", class = "w-btn", "Export JSON"),
          htmltools::tags$button(id = "w-import-btn", type = "button", class = "w-btn", "Import JSON")
        )
      ),
      htmltools::tags$input(id = "w-import-file", type = "file", accept = ".json,application/json", hidden = "hidden"),
      htmltools::tags$p(
        class = "w-foot",
        smarten(paste(
          "Saved cases and notes are stored locally in your browser \u2014 nothing is",
          "sent to a server. To move your list to another device, or to keep a",
          "permanent copy in Safari (which may clear browser storage after seven",
          "days of inactivity), bookmark your share link or export a JSON backup."))
      ),
      htmltools::tags$script(src = "/watch.js", defer = "defer")
    )
  )

  html <- paste0(
    "<!DOCTYPE html>\n<html lang=\"en\">\n",
    page_head(
      title = "Saved Cases \u2014 Supreme Court Report",
      jsonld = site_breadcrumb_jsonld("Saved Cases"),
      extra_css = WATCH_CSS,
      description = paste(
        "Follow U.S. Supreme Court dockets in your browser with live status,",
        "upcoming conference and argument dates, shareable watchlists and calendar export."),
      path = "/saved.html"
    ),
    "\n", as.character(body), "\n</html>\n"
  )
  if (exists("smarten_html")) html <- smarten_html(html)
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(html), out_path, useBytes = TRUE)
  invisible(out_path)
}
