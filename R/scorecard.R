# scorecard.R ------------------------------------------------------------------
# The Forecast Scorecard: the site's prospective forecasts held to the Court's
# orders. Writes
#
#   scorecard/scorecard.json   the data: every ledger entry with its outcome
#   scorecard/index.html       the page (masthead, prose, empty chart slots)
#   scorecard/scorecard.js     draws the page from the JSON, in the browser
#
# WHERE THE FORECASTS COME FROM, AND WHY ONLY THERE. The ledger,
# cases/forecasts.json (R/forecast_log.R): append-only, written only for
# conferences that have not happened yet. Nothing else on the site is a record
# of what was said in advance. The conference pages are not: they re-score past
# conferences with TODAY's model and the case as it stands now, and their
# Forecast data column is P(granted ever), not P(granted here). Scored from the
# pages, the first two OT2026 conferences "expected" 23 grants against 5; from
# the ledger, 8.4 against 5. Do not let a convenience source creep back in.
#
# WHERE THE OUTCOMES COME FROM. The parsed order lists under orders/
# (R/orders_list.R), so the daily -- which parses a new list the day it is
# released, but holds no conference distributions -- can rebuild the scorecard
# without the full-term snapshot. A conference's outcome is read from the
# orders released from its date up to the next conference:
#
#   granted / gvr / denied   the first such disposition in that window
#   carried                  none: relisted, held, rescheduled, CVSG, or only
#                            the IFP motion decided
#   ever                     the first disposition at any time since; "pending"
#                            if none yet
#
# A conference is "decided" once an order LIST (not just a miscellaneous order)
# has appeared in its window: grants can come out the afternoon of the
# conference, but denials wait for the list.
#
# CASE DETAILS. Caption, court below and counsel come from `dist` when the
# conferences run passes it; otherwise from the previous scorecard.json, then
# cases/search.json for the caption alone. Subject areas from cases/subjects.json.
#
# THE YARDSTICK. scorecard_reference() is the conference model's granted-here
# backtest: rolling origin, trained on Terms before t and scored on t. One run
# for every figure on the page, so the AUC, Brier, calibration slope and
# top-10% recall agree with each other.
#
# It is read from data/model_facts.json, which the trainer writes beside the
# artifact (conference_oos_eval(), R/cert_model.R). It used to be a list of
# constants copied from a hand-run table, and a retrain would have left the
# page holding the new model to the old model's record -- including a sentence
# saying the forecasts "ran slightly over-dispersed (calibration slope 0.87)"
# about a model whose slope is 0.99.

suppressPackageStartupMessages(library(jsonlite))

SCORECARD_DIR  <- "scorecard"
SCORECARD_JSON <- "scorecard.json"

scorecard_reference <- function(facts_dir = "data") {
  path <- file.path(facts_dir, "model_facts.json")
  if (!file.exists(path)) stop("scorecard_reference(): ", path, " does not exist; the trainer writes it")
  mf <- fromJSON(path, simplifyVector = FALSE)
  g <- function(k, d = NULL) {
    v <- mf$facts[[paste0("conference.granted.ro.", k)]]
    if (is.null(v)) stop("scorecard_reference(): no fact conference.granted.ro.", k, " in ", path)
    if (is.null(d)) v else round(v, d)
  }
  list(scheme = sprintf("Rolling origin, OT%d–OT%d", mf$facts[["conference.ro.first"]], mf$facts[["conference.ro.last"]]),
       trained_on = mf$trained_on,
       rows = as.integer(g("n")), events = as.integer(g("n_pos")),
       base = g("base_rate", 4), auc = g("auc", 3), auc_ci = c(g("auc_lo", 3), g("auc_hi", 3)),
       ap = g("ap", 3), brier = g("brier", 4), brier_skill = g("brier_skill", 3),
       logloss = g("logloss", 4), cal_slope = g("slope", 3), cal_intercept = g("intercept", 3),
       top10_recall = g("top10_recall", 3))
}

# The petition-stage baseline model's rolling-origin backtest from data/model_facts.json,
# used as the yardstick for the Scorecard's "At filing" view.
scorecard_filing_reference <- function(facts_dir = "data") {
  path <- file.path(facts_dir, "model_facts.json")
  if (!file.exists(path)) stop("scorecard_filing_reference(): ", path, " does not exist; the trainer writes it")
  mf <- fromJSON(path, simplifyVector = FALSE)
  g <- function(k) {
    v <- mf$facts[[k]]
    if (is.null(v)) stop("scorecard_filing_reference(): no fact ", k, " in ", path)
    v
  }
  n <- as.integer(g("ro.baseline.n"))
  ev <- as.integer(g("ro.baseline.n_pos"))
  base <- ev / n
  brier <- as.numeric(g("ro.baseline.brier"))
  skill <- if (base > 0 && base < 1) 1 - brier / (base * (1 - base)) else NA_real_
  list(scheme = sprintf("Rolling origin, OT%d–OT%d", mf$facts[["ro.first"]], mf$facts[["ro.last"]]),
       trained_on = mf$trained_on,
       rows = n, events = ev,
       base = round(base, 4), auc = round(g("ro.baseline.auc"), 3),
       ap = round(g("ro.baseline.ap"), 3), brier = round(brier, 4),
       brier_skill = round(skill, 3),
       top10_obs = round(g("baseline.top_decile.obs"), 3),
       top10_pred = round(g("baseline.top_decile.pred"), 3))
}

# A conference belongs to the Term it opens or continues: the long conference in
# late September is the new Term's, a June conference the old one's.
.sc_term <- function(d) {
  d <- as.Date(d)
  y <- as.integer(format(d, "%Y"))
  ifelse(as.integer(format(d, "%m")) >= 8L, y, y - 1L)
}

# Every order entry released on or after `since`, one row per docket mention.
.sc_order_entries <- function(site_dir, since) {
  man <- tryCatch(fromJSON(file.path(site_dir, "orders", "orders.json"), simplifyVector = FALSE),
                  error = function(e) list())
  keep <- Filter(function(o) !is.null(o$date) && o$date >= format(since), man)
  rows <- lapply(names(keep), function(id) {
    p <- file.path(site_dir, "orders", "data", paste0(id, ".json"))
    if (!file.exists(p)) return(NULL)
    e <- tryCatch(fromJSON(p, simplifyVector = TRUE), error = function(err) NULL)
    if (is.null(e) || !length(e) || !nrow(as.data.frame(e))) return(NULL)
    e <- as.data.frame(e, stringsAsFactors = FALSE)
    data.frame(dkt = e$dkt, section = e$section,
               text = if ("text" %in% names(e)) e$text else NA_character_,
               date = keep[[id]]$date, kind = keep[[id]]$kind %||% NA_character_,
               id = id, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) out <- data.frame(dkt = character(), section = character(), text = character(),
                                      date = character(), kind = character(), id = character())
  out[order(out$date, out$id), , drop = FALSE]
}

.sc_strip <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(NA_character_)
  x <- gsub("<br\\s*/?>", " · ", x)
  x <- trimws(gsub("<[^>]+>", "", x))
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  if (!nzchar(x) || x %in% c("—", "-")) NA_character_ else x
}

# Case details by docket from the conferences run's distributions, if passed.
.sc_meta_from_dist <- function(dist) {
  if (is.null(dist) || !nrow(dist)) return(list())
  d <- dist[!duplicated(dist$dkt), , drop = FALSE]
  court <- if ("lower" %in% names(d))
    sub("^United States Court of Appeals for the (.+?Circuit)$", "\\1", d$lower) else rep(NA_character_, nrow(d))
  counsel <- if ("parties" %in% names(d) && exists("petitioner_counsel_html"))
    vapply(d$parties, function(p) tryCatch(.sc_strip(petitioner_counsel_html(p)),
                                           error = function(e) NA_character_), character(1))
    else rep(NA_character_, nrow(d))
  cap <- if (exists("strip_caption_roles")) strip_caption_roles(d$caption) else d$caption
  setNames(lapply(seq_len(nrow(d)), function(i)
    list(caption = cap[i], court = court[i], counsel = counsel[i])), d$dkt)
}

#' Build the scorecard data: a list ready for toJSON.
build_scorecard <- function(site_dir, dist = NULL, as_of = Sys.Date()) {
  as_of <- as.Date(as_of)
  if (!exists("read_forecast_log")) source("R/forecast_log.R")
  ledger <- read_forecast_log(site_dir)
  ledger <- Filter(function(e) is.null(e$void), ledger)
  if (!length(ledger)) return(NULL)

  conf_of <- vapply(ledger, function(e) e$conf_date, character(1))
  pages <- sub("^conf_(\\d{4}-\\d{2}-\\d{2})\\.html$", "\\1",
               list.files(file.path(site_dir, "conferences"), pattern = "^conf_\\d{4}-\\d{2}-\\d{2}\\.html$"))
  all_dates <- sort(unique(c(conf_of, pages,
                             if (!is.null(dist) && nrow(dist)) format(unique(dist$conf_date)))))
  confs <- sort(unique(conf_of))

  # Prospective at-filing (pre-distribution) forecasts from cases/headline_shadow.json:
  # earliest `src == "base" & stage == "pre_dist"` entry per paid petition, never
  # backfilled. Held to the same parsed order lists as the conference ledger.
  hpath <- file.path(site_dir, "cases", "headline_shadow.json")
  hraw <- if (file.exists(hpath))
    tryCatch(fromJSON(hpath, simplifyVector = FALSE), error = function(e) list()) else list()
  hkeep <- Filter(function(e) {
    identical(e$src, "base") && identical(e$stage, "pre_dist") &&
      !is.null(e$dkt) && nzchar(e$dkt) && !is.null(e$as_of) && nzchar(e$as_of) &&
      is.numeric(e$head) && length(e$head) == 1L && !is.na(e$head) &&
      !is.na(suppressWarnings(as.Date(e$as_of))) && as.Date(e$as_of) <= as_of
  }, hraw)
  filing_entries <- list()
  if (length(hkeep)) {
    ho <- order(vapply(hkeep, function(e) e$as_of, character(1)),
                vapply(hkeep, function(e) e$dkt, character(1)))
    for (e in hkeep[ho]) {
      if (is.null(filing_entries[[e$dkt]])) filing_entries[[e$dkt]] <- e
    }
  }
  f_dates <- if (length(filing_entries))
    vapply(filing_entries, function(e) e$as_of, character(1)) else character()

  ent <- .sc_order_entries(site_dir, min(c(confs, f_dates)))
  ent <- ent[ent$date <= format(as_of), , drop = FALSE]   # as of the build date, never after
  by_dkt <- split(ent, ent$dkt)

  prior_sc <- tryCatch(fromJSON(file.path(site_dir, SCORECARD_DIR, SCORECARD_JSON), simplifyVector = FALSE),
                       error = function(e) list())
  prior <- prior_sc$cases %||% list()
  prior_meta <- setNames(prior, vapply(prior, function(x) paste0(x$dkt, "@", x$conf), character(1)))
  prior_by_dkt <- if (length(prior)) {
    pdk <- vapply(prior, function(x) x$dkt %||% "", character(1))
    setNames(prior[!duplicated(pdk)], pdk[!duplicated(pdk)])
  } else list()
  prior_filing <- prior_sc$filing %||% list()
  prior_filing_meta <- if (length(prior_filing))
    setNames(prior_filing, vapply(prior_filing, function(x) x$dkt %||% "", character(1))) else list()
  search <- tryCatch(fromJSON(file.path(site_dir, "cases", "search.json"), simplifyVector = FALSE),
                     error = function(e) list())
  subjects <- if (exists("load_subjects")) tryCatch(load_subjects(site_dir), error = function(e) character()) else character()
  dmeta <- .sc_meta_from_dist(dist)

  # Build petition-level at-filing rows first so conference rows can also show p_filing.
  filing_rows <- list()
  filing_map <- list()
  for (d in names(filing_entries)) {
    e <- filing_entries[[d]]
    sd <- e$as_of
    oe <- by_dkt[[d]]
    post <- if (is.null(oe)) NULL else oe[oe$date > sd, , drop = FALSE]
    if (!is.null(post) && any(post$section %in% c("habeas", "mandamus", "prohibition", "rehearing"))) next
    h <- if (is.null(post)) NULL else post[post$section %in% c("granted", "gvr", "denied"), , drop = FALSE]
    out <- if (!is.null(h) && nrow(h)) h$section[1] else "pending"
    odate <- if (!is.null(h) && nrow(h)) h$date[1] else NA_character_
    term <- suppressWarnings(2000L + as.integer(sub("-.*$", "", d)))
    if (is.na(term)) term <- .sc_term(sd)
    m <- dmeta[[d]] %||% prior_filing_meta[[d]] %||% prior_by_dkt[[d]] %||% list()
    cap <- m$caption %||% search[[d]] %||% d
    row <- list(
      dkt = d, caption = cap, term = as.integer(term),
      p = round(as.numeric(e$head), 5),
      scored_on = sd, age_b = e$age_b %||% NA_character_,
      model = e$dm %||% NA_character_,
      outcome = out, decided = odate,
      court = m$court %||% NA_character_, counsel = m$counsel %||% NA_character_,
      subject = if (length(subjects) && !is.na(subjects[d])) unname(subjects[d]) else NA_character_)
    filing_rows[[length(filing_rows) + 1L]] <- row
    filing_map[[d]] <- row
  }

  first_disp <- function(e, lo, hi) {
    if (is.null(e)) return(list(NA_character_, NA_character_))
    h <- e[e$date >= lo & e$date < hi & e$section %in% c("granted", "gvr", "denied"), , drop = FALSE]
    if (!nrow(h)) list(NA_character_, NA_character_) else list(h$section[1], h$date[1])
  }

  conf_rows <- list(); case_rows <- list()
  for (cd in confs) {
    nxt <- all_dates[all_dates > cd][1]
    if (is.na(nxt)) nxt <- "9999-12-31"
    win <- ent[ent$date >= cd & ent$date < nxt, , drop = FALSE]
    status <- if (as.Date(cd) > as_of) "upcoming"
              else if (any(win$kind %in% "list")) "decided" else "awaiting"
    keys <- names(ledger)[conf_of == cd]
    n_case <- 0L
    for (k in keys) {
      e <- ledger[[k]]; d <- e$docket; oe <- by_dkt[[d]]
      ow <- if (is.null(oe)) NULL else oe[oe$date >= cd & oe$date < nxt, , drop = FALSE]
      if (!is.null(ow) && any(ow$section %in% c("habeas", "mandamus", "prohibition", "rehearing"))) next
      out <- odate <- NA_character_
      if (status == "decided") {
        f <- first_disp(oe, cd, nxt); out <- if (is.na(f[[1]])) "carried" else f[[1]]; odate <- f[[2]]
      }
      ev <- if (status == "upcoming") list(NA_character_, NA_character_) else first_disp(oe, cd, "9999-12-31")
      ever <- if (status == "upcoming") NA_character_ else if (is.na(ev[[1]])) "pending" else ev[[1]]
      # The final forecast (forecast_log.R): the last one made before the
      # conference. Treated as absent if it was written inside a void window.
      fn <- e$final
      if (!is.null(fn) && !is.null(.flog_void_reason(fn))) fn <- NULL
      m <- dmeta[[d]] %||% prior_meta[[k]] %||% list()
      cap <- m$caption %||% search[[d]] %||% d
      fl <- filing_map[[d]]
      case_rows[[length(case_rows) + 1L]] <- list(
        conf = cd, dkt = d, caption = cap,
        p = e$p_grant_now, p_gvr = e$p_gvr_now %||% NA_real_, p_ever = e$p_grant_ever %||% NA_real_,
        p_filing = fl$p %||% NA_real_, filing_on = fl$scored_on %||% NA_character_,
        scored_on = e$scored_on, model = e$model_id %||% NA_character_,
        relists = e$n_relists %||% NA_integer_, superseded = !is.null(e$superseded),
        p_final = fn$p_grant_now %||% NA_real_, p_final_gvr = fn$p_gvr_now %||% NA_real_,
        p_final_ever = fn$p_grant_ever %||% NA_real_, final_on = fn$scored_on %||% NA_character_,
        final_at = fn$scored_at %||% NA_character_, final_model = fn$model_id %||% NA_character_,
        final_relists = fn$n_relists %||% NA_integer_,
        outcome = out, decided = odate, ever = ever, ever_date = ev[[2]],
        cvsg = !is.null(ow) && any(grepl("Solicitor General is invited", ow$text, fixed = TRUE)),
        court = m$court %||% NA_character_, counsel = m$counsel %||% NA_character_,
        subject = if (length(subjects) && !is.na(subjects[d])) unname(subjects[d]) else NA_character_)
      n_case <- n_case + 1L
    }
    ords <- unique(win[, c("id", "date", "kind")])
    conf_rows[[length(conf_rows) + 1L]] <- list(
      date = cd, term = .sc_term(cd), status = status, n = n_case,
      orders = lapply(seq_len(nrow(ords)), function(i) as.list(ords[i, ])),
      superseded = sum(vapply(ledger[keys], function(e) !is.null(e$superseded), logical(1))))
  }
  terms <- vapply(conf_rows, function(c) c$term, integer(1))
  scored_terms <- terms[vapply(conf_rows, function(c) c$status == "decided", logical(1))]
  list(generated = format(Sys.time(), "%Y-%m-%dT%H:%MZ", tz = "UTC"),
       term = paste0("OT", max(if (length(scored_terms)) scored_terms else terms)),
       term_year = max(if (length(scored_terms)) scored_terms else terms),
       reference = scorecard_reference(),
       reference_filing = scorecard_filing_reference(),
       conferences = conf_rows, cases = case_rows, filing = filing_rows)
}

#' Write scorecard/scorecard.json and the page. Never fatal to the caller's run.
write_scorecard <- function(site_dir, dist = NULL, as_of = Sys.Date()) {
  sc <- build_scorecard(site_dir, dist, as_of)
  if (is.null(sc)) return(invisible(list(conferences = 0L, cases = 0L)))
  dir.create(file.path(site_dir, SCORECARD_DIR), recursive = TRUE, showWarnings = FALSE)
  write_json(sc, file.path(site_dir, SCORECARD_DIR, SCORECARD_JSON),
             auto_unbox = TRUE, na = "null", null = "null", digits = NA)
  render_scorecard_page(site_dir)
  dec <- Filter(function(c) c$status == "decided", sc$conferences)
  invisible(list(conferences = length(sc$conferences), decided = length(dec),
                 cases = length(sc$cases), term = sc$term))
}

render_scorecard_page <- function(site_dir) {
  out_dir <- file.path(site_dir, SCORECARD_DIR)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(SCORECARD_JS), file.path(out_dir, "scorecard.js"), useBytes = TRUE)
  # Cache-bust the script on content: Pages caches it for ten minutes, and a page
  # shell newer than its script would draw against a stale data shape.
  v <- substr(digest::digest(SCORECARD_JS, algo = "md5"), 1, 8)
  crumb <- list(href = "/methods.html", label = "Model")
  html <- paste0(
    "<!DOCTYPE html>\n<html lang=\"en\">\n",
    page_head("Forecast Scorecard — Supreme Court Report",
              site_breadcrumb_jsonld("Scorecard", crumb),
              extra_css = fill_palette(SCORECARD_CSS),
              description = paste("The site's cert-grant forecasts, written down before each conference,",
                                  "held to the orders that followed."),
              path = "/scorecard/"),
    "\n<body>", site_masthead(active = "/methods.html"),
    "<main id='main' class='sc'>", site_breadcrumb("Scorecard", crumb),
    SCORECARD_BODY,
    "<script src='/scorecard/scorecard.js?v=", v, "' defer></script>",
    "</body>\n</html>\n")
  writeLines(enc2utf8(smarten_html(html)), file.path(out_dir, "index.html"), useBytes = TRUE)
  invisible(file.path(out_dir, "index.html"))
}

# ---- the page ------------------------------------------------------------------
# Scoped under .sc: INDEX_CSS styles bare body/h1 for the index pages, and this
# page's own measure (60rem, the masthead's) is wider than their 40rem column.
# Colours are @token@ placeholders filled from palette.R; the outcome hues and
# verdict colours are PALETTE_SCORECARD there, with the reasons.
SCORECARD_CSS <- "
:root{--grid:@sc-grid@;--stripe:@stripe@;--o-granted:@sc-granted@;--o-gvr:@sc-gvr@;
  --o-carried:@sc-carried@;--o-denied:@sc-denied@;--good:@sc-good@;--warn:@sc-warn@;--bad:@accent@;
  --display:'Fraunces',Georgia,serif;--body:'Newsreader',Georgia,serif;
  --ui:system-ui,-apple-system,'Segoe UI',Roboto,sans-serif}
.sc [hidden]{display:none!important}
.sc .bcrumb{margin:0 0 1.2rem}
.sc{max-width:60rem;margin:0 auto;padding:1.5rem 16px 4rem;font-size:17px;line-height:1.55;font-feature-settings:normal}
.sc .prose{max-width:44rem}
.sc a{color:var(--accent);text-underline-offset:2px}
.sc .kicker{margin:0 0 .8rem}
.sc h1{font-size:clamp(2rem,5vw,2.8rem);line-height:1.08;margin:0 0 .75rem}
.sc h2{font-family:var(--display);font-weight:600;font-size:1.35rem;line-height:1.2;margin:0 0 .35rem;text-wrap:balance}
.sc .lede{font-size:1.15rem;color:var(--ink-soft);margin:0 0 .5rem}
.sc .asof{font-family:var(--ui);font-size:.8rem;color:var(--faint);margin:0}
.sc header{padding-bottom:1.5rem;border-bottom:1px solid var(--rule)}
.sc section{padding-top:2.25rem}
.sc .dek{color:var(--ink-soft);margin:0 0 1rem;max-width:44rem;font-style:normal;font-size:1rem}
.sc .num{font-variant-numeric:tabular-nums}
.sc .tiles{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:1px;background:var(--rule);border:1px solid var(--rule);margin-top:1.75rem}
@media (max-width:760px){.sc .tiles{grid-template-columns:repeat(2,minmax(0,1fr))}}
@media (max-width:440px){.sc .tiles{grid-template-columns:minmax(0,1fr)}}
.sc .tile{background:var(--panel);padding:1rem 1.1rem 1.1rem;min-width:0;display:grid;align-content:start;gap:.2rem}
.sc .tile .k{font-family:var(--ui);font-size:.72rem;letter-spacing:.06em;text-transform:uppercase;color:var(--faint)}
.sc .tile .v{font-family:var(--display);font-weight:500;font-size:1.9rem;line-height:1.1;font-variant-numeric:tabular-nums}
.sc .tile .v small{font-family:var(--ui);font-size:.85rem;font-weight:400;color:var(--faint)}
.sc .tile .s{font-family:var(--ui);font-size:.8rem;color:var(--ink-soft);line-height:1.4}
.sc .verdict{display:inline-flex;align-items:center;gap:.4rem;font-family:var(--ui);font-size:.78rem;font-weight:600;margin-top:.1rem}
.sc .verdict i{font-style:normal;display:inline-grid;place-items:center;width:1.05rem;height:1.05rem;border-radius:50%;font-size:.7rem;line-height:1;border:1.5px solid currentColor}
.sc .verdict.good{color:var(--good)} .sc .verdict.mixed{color:var(--warn)} .sc .verdict.bad{color:var(--bad)}
.sc .scale{display:block;width:100%;height:auto;margin:.35rem 0 .1rem;overflow:visible}
.sc .scale text{font-size:9.5px;fill:var(--faint)}
.sc .controls{display:flex;flex-wrap:wrap;gap:.4rem;margin:0 0 .9rem}
.sc .controls.basis{margin:.9rem 0 0;align-items:center}
.sc .controls.basis span{font-family:var(--ui);font-size:.78rem;color:var(--faint);margin-right:.2rem}
.sc .controls button{font-family:var(--ui);font-size:.82rem;padding:.4rem .8rem;border:1px solid var(--rule);background:var(--panel);color:var(--ink-soft);border-radius:999px;cursor:pointer}
.sc .controls button:hover{border-color:var(--faint);color:var(--ink)}
.sc .controls button[aria-pressed=true]{background:var(--ink);color:var(--paper);border-color:var(--ink)}
.sc button:focus-visible,.sc a:focus-visible,.sc .dot:focus-visible{outline:2px solid var(--accent);outline-offset:2px}
.sc .legend{display:flex;flex-wrap:wrap;gap:.35rem 1.1rem;font-family:var(--ui);font-size:.78rem;color:var(--ink-soft);margin:0 0 .5rem}
.sc .legend span{display:inline-flex;align-items:center;gap:.4rem}
.sc .legend i{width:.65rem;height:.65rem;border-radius:50%;display:inline-block}
.sc .chart{position:relative}
.sc .scroll{overflow-x:auto}
.sc svg{display:block;width:100%;height:auto;font-family:var(--ui);overflow:visible}
.sc svg text{fill:var(--faint);font-size:11px}
.sc svg .ink{fill:var(--ink)} .sc svg .soft{fill:var(--ink-soft)}
.sc svg .gridline{stroke:var(--grid);stroke-width:1} .sc svg .axis{stroke:var(--rule);stroke-width:1}
.sc .dot{cursor:pointer;stroke:var(--paper);stroke-width:1.5}
.sc .dot.granted{fill:var(--o-granted)} .sc .dot.gvr{fill:var(--o-gvr)} .sc .dot.carried,.sc .dot.pending{fill:var(--o-carried)}
.sc .dot.denied{fill:var(--o-denied)}
.sc .dot:hover,.sc .dot.on{stroke:var(--ink);stroke-width:2}
.sc .cvsg{fill:none;stroke:var(--ink);stroke-width:1}
.sc .lead{stroke:var(--faint);stroke-width:.75}
.sc .tip{position:absolute;z-index:5;pointer-events:none;max-width:20rem;background:var(--panel);color:var(--ink);border:1px solid var(--rule);box-shadow:0 4px 16px rgb(0 0 0 / .12);padding:.6rem .75rem;font-family:var(--ui);font-size:.78rem;line-height:1.45}
.sc .tip b{font-family:var(--body);font-size:.95rem;font-weight:600;display:block;line-height:1.25;margin-bottom:.25rem}
.sc .tip .row{display:flex;justify-content:space-between;gap:1rem} .sc .tip .row span:first-child{color:var(--faint)}
.sc .card{margin-top:.75rem;border:1px solid var(--rule);background:var(--panel);padding:.85rem 1rem;font-family:var(--ui);font-size:.85rem;display:grid;gap:.35rem}
.sc .card h3{font-family:var(--body);font-weight:600;font-size:1.05rem;margin:0;line-height:1.3}
.sc .card dl{display:grid;grid-template-columns:max-content 1fr;gap:.2rem 1rem;margin:0}
.sc .card dt{color:var(--faint)} .sc .card dd{margin:0;min-width:0;overflow-wrap:anywhere}
.sc .note{font-family:var(--ui);font-size:.78rem;color:var(--faint);margin:.5rem 0 0}
.sc .twocol{display:grid;grid-template-columns:repeat(auto-fit,minmax(20rem,1fr));gap:2rem 2.5rem}
.sc .twocol>div{min-width:0}
.sc .ranks{list-style:none;margin:0;padding:0;display:grid;gap:.55rem}
.sc .ranks li{display:grid;grid-template-columns:1fr auto;gap:.2rem 1rem;align-items:baseline;font-family:var(--ui);font-size:.85rem}
.sc .ranks .case{font-family:var(--body);font-size:1rem;min-width:0}
.sc .ranks .meta{grid-column:1/-1;color:var(--faint);font-size:.76rem}
.sc .ranks .bar{grid-column:1/-1;height:6px;background:var(--grid);border-radius:3px;position:relative}
.sc .ranks .bar i{position:absolute;top:-3px;width:4px;height:12px;border-radius:2px;background:var(--o-granted)}
.sc table{border-collapse:collapse;width:100%;font-family:var(--ui);font-size:.8rem;font-variant-numeric:tabular-nums;min-width:760px}
.sc th,.sc td{text-align:right;padding:.5rem .55rem;border-bottom:1px solid var(--rule);white-space:nowrap}
.sc th:first-child,.sc td:first-child{text-align:left}
.sc th{font-weight:600;font-size:.7rem;letter-spacing:.04em;text-transform:uppercase;color:var(--faint);vertical-align:bottom;white-space:normal}
.sc tbody tr:nth-child(even){background:var(--stripe)}
.sc tfoot td{font-weight:600;border-top:1px solid var(--ink-soft)}
.sc td .sub{display:block;color:var(--faint);font-size:.72rem;font-weight:400}
.sc .pill{display:inline-block;font-size:.68rem;letter-spacing:.04em;text-transform:uppercase;padding:.1rem .45rem;border-radius:999px;border:1px solid var(--ink-soft);color:var(--ink)}
.sc .deck{display:grid;grid-template-columns:repeat(auto-fit,minmax(18rem,1fr));gap:1.5rem}
.sc .deck>div{min-width:0}
.sc .deck h3{font-family:var(--display);font-weight:500;font-size:1.1rem;margin:0 0 .2rem}
.sc .deck ol{margin:.5rem 0 0;padding-left:1.3rem;font-size:.95rem}
.sc .deck li{margin-bottom:.3rem} .sc .deck li span{font-family:var(--ui);font-size:.8rem;color:var(--faint)}
.sc .method{font-size:.95rem;color:var(--ink-soft)}
.sc .method h3{font-family:var(--display);font-weight:500;font-size:1.05rem;color:var(--ink);margin:1.25rem 0 .3rem}
.sc .method p{margin:0 0 .7rem}
.sc .foot{margin-top:2.5rem;padding-top:1rem;border-top:1px solid var(--rule);font-family:var(--ui);font-size:.78rem;color:var(--faint)}
"

# Opened by render_scorecard_page(), which puts the breadcrumb inside <main>
# as the argument and Term pages do.
SCORECARD_BODY <- "
  <header>
    <p class='kicker'>The forecast model</p>
    <h1>Forecast Scorecard</h1>
    <p class='lede prose'>Weeks before each conference, this site writes down a forecast for every paid petition on the list and never changes it. This page holds those forecasts to the orders that follow.</p>
    <p class='asof' id='asof'>Loading the scorecard…</p>
    <div class='controls basis' id='basispick' role='group' aria-label='Choose which forecast to score' hidden></div>
  </header>
  <div class='tiles' id='tiles'></div>
  <section>
    <h2>Forecast and outcome, petition by petition</h2>
    <p class='dek' id='dots-dek'>Each dot is a paid petition at its logged forecast, on a log scale. Rows are what the Court did. Hover or tap a dot for the case.</p>
    <div class='controls' id='modepick' role='group' aria-label='Choose a forecast'>
      <button type='button' id='m-here' data-m='here' aria-pressed='true'>Granted at this conference</button>
      <button type='button' id='m-ever' data-m='ever' aria-pressed='false'>Granted ever</button>
    </div>
    <div class='controls' id='confpick' role='group' aria-label='Choose a conference'></div>
    <div class='legend' id='legend'></div>
    <div class='chart'>
      <div class='scroll'><svg id='dots' role='img' aria-label='Forecast against outcome for each petition'></svg></div>
      <div class='tip' id='tip' hidden></div>
    </div>
    <div class='card' id='card' hidden></div>
    <p class='note' id='dotsnote'></p>
  </section>
  <section class='twocol'>
    <div>
      <h2>Where the grants ranked</h2>
      <p class='dek' id='ranks-dek'>Each grant's place among the petitions logged for its conference. A tick at the left edge means the model ranked it first.</p>
      <ul class='ranks' id='ranks'></ul>
    </div>
    <div>
      <h2>Grants found, reading down the list</h2>
      <p class='dek'>Sort every logged petition by its forecast and read down. The line is the share of grants found by each point; the diagonal is a list in random order.</p>
      <div class='chart'><svg id='gains' role='img' aria-label='Cumulative share of grants by share of petitions'></svg><div class='tip' id='tip2' hidden></div></div>
      <p class='note' id='gainsnote'></p>
    </div>
  </section>
  <section>
    <h2>Calibration</h2>
    <p class='dek'>Petitions grouped by forecast. The open diamond is the average forecast in the group; the dot is the share actually granted, with a 95% interval. A well-calibrated model puts the dot on the diamond. Groups with few petitions have wide intervals.</p>
    <div class='chart'><div class='scroll'><svg id='calib' role='img' aria-label='Average forecast against observed grant rate by forecast group'></svg></div><div class='tip' id='tip3' hidden></div></div>
    <p class='note' id='calibnote'></p>
  </section>
  <section>
    <h2 id='ledger-h2'>Conference by conference</h2>
    <p class='dek' id='ledger-dek'>Expected grants is the sum of the logged forecasts. Scores use paid petitions only; IFP petitions carry no forecast. Granted ever counts grants at this or any later conference.</p>
    <div class='scroll'><table id='ledger'></table></div>
  </section>
  <section>
    <h2 id='deck-h2'>On deck</h2>
    <p class='dek' id='deck-dek'>Conferences not yet held, with the forecasts already in the ledger. These are the numbers they will be scored on.</p>
    <div class='deck' id='deck'></div>
  </section>
  <section class='prose method'>
    <h2>How this page is scored</h2>
    <h3>The forecasts</h3>
    <p>Each paid petition gets two forecasts at each conference: the chance it is granted at that conference, and the chance it is ever granted. The scores here use the first. The second can be shown on the dot plot and is totalled in the table. Only paid petitions are scored.</p>
    <h3>At filing</h3>
    <p>The <b>At filing</b> view scores the petition-stage baseline model from the earliest forecast logged for each paid petition before it was ever distributed for a conference (from the site's append-only pre-distribution log, never backfilled). Unlike the conference views, each petition counts once and is held to its eventual disposition (granted, GVR'd or denied). Because petitions logged before distribution take months to resolve, the resolved set is right-censored early in a Term and updates as the remaining pending petitions are decided.</p>
    <h3>Written down in advance</h3>
    <p>The forecasts come from the site's forecast ledger. The nightly run adds a petition the first time it appears on an upcoming conference's list and never edits the entry afterwards, and nothing is logged for a conference that has already happened. These are the numbers the site committed to, often weeks ahead. Each entry also carries a <b>final forecast</b>: re-scored every night while its conference is ahead and frozen at noon UTC on conference day, before the Justices meet, so it is the last forecast the site made with everything it knew. The switch at the top of the page scores either one, or the pre-distribution at-filing log. Both can differ from the conference pages, which re-score past conferences with the current model and the case as it stands now. An entry written by code later found to be broken is re-scored if its conference is still ahead, and left out if it is not; the ledger keeps the original numbers either way. One exception is kept rather than left out: from September 11 to October 20, 2026 the ledger scored petitions without the Rule 10 cues and word counts the published pages used, so those forecasts (the October 9 and 16 conferences) are scored here as what the ledger recorded, which can differ from what the pages showed.</p>
    <h3>The outcome</h3>
    <p>Read from the orders released between the conference and the next one. <b>Granted</b> and <b>GVR'd</b> are as ordered. <b>Carried over</b> means the order lists named no disposition: relisted, held, rescheduled, a call for the Solicitor General's views, or only the IFP motion decided. Carried over and GVR'd both count as not granted at this conference. The granted-ever view uses everything ordered since the conference. Habeas, mandamus, prohibition and rehearing entries are left out.</p>
    <h3>The yardstick</h3>
    <p>The backtest figures are the model's rolling-origin results, each Term scored by a model trained on earlier Terms only. <span id='refnote'></span> See <a href='/methods.html'>the methods note</a>. A Term's live record will be noisy for months: the Court grants a few dozen petitions a Term, and AUC and calibration from a handful of grants carry wide intervals.</p>
  </section>
  <p class='foot'>Forecasts from the site's forecast ledger (<a href='/cases/forecasts.json'>cases/forecasts.json</a>) and pre-distribution log (<a href='/cases/headline_shadow.json'>cases/headline_shadow.json</a>); outcomes from the Court's order lists as parsed for <a href='/orders/'>the order list pages</a>. The data behind this page: <a href='scorecard.json'>scorecard.json</a>.</p>
</main>
"

SCORECARD_JS <- r"---(// scorecard/scorecard.js -- written by R/scorecard.R; edit it there. Draws the
// Forecast Scorecard from scorecard.json in the browser. Everything is computed
// here from the per-petition rows, so the JSON stays a plain ledger-plus-outcome
// file that any reader can audit.
(function () {
"use strict";
function init(DATA) {
const REF = DATA.reference;
// Which forecast to score: the FIRST one logged (default), the FINAL one made
// the morning of the conference (#final), or the AT-FILING baseline forecast
// logged before distribution (#filing). Switching reloads cleanly.
const HAS_FINAL = DATA.cases.some(x => x.p_final != null && x.outcome);
const HAS_FILING = Array.isArray(DATA.filing) && DATA.filing.length > 0 && DATA.reference_filing != null;
const BASIS = HAS_FILING && location.hash === "#filing" ? "filing"
            : HAS_FINAL && location.hash === "#final" ? "final" : "first";
if (BASIS === "final") {
  DATA = Object.assign({}, DATA, { cases: DATA.cases.filter(x => x.p_final != null).map(x => Object.assign({}, x, {
    p: x.p_final, p_gvr: x.p_final_gvr, p_ever: x.p_final_ever, scored_on: x.final_on,
    model: x.final_model, relists: x.final_relists ?? x.relists })) });
}
if (HAS_FINAL || HAS_FILING) {
  const bp = document.getElementById("basispick");
  bp.hidden = false;
  const opts = [["first", "First forecast"]];
  if (HAS_FINAL) opts.push(["final", "Final forecast"]);
  if (HAS_FILING) opts.push(["filing", "At filing"]);
  bp.innerHTML = `<span>Score the</span>` + opts.map(([k, l]) =>
    `<button type="button" data-b="${k}" aria-pressed="${k === BASIS}">${l}</button>`).join("");
  bp.addEventListener("click", e => { const b = e.target.dataset?.b; if (b && b !== BASIS) { location.hash = b; location.reload(); } });
}
const OUT = {
  granted: { label: "Granted", row: "Granted" },
  gvr:     { label: "GVR'd", row: "GVR'd" },
  carried: { label: "Carried over", row: "Carried over" },
  pending: { label: "Still pending", row: "Still pending" },
  denied:  { label: "Denied", row: "Denied" }
};
const ORDER = ["granted", "gvr", "carried", "denied"];
const ORDER_EVER = ["granted", "gvr", "pending", "denied"];
let mode = "here";
const val = x => mode === "here" ? x.p : x.p_ever;
const res = x => mode === "here" ? x.outcome : (x.outcome ? x.ever : null);
const daysAhead = x => Math.round((Date.parse(x.conf) - Date.parse(x.scored_on)) / 864e5);
const $ = id => document.getElementById(id);
const esc = s => String(s ?? "").replace(/[&<>"]/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c]));
// The ledger stores five decimals, so a forecast under 0.0005% is logged as 0.
const pct = (p, d) => p == null ? "—" : p < 0.00001 ? "<0.001%" : (p < 0.001 ? (p * 100).toFixed(3) : p < 0.01 ? (p * 100).toFixed(2) : (p * 100).toFixed(d ?? 1)) + "%";
const MONTHS = ["Jan.", "Feb.", "March", "April", "May", "June", "July", "Aug.", "Sept.", "Oct.", "Nov.", "Dec."];
const fdate = s => { const [y, m, d] = s.split("-").map(Number); return `${MONTHS[m - 1]} ${d}`; };
const fdateY = s => fdate(s) + ", " + s.slice(0, 4);
const caseUrl = d => `/cases/${d}.html`;

// "Todd Blanche, Attorney General v. Izuchukwu Ozurumba" -> "Blanche v. Ozurumba"
const ORG = /\b(Inc|LLC|L\.L\.C|Corp|Corporation|Company|Co|County|State|States|United|Department|Board|City|Alliance|Service|Bank|Court|Commission|University|Association|Church|Tribe|Tribes|Nation|Ltd|N\.A|Institute|Center|Agency|Office|Republic|Exchange|Parish|School|District|Committee|Authority|Union|Trust|Fund|Partners|Group|Holdings|Services|Systems|Technologies|Pharmaceuticals|Energy|Missionaries|Society|Foundation|Council|Village|Town|Township)\b/;
function party(x) {
  x = x.replace(/,.*$/, "").replace(/\bet al\.?/, "").trim();
  if (/^In re /i.test(x)) return x;
  const w = x.split(/\s+/).filter(t => !/^(Jr|Sr|II|III|IV)\.?$/.test(t));
  if (w.length <= 4 && !ORG.test(x)) return w[w.length - 1];
  return x.length > 34 ? x.slice(0, 32).trim() + "…" : x;
}
const short = c => { const s = c.split(" v. "); return s.length < 2 ? party(c) : party(s[0]) + " v. " + party(s.slice(1).join(" v. ")); };

// ---------- shared math + UI primitives ----------
function metrics(rows) {
  const n = rows.length, y = rows.map(r => r.outcome === "granted" ? 1 : 0), p = rows.map(r => r.p);
  const ev = y.reduce((a, b) => a + b, 0), expd = p.reduce((a, b) => a + b, 0);
  const brier = n ? rows.reduce((s, r, i) => s + (p[i] - y[i]) ** 2, 0) / n : NaN;
  const base = n ? ev / n : NaN;
  const skill = base > 0 && base < 1 ? 1 - brier / (base * (1 - base)) : NaN;
  const ll = n ? -rows.reduce((s, r, i) => { const q = Math.min(Math.max(p[i], 1e-6), 1 - 1e-6); return s + (y[i] ? Math.log(q) : Math.log(1 - q)); }, 0) / n : NaN;
  let auc = NaN;
  if (ev > 0 && ev < n) {
    const idx = p.map((v, i) => [v, y[i]]).sort((a, b) => a[0] - b[0]);
    let r = 1, sumPos = 0;
    for (let i = 0; i < idx.length;) {
      let j = i; while (j + 1 < idx.length && idx[j + 1][0] === idx[i][0]) j++;
      const avg = (r + r + (j - i)) / 2;
      for (let k = i; k <= j; k++) if (idx[k][1]) sumPos += avg;
      r += j - i + 1; i = j + 1;
    }
    auc = (sumPos - ev * (ev + 1) / 2) / (ev * (n - ev));
  }
  return { n, ev, expd, brier, skill, ll, auc, base };
}
function wilson(k, n) {
  if (!n) return [0, 0];
  const z = 1.96, ph = k / n, d = 1 + z * z / n, c = ph + z * z / (2 * n), m = z * Math.sqrt(ph * (1 - ph) / n + z * z / (4 * n * n));
  return [Math.max(0, (c - m) / d), Math.min(1, (c + m) / d)];
}
function boot(rows, B) {
  let seed = 7; const rnd = () => (seed = (seed * 1664525 + 1013904223) >>> 0) / 4294967296;
  const a = [], k = [];
  for (let b = 0; b < B; b++) {
    const r = rows.map(() => rows[Math.floor(rnd() * rows.length)]);
    const m = metrics(r);
    if (!isNaN(m.auc)) a.push(m.auc);
    if (!isNaN(m.skill)) k.push(m.skill);
  }
  const q = (v, p) => { if (!v.length) return NaN; v.sort((x, y) => x - y); return v[Math.min(v.length - 1, Math.floor(p * v.length))]; };
  return { auc: [q(a, .025), q(a, .975)], skill: [q(k, .025), q(k, .975)] };
}
function scale(lo, hi, marks, live, ci, ref) {
  const W = 220, x = v => 6 + (Math.min(Math.max(v, lo), hi) - lo) / (hi - lo) * (W - 12);
  let g = `<line x1="${x(lo)}" x2="${x(hi)}" y1="12" y2="12" stroke="var(--grid)" stroke-width="6" stroke-linecap="round"/>`;
  for (const [v, l] of marks) g += `<line x1="${x(v)}" x2="${x(v)}" y1="7" y2="17" stroke="var(--faint)" stroke-width="1"/><text x="${x(v)}" y="30" text-anchor="${v === lo ? "start" : v === hi ? "end" : "middle"}">${l}</text>`;
  if (ci && !isNaN(ci[0]) && !isNaN(ci[1])) g += `<line x1="${x(ci[0])}" x2="${x(ci[1])}" y1="12" y2="12" stroke="var(--ink-soft)" stroke-width="2" opacity=".55"/>`;
  g += `<path d="M${x(ref) - 4.5},12 l4.5,-4.5 l4.5,4.5 l-4.5,4.5z" fill="var(--panel)" stroke="var(--ink)" stroke-width="1.3"/>`;
  if (!isNaN(live)) g += `<circle cx="${x(live)}" cy="12" r="4.5" fill="var(--ink)" stroke="var(--panel)" stroke-width="1.5"/>`;
  return `<svg class="scale" viewBox="0 0 ${W} 34" role="img" aria-label="scale">${g}</svg>`;
}
const VERDICT_ICON = { good: "✓", mixed: "!", bad: "✕" };
const verdict = (cls, text) => `<span class="verdict ${cls}"><i aria-hidden="true">${VERDICT_ICON[cls]}</i>${text}</span>`;
function aucVerdict(v, ci, ref) {
  if (isNaN(v)) return ["mixed", "Not enough grants yet"];
  const band = v >= .9 ? "Excellent" : v >= .8 ? "Good" : v >= .7 ? "Fair" : v >= .6 ? "Weak" : "No better than chance";
  const cls = v >= .8 ? "good" : v >= .7 ? "mixed" : "bad";
  const vs = ci[0] <= ref.auc && ref.auc <= ci[1] ? "in line with the backtest" : v < ref.auc ? "below the backtest" : "above the backtest";
  return [cls, `${band}, ${vs}`];
}
function skillVerdict(v, ci, ref) {
  if (isNaN(v)) return ["mixed", "Not enough grants yet"];
  if (v <= 0) return ["bad", "No better than the base rate"];
  const vs = ci[0] <= ref.brier_skill && ref.brier_skill <= ci[1] ? "in line with the backtest" : v < ref.brier_skill ? "below the backtest" : "above the backtest";
  return ci[0] > 0 ? ["good", `Better than the base rate, ${vs}`]
                   : ["mixed", `Ahead of the base rate, not yet clearly; ${vs}`];
}
const r2 = v => isNaN(v) ? "—" : v.toFixed(2).replace("-", "−");
function placeTip(tip, wrap, evt) {
  const b = wrap.getBoundingClientRect();
  let x = evt.clientX - b.left + 14, y = evt.clientY - b.top + 14;
  tip.hidden = false;
  const w = tip.offsetWidth, h = tip.offsetHeight;
  if (x + w > b.width) x = Math.max(0, evt.clientX - b.left - w - 14);
  if (y + h > b.height + 40) y = Math.max(0, evt.clientY - b.top - h - 14);
  tip.style.left = x + "px"; tip.style.top = y + "px";
}
function hash(s) { let h = 2166136261; for (const c of s) { h ^= c.charCodeAt(0); h = Math.imul(h, 16777619); } return ((h >>> 0) % 10000) / 10000; }

// ---------- AT-FILING (pre-distribution baseline) mode ----------
if (BASIS === "filing") {
  const FREF = DATA.reference_filing;
  const ROWS = DATA.filing.filter(x => x.p != null);
  const RESOLVED = ROWS.filter(x => x.outcome && x.outcome !== "pending");
  const PENDING = ROWS.filter(x => !x.outcome || x.outcome === "pending");
  // Latest conference forecast per docket, for context in tooltips/cards.
  const latestConf = {};
  for (const c of DATA.cases) {
    if (!latestConf[c.dkt] || c.conf > latestConf[c.dkt].conf) latestConf[c.dkt] = c;
  }
  const ranked = [...RESOLVED].sort((a, b) => b.p - a.p);
  ranked.forEach((x, i) => { x.rank = i + 1; x.of = ranked.length; });
  const leadDays = x => x.decided && x.scored_on ? Math.round((Date.parse(x.decided) - Date.parse(x.scored_on)) / 864e5) : null;
  const firstLogged = ROWS.map(x => x.scored_on).filter(Boolean).sort()[0];
  const lastDecided = RESOLVED.map(x => x.decided).filter(Boolean).sort().pop();
  const M = metrics(RESOLVED);
  const CI = boot(RESOLVED, 600);
  const grants = RESOLVED.filter(x => x.outcome === "granted");
  const pctiles = grants.map(x => x.rank / x.of).sort((a, b) => a - b);
  const medPct = pctiles.length ? pctiles[Math.floor((pctiles.length - 1) / 2)] : null;
  const leads = RESOLVED.map(leadDays).filter(d => d != null).sort((a, b) => a - b);
  const medLead = leads.length ? leads[Math.floor(leads.length / 2)] : "—";
  const topK = Math.max(1, Math.ceil(0.10 * ranked.length));
  const topSlice = ranked.slice(0, topK);
  const top10Hits = topSlice.filter(x => x.outcome === "granted").length;
  const top10Obs = topSlice.length ? top10Hits / topSlice.length : NaN;
  const top10Pred = topSlice.length ? topSlice.reduce((s, x) => s + x.p, 0) / topSlice.length : NaN;

  $("asof").textContent = `At filing (pre-distribution) · ${RESOLVED.length.toLocaleString()} paid petition${RESOLVED.length === 1 ? "" : "s"} resolved (${PENDING.length.toLocaleString()} still pending), logged since ${firstLogged ? fdateY(firstLogged) : "—"} · through the orders of ${lastDecided ? fdateY(lastDecided) : "—"} · data built ${DATA.generated.replace("T", " ").replace("Z", " UTC")}`;
  $("dots-dek").textContent = "Each dot is a paid petition at its pre-distribution (at-filing) forecast, on a log scale. Rows are the Court's eventual disposition. Hover or tap a dot for the case.";
  $("ranks-dek").textContent = `Each grant's place among all ${RESOLVED.length.toLocaleString()} resolved petitions logged before distribution. A tick at the left edge means the model ranked it first.`;
  $("ledger-h2").textContent = "Month by month";
  $("ledger-dek").textContent = "Grouped by the month the petition entered the pre-distribution log. Expected grants is the sum of the at-filing forecasts among resolved petitions.";
  $("deck-h2").textContent = "Still pending";
  $("deck-dek").textContent = "Highest-probability paid petitions logged before distribution and not yet decided. These are the numbers they will be scored on.";

  const [aCls, aTxt] = aucVerdict(M.auc, CI.auc, FREF), [sCls, sTxt] = skillVerdict(M.skill, CI.skill, FREF);
  const tiles = [
    { k: "Grants", v: `${grants.length}<small> of ${M.expd.toFixed(1)} expected</small>`,
      s: `Granted among ${M.n.toLocaleString()} resolved paid petitions logged before distribution (${PENDING.length.toLocaleString()} still pending).` },
    { k: "In the top tenth", v: `${top10Hits}<small> of ${grants.length} grants</small>`,
      s: `Top decile: ${isNaN(top10Obs) ? "—" : pct(top10Obs)} granted vs. ${isNaN(top10Pred) ? "—" : pct(top10Pred)} forecast (backtest: ${pct(FREF.top10_obs)} vs. ${pct(FREF.top10_pred)}).` },
    { k: "Median grant", v: medPct == null ? "—" : `top ${Math.max(1, Math.round(medPct * 100))}%`,
      s: "Where the typical grant ranked among resolved petitions logged before distribution." },
    { k: "AUC · ranking", v: isNaN(M.auc) ? "—" : M.auc.toFixed(3),
      x: verdict(aCls, aTxt) + scale(.5, 1, [[.5, "0.5 chance"], [.8, "0.8"], [1, "1.0 perfect"]], M.auc, CI.auc, FREF.auc),
      s: `How often a granted petition is ranked above one that wasn't. Live ● with its range (${r2(CI.auc[0])}–${r2(CI.auc[1])}); backtest ◇ ${FREF.auc.toFixed(3)}.` },
    { k: "Brier skill · accuracy", v: isNaN(M.skill) ? "—" : r2(M.skill),
      x: verdict(sCls, sTxt) + scale(-.2, .6, [[-.2, "−0.2"], [0, "0 base rate"], [.6, "0.6"]], M.skill, CI.skill, FREF.brier_skill),
      s: `How much closer the forecasts come than giving every petition the average chance. Above 0 is better; range ${r2(CI.skill[0])} to ${r2(CI.skill[1])}; backtest ◇ ${r2(FREF.brier_skill)}.` },
    { k: "Logged ahead", v: `${medLead}<small> days</small>`,
      s: "Median time from a petition's pre-distribution log entry to the Court's order." }
  ];
  $("tiles").innerHTML = tiles.map(t => `<div class="tile"><span class="k">${t.k}</span><span class="v">${t.v}</span>${t.x || ""}<span class="s">${t.s}</span></div>`).join("");

  // Dot plot
  $("modepick").hidden = true;
  let showPending = false;
  $("confpick").innerHTML = [["resolved", `Resolved (${RESOLVED.length})`], ["all", `Include still pending (${ROWS.length})`]]
    .map(([k, l]) => `<button type="button" data-k="${k}" aria-pressed="${k === "resolved"}">${l}</button>`).join("");
  $("legend").innerHTML = ["granted", "gvr", "pending", "denied"].map(k => `<span><i style="background:var(--o-${k === "pending" ? "carried" : k})"></i>${OUT[k].label}</span>`).join("");

  function fTipHTML(x) {
    const o = x.outcome && x.outcome !== "pending" ? OUT[x.outcome].label + (x.decided ? `, ${fdate(x.decided)}` : "") : "Still pending";
    const lc = latestConf[x.dkt];
    const rows = [
      ["At filing", x.rank ? `${pct(x.p)} · rank ${x.rank} of ${x.of}` : pct(x.p)],
      ["Logged", fdateY(x.scored_on) + (x.age_b ? ` (age ${x.age_b}d)` : "")],
      ["Outcome", o]
    ];
    const ld = leadDays(x);
    if (ld != null) rows.push(["Lead time", `${ld} days`]);
    if (lc) rows.push(["Latest conference", `${pct(lc.p_final ?? lc.p)} here · ${fdate(lc.conf)}`]);
    if (x.court) rows.push(["Below", x.court]);
    if (x.subject) rows.push(["Subject", x.subject]);
    return `<b>${esc(short(x.caption))}</b><div style="color:var(--faint);margin-bottom:.3rem">${esc(x.dkt)}</div>` +
      rows.map(r => `<div class="row"><span>${r[0]}</span><span>${esc(r[1])}</span></div>`).join("");
  }
  function fShowCard(i) {
    const x = ROWS[i], lc = latestConf[x.dkt], ld = leadDays(x);
    $("card").hidden = false;
    $("card").innerHTML = `<h3>${esc(x.caption)}</h3><dl>
      <dt>Docket</dt><dd><a href="${caseUrl(x.dkt)}" target="_blank" rel="noopener">${esc(x.dkt)}</a></dd>
      <dt>At filing</dt><dd>${pct(x.p)}${x.rank ? `, rank ${x.rank} of ${x.of} resolved` : ""}</dd>
      <dt>Logged</dt><dd>${fdateY(x.scored_on)}${x.age_b ? ` · docket age ${esc(x.age_b)} days` : ""}</dd>
      <dt>Outcome</dt><dd>${x.outcome && x.outcome !== "pending" ? OUT[x.outcome].label + (x.decided ? ` (${fdateY(x.decided)}, ${ld} days after logging)` : "") : "Still pending"}</dd>
      ${lc ? `<dt>Latest conference</dt><dd>${pct(lc.p_final ?? lc.p)} here · ${pct(lc.p_final_ever ?? lc.p_ever)} ever (${fdateY(lc.conf)})</dd>` : ""}
      ${x.court ? `<dt>Court below</dt><dd>${esc(x.court)}</dd>` : ""}
      ${x.subject ? `<dt>Subject</dt><dd>${esc(x.subject)}</dd>` : ""}
      ${x.counsel ? `<dt>Counsel</dt><dd>${esc(x.counsel)}</dd>` : ""}</dl>`;
  }

  let pinned = null;
  function drawFilingDots() {
    const rows = showPending ? ROWS : RESOLVED;
    const RO = showPending ? ["granted", "gvr", "pending", "denied"] : ["granted", "gvr", "denied"];
    const W = 900, L = 150, R = 24, T = 20;
    const nGr = rows.filter(r => (r.outcome || "pending") === "granted").length;
    const grHead = nGr ? nGr * 13 + 14 : 0;
    const rowH = { granted: Math.max(74, grHead + 44), gvr: 64, pending: 110, denied: 130 };
    const lo = 1e-4, hi = 1;
    const x = p => L + (Math.log10(Math.max(p, lo)) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo)) * (W - L - R);
    let y0 = T, g = "", labels = [];
    const ticks = [1e-3, 1e-2, 0.05, 0.1, 0.3, 0.5];
    const H = T + RO.reduce((a, k) => a + rowH[k], 0) + 34;
    for (const t of ticks) g += `<line class="gridline" x1="${x(t)}" x2="${x(t)}" y1="${T}" y2="${H - 30}"/><text x="${x(t)}" y="${H - 12}" text-anchor="middle">${pct(t, 0).replace(".00%", "%").replace(".0%", "%")}</text>`;
    g += `<text x="${x(lo)}" y="${H - 12}" text-anchor="middle">≤0.01%</text>`;
    for (const k of RO) {
      const h = rowH[k], mid = k === "granted" ? y0 + grHead + (h - grHead) / 2 : y0 + h / 2;
      const sc = rows.filter(r => (r.outcome || "pending") === k);
      g += `<line class="axis" x1="${L}" x2="${W - R}" y1="${y0 + h}" y2="${y0 + h}"/>`;
      g += `<text class="ink" x="0" y="${mid - 2}" font-size="13">${OUT[k].label}</text><text x="0" y="${mid + 14}">${sc.length} petition${sc.length === 1 ? "" : "s"}</text>`;
      const spread = k === "granted" ? 0.18 : k === "gvr" ? 0.25 : 0.8;
      const band = k === "granted" ? Math.max(18, h - grHead - 12) : h - 18;
      for (const r of sc) {
        const cy = mid + (hash(r.dkt + r.scored_on) - 0.5) * band * spread;
        const rad = k === "denied" || k === "pending" ? 3.6 : k === "granted" ? 6 : 4.8;
        const i = ROWS.indexOf(r);
        g += `<circle class="dot ${k}${pinned === i ? " on" : ""}" data-i="${i}" cx="${x(r.p).toFixed(1)}" cy="${cy.toFixed(1)}" r="${rad}" tabindex="0" role="button" aria-label="${esc(short(r.caption))}, ${pct(r.p)}, ${OUT[k].label}"/>`;
        if (k === "granted") labels.push({ x: x(r.p), y: cy, t: short(r.caption) });
      }
      y0 += h;
    }
    labels.sort((a, b) => b.x - a.x).forEach((l, j) => {
      const ly = T + 12 + j * 13;
      const anchor = l.x > W - 260 ? "end" : "start";
      const tx = anchor === "end" ? l.x - 4 : l.x + 4;
      g += `<line class="lead" x1="${l.x}" x2="${l.x}" y1="${ly + 3}" y2="${l.y - 6}"/><text class="soft" x="${tx}" y="${ly}" text-anchor="${anchor}" font-size="11">${esc(l.t)}</text>`;
    });
    const svg = $("dots"); svg.setAttribute("viewBox", `0 0 ${W} ${H}`); svg.style.minWidth = "640px"; svg.innerHTML = g;
    $("dotsnote").textContent = `${rows.length.toLocaleString()} paid petitions logged before distribution. Horizontal axis: petition-stage P(granted ever), log scale.`;
  }
  const dotsWrap = $("dots").parentElement.parentElement;
  $("dots").addEventListener("pointermove", e => {
    const i = e.target.dataset?.i;
    if (i == null) { $("tip").hidden = true; return; }
    $("tip").innerHTML = fTipHTML(ROWS[+i]); placeTip($("tip"), dotsWrap, e);
  });
  $("dots").addEventListener("pointerleave", () => $("tip").hidden = true);
  $("dots").addEventListener("click", e => { const i = e.target.dataset?.i; if (i != null) { pinned = +i; fShowCard(pinned); drawFilingDots(); } });
  $("dots").addEventListener("keydown", e => { const i = e.target.dataset?.i; if (i != null && (e.key === "Enter" || e.key === " ")) { e.preventDefault(); pinned = +i; fShowCard(pinned); drawFilingDots(); } });
  $("confpick").addEventListener("click", e => {
    const k = e.target.dataset?.k; if (!k) return;
    showPending = k === "all";
    document.querySelectorAll("#confpick button").forEach(b => b.setAttribute("aria-pressed", b.dataset.k === k));
    $("tip").hidden = true; drawFilingDots();
  });

  // Grant ranks
  $("ranks").innerHTML = grants.sort((a, b) => a.rank - b.rank).map(x => {
    const left = (x.rank - 1) / Math.max(1, x.of - 1) * 100;
    const lc = latestConf[x.dkt];
    return `<li><span class="case"><a href="${caseUrl(x.dkt)}" target="_blank" rel="noopener">${esc(short(x.caption))}</a></span>
      <span class="num">#${x.rank} of ${x.of}</span>
      <span class="bar"><i style="left:calc(${left}% - 2px)"></i></span>
      <span class="meta">${esc(x.dkt)} · at filing ${pct(x.p)} · top ${Math.max(1, Math.ceil(x.rank / x.of * 100))}% · logged ${fdate(x.scored_on)}${x.decided ? ` · granted ${fdate(x.decided)}` : ""}${lc ? ` · conf. ${pct(lc.p_final ?? lc.p)}` : ""}</span></li>`;
  }).join("") || `<li class="meta">No pre-distribution logged petitions granted yet.</li>`;

  // Gains curve
  (function drawFGains() {
    const rows = ranked, n = rows.length, ev = grants.length;
    const W = 420, H = 300, L = 44, R = 14, T = 12, B = 36;
    const x = v => L + v * (W - L - R), y = v => T + (1 - v) * (H - T - B);
    let g = "";
    for (const t of [0, .25, .5, .75, 1]) {
      g += `<line class="gridline" x1="${x(0)}" x2="${x(1)}" y1="${y(t)}" y2="${y(t)}"/><text x="${L - 6}" y="${y(t) + 4}" text-anchor="end">${t * 100}%</text>`;
      g += `<text x="${x(t)}" y="${H - B + 16}" text-anchor="middle">${t * 100}%</text>`;
    }
    g += `<text x="${x(.5)}" y="${H - 4}" text-anchor="middle">share of resolved petitions, highest at-filing forecast first</text>`;
    g += `<line x1="${x(0)}" y1="${y(0)}" x2="${x(1)}" y2="${y(1)}" stroke="var(--rule)" stroke-dasharray="4 4"/>`;
    if (n && ev) {
      let pts = [[0, 0]], c = 0;
      rows.forEach((r, i) => { if (r.outcome === "granted") { pts.push([i / n, c / ev]); c++; pts.push([(i + 1) / n, c / ev]); } });
      pts.push([1, 1]);
      g += `<path d="M${pts.map(p => `${x(p[0]).toFixed(1)},${y(p[1]).toFixed(1)}`).join("L")}" fill="none" stroke="var(--o-granted)" stroke-width="2" stroke-linejoin="round"/>`;
    }
    g += `<line x1="${x(.1)}" x2="${x(.1)}" y1="${y(0)}" y2="${y(1)}" stroke="var(--ref)" stroke-width="1" stroke-dasharray="2 3"/>`;
    g += `<line id="gx" x1="0" x2="0" y1="${y(0)}" y2="${y(1)}" stroke="var(--ink-soft)" stroke-width="1" visibility="hidden"/>`;
    g += `<rect id="ghit" x="${x(0)}" y="${y(1)}" width="${x(1) - x(0)}" height="${y(0) - y(1)}" fill="transparent"/>`;
    const svg = $("gains"); svg.setAttribute("viewBox", `0 0 ${W} ${H}`); svg.innerHTML = g;
    const wrap = svg.parentElement;
    svg.addEventListener("pointermove", e => {
      if (!n) return;
      const b = svg.getBoundingClientRect(), sx = (e.clientX - b.left) / b.width * W;
      const f = Math.min(1, Math.max(0, (sx - L) / (W - L - R)));
      if (sx < L || sx > W - R) { $("tip2").hidden = true; $("gx").setAttribute("visibility", "hidden"); return; }
      const k = Math.max(1, Math.round(f * n)), found = rows.slice(0, k).filter(r => r.outcome === "granted").length;
      $("gx").setAttribute("x1", x(k / n)); $("gx").setAttribute("x2", x(k / n)); $("gx").setAttribute("visibility", "visible");
      $("tip2").innerHTML = `<div class="row"><span>Top</span><span>${k} of ${n} petitions (${Math.round(k / n * 100)}%)</span></div><div class="row"><span>Grants found</span><span>${found} of ${ev}</span></div><div class="row"><span>Lowest forecast</span><span>${pct(rows[k - 1].p)}</span></div>`;
      placeTip($("tip2"), wrap, e);
    });
    svg.addEventListener("pointerleave", () => { $("tip2").hidden = true; $("gx").setAttribute("visibility", "hidden"); });
    const firstAll = ev ? rows.findIndex((r, i) => rows.slice(0, i + 1).filter(z => z.outcome === "granted").length === ev) : -1;
    $("gainsnote").textContent = ev
      ? `All ${ev} grants were in the top ${Math.ceil((firstAll + 1) / n * 100)}% of the ${n} resolved petitions (${top10Hits} of ${ev} in the top 10%).`
      : "No resolved grants in the pre-distribution log yet.";
  })();

  // Calibration
  (function drawFCalib() {
    const bins = [[0, .01], [.01, .03], [.03, .07], [.07, .15], [.15, .30], [.30, 1.01]];
    const lab = ["under 1%", "1–3%", "3–7%", "7–15%", "15–30%", "30% and up"];
    const data = bins.map(([a, b], i) => {
      const r = RESOLVED.filter(x => x.p >= a && x.p < b), k = r.filter(x => x.outcome === "granted").length;
      return { lab: lab[i], n: r.length, k, pred: r.length ? r.reduce((s, x) => s + x.p, 0) / r.length : null, obs: r.length ? k / r.length : null, ci: wilson(k, r.length) };
    });
    const W = 900, L = 120, R = 150, T = 24, rowH = 40, H = T + data.length * rowH + 30;
    const top = 1.0, sx = v => L + Math.sqrt(Math.min(v, top) / top) * (W - L - R);
    let g = "";
    for (const t of [0, .01, .05, .1, .25, .5, 1.0]) g += `<line class="gridline" x1="${sx(t)}" x2="${sx(t)}" y1="${T - 8}" y2="${H - 26}"/><text x="${sx(t)}" y="${H - 10}" text-anchor="middle">${t * 100}%</text>`;
    g += `<text x="${L}" y="${T - 12}">forecast group</text><text x="${W - R + 12}" y="${T - 12}">granted / petitions</text>`;
    data.forEach((d, i) => {
      const cy = T + i * rowH + rowH / 2;
      g += `<text class="ink" x="${L - 12}" y="${cy + 4}" text-anchor="end" font-size="12">${d.lab}</text>`;
      g += `<text class="num" x="${W - R + 12}" y="${cy + 4}" font-size="12">${d.k} / ${d.n}</text>`;
      g += `<rect data-b="${i}" x="0" y="${cy - rowH / 2}" width="${W}" height="${rowH}" fill="transparent"/>`;
      if (!d.n) return;
      g += `<line x1="${sx(d.ci[0])}" x2="${sx(d.ci[1])}" y1="${cy}" y2="${cy}" stroke="var(--o-granted)" stroke-width="2" stroke-linecap="round" opacity=".45" pointer-events="none"/>`;
      g += `<path d="M${sx(d.pred) - 6},${cy} l6,-6 l6,6 l-6,6z" fill="var(--panel)" stroke="var(--ink)" stroke-width="1.5" pointer-events="none"/>`;
      g += `<circle cx="${sx(d.obs)}" cy="${cy}" r="5" fill="var(--o-granted)" stroke="var(--paper)" stroke-width="1.5" pointer-events="none"/>`;
    });
    const svg = $("calib"); svg.setAttribute("viewBox", `0 0 ${W} ${H}`); svg.style.minWidth = "600px"; svg.innerHTML = g;
    const wrap = svg.parentElement.parentElement;
    svg.addEventListener("pointermove", e => {
      const b = e.target.dataset?.b; if (b == null) { $("tip3").hidden = true; return; }
      const d = data[+b];
      $("tip3").innerHTML = `<b>Forecast ${d.lab}</b><div class="row"><span>Resolved petitions</span><span>${d.n}</span></div><div class="row"><span>Average forecast</span><span>${pct(d.pred)}</span></div><div class="row"><span>Granted</span><span>${d.k} (${pct(d.obs)})</span></div><div class="row"><span>95% interval</span><span>${pct(d.ci[0])} – ${pct(d.ci[1])}</span></div><div class="row"><span>Expected grants</span><span>${d.n ? (d.pred * d.n).toFixed(1) : "—"}</span></div>`;
      placeTip($("tip3"), wrap, e);
    });
    svg.addEventListener("pointerleave", () => $("tip3").hidden = true);
    $("calibnote").textContent = `Horizontal axis on a square-root scale. Right-censoring caveat: ${PENDING.length.toLocaleString()} logged petitions are still pending, and early resolutions skew toward quick denials and fast-tracked grants.`;
    if ($("refnote")) $("refnote").textContent = `${FREF.scheme}: ${FREF.rows.toLocaleString()} paid petitions with ${FREF.events} grants (${pct(FREF.base)} base rate), for the baseline model trained ${FREF.trained_on}.`;
  })();

  // Month-by-month table
  (function fLedger() {
    const head = `<thead><tr><th>Logged month</th><th>Paid logged</th><th>Resolved</th><th>Pending</th><th>Granted</th><th>Expected grants</th><th>GVR'd</th><th>Denied</th><th>Brier</th><th>AUC</th><th>Log loss</th></tr></thead>`;
    const ymLabel = ym => { const [y, m] = ym.split("-").map(Number); return `${MONTHS[m - 1]} ${y}`; };
    const months = [...new Set(ROWS.map(x => x.scored_on.slice(0, 7)))].sort();
    const row = (label, sub, allRows) => {
      const resRows = allRows.filter(x => x.outcome && x.outcome !== "pending");
      const pendN = allRows.length - resRows.length;
      const m = metrics(resRows), cnt = k => resRows.filter(x => x.outcome === k).length;
      return `<tr><td>${label}${sub ? `<span class="sub">${sub}</span>` : ""}</td><td>${allRows.length}</td><td>${resRows.length}</td><td>${pendN}</td>
        <td>${cnt("granted")}</td><td>${resRows.length ? m.expd.toFixed(1) : "—"}</td><td>${cnt("gvr")}</td><td>${cnt("denied")}</td>
        <td>${isNaN(m.brier) ? "—" : m.brier.toFixed(4)}</td><td>${isNaN(m.auc) ? "—" : m.auc.toFixed(3)}</td><td>${isNaN(m.ll) ? "—" : m.ll.toFixed(4)}</td></tr>`;
    };
    const body = months.map(ym => row(ymLabel(ym), "", ROWS.filter(x => x.scored_on.startsWith(ym)))).join("");
    const foot = row("All logged to date", "", ROWS) +
      `<tr><td>Backtest<span class="sub">${FREF.scheme}</span></td><td>${FREF.rows.toLocaleString()}</td><td>${FREF.rows.toLocaleString()}</td><td>0</td><td>${FREF.events}</td><td></td><td></td><td></td><td>${FREF.brier.toFixed(4)}</td><td>${FREF.auc.toFixed(3)}</td><td>—</td></tr>`;
    $("ledger").innerHTML = head + `<tbody>${body}</tbody><tfoot>${foot}</tfoot>`;
  })();

  // Still pending (on deck)
  (function fDeck() {
    const top = [...PENDING].sort((a, b) => b.p - a.p);
    const exp = PENDING.reduce((s, x) => s + x.p, 0);
    const mkList = (arr, start) => `<ol start="${start}">${arr.map(x => `<li><a href="${caseUrl(x.dkt)}" target="_blank" rel="noopener">${esc(short(x.caption))}</a> <span>${pct(x.p)} at filing · logged ${fdate(x.scored_on)}${x.court ? ` · ${esc(x.court)}` : ""}</span></li>`).join("")}</ol>`;
    $("deck").innerHTML = top.length
      ? `<div><h3>Top 1–5 pending</h3><div class="ui" style="font-size:.8rem;color:var(--faint)">${PENDING.length.toLocaleString()} paid petitions still pending · ${exp.toFixed(1)} grants expected</div>${mkList(top.slice(0, 5), 1)}</div>` +
        (top.length > 5 ? `<div><h3>Top 6–10 pending</h3><div class="ui" style="font-size:.8rem;color:var(--faint)">Locked before distribution; scored on order release</div>${mkList(top.slice(5, 10), 6)}</div>` : "")
      : `<p class="ui">No logged petitions currently pending.</p>`;
  })();

  drawFilingDots();
  return;
}

// The page shows one Term; the on-deck panel reads every upcoming conference.
const CONFS = DATA.conferences.filter(c => c.term === DATA.term_year);
// Decided, and with rows to score: on the final basis, a conference held before
// finals were logged has none.
const decided = CONFS.filter(c => c.status === "decided" && DATA.cases.some(x => x.conf === c.date));
const CASES = DATA.cases.filter(x => CONFS.some(c => c.date === x.conf));
// rank within conference among scored petitions
for (const c of CONFS) {
  const sc = CASES.filter(x => x.conf === c.date && x.p != null).sort((a, b) => b.p - a.p);
  sc.forEach((x, i) => { x.rank = i + 1; x.of = sc.length; });
}
const scoredDecided = CASES.filter(x => x.outcome && x.p != null);

if (!decided.length) {
  $("asof").textContent = `${DATA.term}: no conference scored yet. Results appear the day its order list is released.`;
  deck();
  return;
}
const M = metrics(scoredDecided);

// ---------- header + tiles ----------
const lastOrder = decided.flatMap(c => c.orders).map(o => o.date).sort().pop();
$("asof").textContent = `${DATA.term} · ${decided.length} conference${decided.length === 1 ? "" : "s"} scored, through the orders of ${lastOrder ? fdateY(lastOrder) : "—"} · data built ${DATA.generated.replace("T", " ").replace("Z", " UTC")}`;
const allDecided = CASES.filter(x => x.outcome);
const grantsAll = allDecided.filter(x => x.outcome === "granted");
const grantsScored = grantsAll.filter(x => x.p != null);
const pctiles = grantsScored.map(x => x.rank / x.of).sort((a, b) => a - b);
const medPct = pctiles.length ? pctiles[Math.floor((pctiles.length - 1) / 2)] : null;
const aheads = scoredDecided.map(daysAhead).sort((a, b) => a - b), medAhead = aheads.length ? aheads[Math.floor(aheads.length / 2)] : "—";
// Hours from the final forecast to 13:30 UTC on conference day (9:30 a.m. EDT; an hour short under EST).
const hrs = scoredDecided.filter(x => x.final_at).map(x => (Date.parse(x.conf + "T13:30:00Z") - Date.parse(x.final_at)) / 36e5).sort((a, b) => a - b);
const medHours = hrs.length ? Math.round(hrs[Math.floor(hrs.length / 2)]) : "—";
const top10 = grantsScored.filter(x => x.rank / x.of <= 0.10).length;
const CI = boot(scoredDecided, 600);
const [aCls, aTxt] = aucVerdict(M.auc, CI.auc, REF), [sCls, sTxt] = skillVerdict(M.skill, CI.skill, REF);

const tiles = [
  { k: "Grants", v: `${grantsScored.length}<small> of ${M.expd.toFixed(1)} expected</small>`,
    s: `Granted at their conference, among ${M.n.toLocaleString()} logged paid petitions. Expected is the sum of the forecasts.` },
  { k: "In the top tenth", v: `${top10}<small> of ${grantsScored.length} grants</small>`,
    s: `Grants ranked in the top 10% of their conference. Backtest: ${Math.round(REF.top10_recall * 100)}%.` },
  { k: "Median grant", v: medPct == null ? "—" : `top ${Math.max(1, Math.round(medPct * 100))}%`,
    s: "Where the typical grant ranked among the petitions logged for its conference." },
  { k: "AUC · ranking", v: isNaN(M.auc) ? "—" : M.auc.toFixed(3),
    x: verdict(aCls, aTxt) + scale(.5, 1, [[.5, "0.5 chance"], [.8, "0.8"], [1, "1.0 perfect"]], M.auc, CI.auc, REF.auc),
    s: `How often a granted petition is ranked above one that wasn't. Live ● with its range (${r2(CI.auc[0])}–${r2(CI.auc[1])}); backtest ◇ ${REF.auc.toFixed(3)}.` },
  { k: "Brier skill · accuracy", v: isNaN(M.skill) ? "—" : r2(M.skill),
    x: verdict(sCls, sTxt) + scale(-.2, .5, [[-.2, "−0.2"], [0, "0 base rate"], [.5, "0.5"]], M.skill, CI.skill, REF.brier_skill),
    s: `How much closer the forecasts come than giving every petition the average chance. Above 0 is better; range ${r2(CI.skill[0])} to ${r2(CI.skill[1])}; backtest ◇ ${r2(REF.brier_skill)}.` },
  BASIS === "final"
    ? { k: "Final forecast", v: `${medHours}<small> hours ahead</small>`, s: "Median time between the final forecast and the Justices' 9:30 a.m. start on conference day." }
    : { k: "Logged ahead", v: `${medAhead}<small> days</small>`, s: "Median time between a forecast's entry in the ledger and its conference." }
];
$("tiles").innerHTML = tiles.map(t => `<div class="tile"><span class="k">${t.k}</span><span class="v">${t.v}</span>${t.x || ""}<span class="s">${t.s}</span></div>`).join("");

// ---------- tooltip helpers ----------
function tipHTML(x) {
  const o = x.outcome ? OUT[x.outcome].label + (x.decided ? `, ${fdate(x.decided)}` : "") : "Awaiting conference";
  const rows = [
    ["Conference", fdateY(x.conf)],
    ["At this conference", `${pct(x.p)} · rank ${x.rank} of ${x.of}`],
    ["Ever", pct(x.p_ever)]
  ];
  if (x.p_filing != null) rows.push(["At filing", pct(x.p_filing) + (x.filing_on ? ` · ${fdate(x.filing_on)}` : "")]);
  rows.push(
    ["Outcome here", o + (x.cvsg ? " · CVSG" : "")],
    ["Since", x.ever ? (x.ever === "pending" ? "still pending" : OUT[x.ever].label + (x.ever_date ? `, ${fdate(x.ever_date)}` : "")) : "—"],
    ["Logged", `${fdate(x.scored_on)}, ${daysAhead(x)} days ahead${x.superseded ? " (re-scored)" : ""}`],
    ["Prior relists", x.relists ?? "—"]
  );
  if (x.court) rows.push(["Below", x.court]);
  if (x.subject) rows.push(["Subject", x.subject]);
  return `<b>${esc(short(x.caption))}</b><div style="color:var(--faint);margin-bottom:.3rem">${esc(x.dkt)}</div>` +
    rows.map(r => `<div class="row"><span>${r[0]}</span><span>${esc(r[1])}</span></div>`).join("");
}

// ---------- dot plot ----------
let confSel = decided.length ? decided[decided.length - 1].date : "all";
$("confpick").innerHTML = [...decided.map(c => [c.date, fdateY(c.date) + (c.date.slice(5) >= "09-20" && c.date.slice(5) <= "10-02" ? " (long conference)" : "")]), ["all", "All scored conferences"]]
  .map(([k, l]) => `<button type="button" id="cp-${k}" data-k="${k}" aria-pressed="${k === confSel}">${l}</button>`).join("");
$("legend").innerHTML = ["granted", "gvr", "carried", "denied"].map(k => `<span><i style="background:var(--o-${k})"></i>${k === "carried" ? "Carried over / still pending" : OUT[k].label}</span>`).join("") +
  `<span><i style="border:1px solid var(--ink);width:.75rem;height:.75rem"></i>CVSG (ringed)</span>`;

let pinned = null;
function drawDots() {
  const rows = CASES.filter(x => x.outcome && (confSel === "all" || x.conf === confSel));
  const scored = rows;
  const RO = mode === "here" ? ORDER : ORDER_EVER;
  const W = 900, L = 150, R = 24, T = 20;
  const rowH = { granted: 74, gvr: 64, carried: 110, pending: 110, denied: 130 };
  const lo = 1e-5, hi = 1;
  const x = p => L + (Math.log10(Math.max(p, lo)) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo)) * (W - L - R);
  let y0 = T, g = "", labels = [];
  const ticks = [1e-4, 1e-3, 1e-2, 0.1, 0.5];
  const H = T + RO.reduce((a, k) => a + rowH[k], 0) + 34;
  for (const t of ticks) g += `<line class="gridline" x1="${x(t)}" x2="${x(t)}" y1="${T}" y2="${H - 30}"/><text x="${x(t)}" y="${H - 12}" text-anchor="middle">${pct(t, 0).replace(".00%", "%").replace(".0%", "%")}</text>`;
  // Forecasts logged as 0 (under 0.0005%) sit on the floor of the axis.
  g += `<text x="${x(lo)}" y="${H - 12}" text-anchor="middle">≤0.001%</text>`;
  for (const k of RO) {
    const h = rowH[k], mid = y0 + h / 2, inRow = rows.filter(r => res(r) === k), sc = inRow;
    g += `<line class="axis" x1="${L}" x2="${W - R}" y1="${y0 + h}" y2="${y0 + h}"/>`;
    g += `<text class="ink" x="0" y="${mid - 2}" font-size="13">${OUT[k].label}</text><text x="0" y="${mid + 14}">${sc.length} petition${sc.length === 1 ? "" : "s"}</text>`;
    const spread = k === "granted" || k === "gvr" ? 0.25 : 0.8;
    for (const r of sc) {
      const cy = mid + (hash(r.dkt + r.conf) - 0.5) * (h - 18) * spread;
      const rad = k === "denied" ? 3.6 : k === "granted" ? 6 : 4.8;
      const i = CASES.indexOf(r);
      g += `<circle class="dot ${k}${pinned === i ? " on" : ""}" data-i="${i}" cx="${x(val(r)).toFixed(1)}" cy="${cy.toFixed(1)}" r="${rad}" tabindex="0" role="button" aria-label="${esc(short(r.caption))}, ${pct(val(r))}, ${OUT[k].label}"/>`;
      if (r.cvsg && mode === "here") g += `<circle class="cvsg" cx="${x(val(r)).toFixed(1)}" cy="${cy.toFixed(1)}" r="${rad + 3.5}" pointer-events="none"/>`;
      if (k === "granted") labels.push({ x: x(val(r)), y: cy, t: `${short(r.caption)}` });
    }
    y0 += h;
  }
  // direct labels on grants: stacked above the row, right-aligned to their dot
  labels.sort((a, b) => b.x - a.x).forEach((l, j) => {
    const ly = T + 12 + j * 13 - 2;
    const anchor = l.x > W - 180 ? "end" : "start";
    const tx = anchor === "end" ? l.x : l.x + 4;
    g += `<line class="lead" x1="${l.x}" x2="${l.x}" y1="${ly + 3}" y2="${l.y - 6}"/><text class="soft" x="${tx}" y="${ly}" text-anchor="${anchor}" font-size="11">${esc(l.t)}</text>`;
  });
  const svg = $("dots");
  svg.setAttribute("viewBox", `0 0 ${W} ${H}`);
  svg.style.minWidth = "640px";
  svg.innerHTML = g;
  $("dotsnote").textContent = mode === "here"
    ? `${rows.length} logged paid petitions; IFP petitions carry no forecast and are not shown. Horizontal axis: the logged chance of a grant at this conference, log scale. Carried over means relisted, held, rescheduled or a CVSG.`
    : `${rows.length} logged paid petitions. Horizontal axis: the logged chance the petition is ever granted, log scale. Rows are what has happened since the conference; still-pending petitions have not been decided.`;
}
const dotsWrap = $("dots").parentElement.parentElement;
function showCard(i) {
  const x = CASES[i];
  $("card").hidden = false;
  $("card").innerHTML = `<h3>${esc(x.caption)}</h3><dl>
    <dt>Docket</dt><dd><a href="${caseUrl(x.dkt)}" target="_blank" rel="noopener">${esc(x.dkt)}</a></dd>
    <dt>Conference</dt><dd>${fdateY(x.conf)}</dd>
    <dt>At this conference</dt><dd>${pct(x.p)}, rank ${x.rank} of ${x.of} · GVR ${pct(x.p_gvr)}</dd>
    <dt>Ever granted</dt><dd>${pct(x.p_ever)}</dd>
    ${x.p_filing != null ? `<dt>At filing</dt><dd>${pct(x.p_filing)}${x.filing_on ? ` (logged ${fdateY(x.filing_on)})` : ""}</dd>` : ""}
    <dt>Logged</dt><dd>${fdateY(x.scored_on)}, ${daysAhead(x)} days before the conference${x.superseded ? " · re-scored after a code fix, still before the conference" : ""} · model ${esc(x.model || "—")}</dd>
    <dt>Outcome</dt><dd>${x.outcome ? OUT[x.outcome].label + (x.decided ? ` (${fdateY(x.decided)})` : "") : "—"}${x.cvsg ? " · Solicitor General invited" : ""}</dd>
    <dt>Since</dt><dd>${x.ever === "pending" ? "Still pending" : x.ever ? OUT[x.ever].label + (x.ever_date ? ` (${fdateY(x.ever_date)})` : "") : "—"}</dd>
    <dt>Prior relists</dt><dd>${x.relists ?? "—"}</dd>
    ${x.court ? `<dt>Court below</dt><dd>${esc(x.court)}</dd>` : ""}
    ${x.subject ? `<dt>Subject</dt><dd>${esc(x.subject)}</dd>` : ""}
    ${x.counsel ? `<dt>Counsel</dt><dd>${esc(x.counsel)}</dd>` : ""}</dl>`;
}
$("dots").addEventListener("pointermove", e => {
  const i = e.target.dataset?.i;
  if (i == null) { $("tip").hidden = true; return; }
  $("tip").innerHTML = tipHTML(CASES[+i]); placeTip($("tip"), dotsWrap, e);
});
$("dots").addEventListener("pointerleave", () => $("tip").hidden = true);
$("dots").addEventListener("click", e => { const i = e.target.dataset?.i; if (i != null) { pinned = +i; showCard(pinned); drawDots(); } });
$("dots").addEventListener("keydown", e => { const i = e.target.dataset?.i; if (i != null && (e.key === "Enter" || e.key === " ")) { e.preventDefault(); pinned = +i; showCard(pinned); drawDots(); } });
$("modepick").addEventListener("click", e => {
  const m = e.target.dataset?.m; if (!m) return;
  mode = m; document.querySelectorAll("#modepick button").forEach(b => b.setAttribute("aria-pressed", b.dataset.m === m));
  $("tip").hidden = true; drawDots();
});
$("confpick").addEventListener("click", e => {
  const k = e.target.dataset?.k; if (!k) return;
  confSel = k; document.querySelectorAll("#confpick button").forEach(b => b.setAttribute("aria-pressed", b.dataset.k === k));
  $("tip").hidden = true; drawDots();
});

// ---------- grant ranks ----------
$("ranks").innerHTML = grantsAll.sort((a, b) => a.conf.localeCompare(b.conf) || (a.rank ?? 1e9) - (b.rank ?? 1e9)).map(x => {
  const left = x.p == null ? 0 : (x.rank - 1) / Math.max(1, x.of - 1) * 100;
  return `<li class="${x.p == null ? "unscored" : ""}"><span class="case"><a href="${caseUrl(x.dkt)}" target="_blank" rel="noopener">${esc(short(x.caption))}</a></span>
    <span class="num">${x.p == null ? "IFP, not scored" : `#${x.rank} of ${x.of}`}</span>
    <span class="bar"><i style="left:calc(${left}% - 2px)"></i></span>
    <span class="meta">${esc(x.dkt)} · ${fdate(x.conf)} conference · ${x.p == null ? `${x.relists} prior relists` : `forecast ${pct(x.p)} · top ${Math.max(1, Math.ceil(x.rank / x.of * 100))}%`}${x.p_filing != null ? ` · at filing ${pct(x.p_filing)}` : ""}</span></li>`;
}).join("");

// ---------- gains ----------
function drawGains() {
  const rows = [...scoredDecided].sort((a, b) => b.p - a.p), n = rows.length, ev = rows.filter(r => r.outcome === "granted").length;
  const W = 420, H = 300, L = 44, R = 14, T = 12, B = 36;
  const x = v => L + v * (W - L - R), y = v => T + (1 - v) * (H - T - B);
  let g = "";
  for (const t of [0, .25, .5, .75, 1]) {
    g += `<line class="gridline" x1="${x(0)}" x2="${x(1)}" y1="${y(t)}" y2="${y(t)}"/><text x="${L - 6}" y="${y(t) + 4}" text-anchor="end">${t * 100}%</text>`;
    g += `<text x="${x(t)}" y="${H - B + 16}" text-anchor="middle">${t * 100}%</text>`;
  }
  g += `<text x="${x(.5)}" y="${H - 4}" text-anchor="middle">share of petitions, highest forecast first</text>`;
  g += `<line x1="${x(0)}" y1="${y(0)}" x2="${x(1)}" y2="${y(1)}" stroke="var(--rule)" stroke-dasharray="4 4"/>`;
  let pts = [[0, 0]], c = 0;
  rows.forEach((r, i) => { if (r.outcome === "granted") { pts.push([i / n, c / ev]); c++; pts.push([(i + 1) / n, c / ev]); } });
  pts.push([1, 1]);
  g += `<path d="M${pts.map(p => `${x(p[0]).toFixed(1)},${y(p[1]).toFixed(1)}`).join("L")}" fill="none" stroke="var(--o-granted)" stroke-width="2" stroke-linejoin="round"/>`;
  // backtest reference: top-10% recall
  g += `<line x1="${x(.1)}" x2="${x(.1)}" y1="${y(0)}" y2="${y(1)}" stroke="var(--ref)" stroke-width="1" stroke-dasharray="2 3"/>`;
  g += `<path d="M${x(.1) - 5},${y(REF.top10_recall)} l5,-5 l5,5 l-5,5z" fill="var(--panel)" stroke="var(--ref)" stroke-width="1.5"/>`;
  g += `<line id="gx" x1="0" x2="0" y1="${y(0)}" y2="${y(1)}" stroke="var(--ink-soft)" stroke-width="1" visibility="hidden"/>`;
  g += `<rect id="ghit" x="${x(0)}" y="${y(1)}" width="${x(1) - x(0)}" height="${y(0) - y(1)}" fill="transparent"/>`;
  const svg = $("gains"); svg.setAttribute("viewBox", `0 0 ${W} ${H}`); svg.innerHTML = g;
  const wrap = svg.parentElement;
  svg.addEventListener("pointermove", e => {
    const b = svg.getBoundingClientRect(), sx = (e.clientX - b.left) / b.width * W;
    const f = Math.min(1, Math.max(0, (sx - L) / (W - L - R)));
    if (sx < L || sx > W - R) { $("tip2").hidden = true; $("gx").setAttribute("visibility", "hidden"); return; }
    const k = Math.max(1, Math.round(f * n)), found = rows.slice(0, k).filter(r => r.outcome === "granted").length;
    $("gx").setAttribute("x1", x(k / n)); $("gx").setAttribute("x2", x(k / n)); $("gx").setAttribute("visibility", "visible");
    $("tip2").innerHTML = `<div class="row"><span>Top</span><span>${k} of ${n} petitions (${Math.round(k / n * 100)}%)</span></div><div class="row"><span>Grants found</span><span>${found} of ${ev}</span></div><div class="row"><span>Lowest forecast</span><span>${pct(rows[k - 1].p)}</span></div>`;
    placeTip($("tip2"), wrap, e);
  });
  svg.addEventListener("pointerleave", () => { $("tip2").hidden = true; $("gx").setAttribute("visibility", "hidden"); });
  const firstAll = rows.findIndex((r, i) => rows.slice(0, i + 1).filter(z => z.outcome === "granted").length === ev);
  $("gainsnote").textContent = (ev ? `All ${ev} scored grants were in the top ${Math.ceil((firstAll + 1) / n * 100)}% of the ${n} scored petitions. ` : "No scored grants yet. ") +
    `◇ The backtest found ${Math.round(REF.top10_recall * 100)}% of grants in the top 10%.`;
}

// ---------- calibration ----------
function drawCalib() {
  const bins = [[0, .005], [.005, .02], [.02, .05], [.05, .1], [.1, .2], [.2, 1.01]];
  const lab = ["under 0.5%", "0.5–2%", "2–5%", "5–10%", "10–20%", "20% and up"];
  const data = bins.map(([a, b], i) => {
    const r = scoredDecided.filter(x => x.p >= a && x.p < b), k = r.filter(x => x.outcome === "granted").length;
    return { lab: lab[i], n: r.length, k, pred: r.length ? r.reduce((s, x) => s + x.p, 0) / r.length : null, obs: r.length ? k / r.length : null, ci: wilson(k, r.length) };
  });
  const W = 900, L = 120, R = 150, T = 24, rowH = 40, H = T + data.length * rowH + 30;
  const top = 0.6, sx = v => L + Math.sqrt(Math.min(v, top) / top) * (W - L - R);
  let g = "";
  for (const t of [0, .01, .05, .1, .2, .4, .6]) g += `<line class="gridline" x1="${sx(t)}" x2="${sx(t)}" y1="${T - 8}" y2="${H - 26}"/><text x="${sx(t)}" y="${H - 10}" text-anchor="middle">${t * 100}%</text>`;
  g += `<text x="${L}" y="${T - 12}">forecast group</text><text x="${W - R + 12}" y="${T - 12}">granted / petitions</text>`;
  data.forEach((d, i) => {
    const cy = T + i * rowH + rowH / 2;
    g += `<text class="ink" x="${L - 12}" y="${cy + 4}" text-anchor="end" font-size="12">${d.lab}</text>`;
    g += `<text class="num" x="${W - R + 12}" y="${cy + 4}" font-size="12">${d.k} / ${d.n}</text>`;
    g += `<rect data-b="${i}" x="0" y="${cy - rowH / 2}" width="${W}" height="${rowH}" fill="transparent"/>`;
    if (!d.n) return;
    g += `<line x1="${sx(d.ci[0])}" x2="${sx(d.ci[1])}" y1="${cy}" y2="${cy}" stroke="var(--o-granted)" stroke-width="2" stroke-linecap="round" opacity=".45" pointer-events="none"/>`;
    g += `<path d="M${sx(d.pred) - 6},${cy} l6,-6 l6,6 l-6,6z" fill="var(--panel)" stroke="var(--ink)" stroke-width="1.5" pointer-events="none"/>`;
    g += `<circle cx="${sx(d.obs)}" cy="${cy}" r="5" fill="var(--o-granted)" stroke="var(--paper)" stroke-width="1.5" pointer-events="none"/>`;
  });
  const svg = $("calib"); svg.setAttribute("viewBox", `0 0 ${W} ${H}`); svg.style.minWidth = "600px"; svg.innerHTML = g;
  const wrap = svg.parentElement.parentElement;
  svg.addEventListener("pointermove", e => {
    const b = e.target.dataset?.b; if (b == null) { $("tip3").hidden = true; return; }
    const d = data[+b];
    $("tip3").innerHTML = `<b>Forecast ${d.lab}</b><div class="row"><span>Petitions</span><span>${d.n}</span></div><div class="row"><span>Average forecast</span><span>${pct(d.pred)}</span></div><div class="row"><span>Granted</span><span>${d.k} (${pct(d.obs)})</span></div><div class="row"><span>95% interval</span><span>${pct(d.ci[0])} – ${pct(d.ci[1])}</span></div><div class="row"><span>Expected grants</span><span>${d.n ? (d.pred * d.n).toFixed(1) : "—"}</span></div>`;
    placeTip($("tip3"), wrap, e);
  });
  svg.addEventListener("pointerleave", () => $("tip3").hidden = true);
  $("calibnote").textContent = `Horizontal axis on a square-root scale so the low groups are readable. ${REF.cal_slope < 0.95 ? `In the backtest the conference forecasts ran over-dispersed (calibration slope ${REF.cal_slope}): the highest forecasts a little too high, the lowest a little too low.` : REF.cal_slope > 1.05 ? `In the backtest the conference forecasts ran under-dispersed (calibration slope ${REF.cal_slope}): the highest forecasts a little too low, the lowest a little too high.` : `In the backtest the conference forecasts were calibrated across their range (calibration slope ${REF.cal_slope}, where 1 is exact).`}`;
  if ($("refnote")) $("refnote").textContent = `${REF.scheme}: ${REF.rows.toLocaleString()} petition-conferences with ${REF.events} grants, for the model trained ${REF.trained_on}. Forecasts logged before that model was deployed came from its predecessor.`;
}

// ---------- ledger table ----------
function ledger() {
  const head = `<thead><tr><th>Conference</th><th>Status</th><th>Paid logged</th><th>Granted</th><th>Expected grants</th><th>GVR'd</th><th>Carried over</th><th>Denied</th><th>Brier</th><th>AUC</th><th>Log loss</th><th>Granted ever, so far</th><th>Expected ever</th></tr></thead>`;
  const row = (label, sub, status, rows, all) => {
    const m = metrics(rows), cnt = k => all.filter(x => x.outcome === k).length;
    return `<tr><td>${label}${sub ? `<span class="sub">${sub}</span>` : ""}</td><td>${status}</td><td>${m.n}</td>
      <td>${cnt("granted")}${cnt("granted") - m.ev ? `<span class="sub">${m.ev} scored</span>` : ""}</td><td>${m.expd.toFixed(1)}</td><td>${cnt("gvr")}</td><td>${cnt("carried")}</td><td>${cnt("denied")}</td>
      <td>${isNaN(m.brier) ? "—" : m.brier.toFixed(4)}</td><td>${isNaN(m.auc) ? "—" : m.auc.toFixed(3)}</td><td>${isNaN(m.ll) ? "—" : m.ll.toFixed(4)}</td>
      <td>${all.filter(x => x.ever === "granted").length}<span class="sub">${all.filter(x => x.ever === "pending").length} pending</span></td><td>${all.reduce((s, x) => s + (x.p_ever || 0), 0).toFixed(1)}</td></tr>`;
  };
  const body = decided.map(c => {
    const all = CASES.filter(x => x.conf === c.date && x.outcome), sc = all.filter(x => x.p != null);
    const ah = all.map(daysAhead).sort((a, b) => a - b);
    const sub = `logged ${ah[0]}–${ah[ah.length - 1]} days ahead${c.superseded ? ` · ${c.superseded} re-scored` : ""} · orders ${[...new Set(c.orders.filter(o => CASES.some(x => x.conf === c.date && x.decided === o.date)).map(o => fdate(o.date)))].join(", ")}`;
    return row(fdateY(c.date), sub, `<span class="pill decided">Scored</span>`, sc, all);
  }).join("");
  const all = CASES.filter(x => x.outcome);
  const foot = row(`${DATA.term} to date`, "", "", scoredDecided, all) +
    `<tr><td>Backtest<span class="sub">${REF.scheme}</span></td><td></td><td>${REF.rows.toLocaleString()}</td><td>${REF.events}</td><td></td><td></td><td></td><td></td><td>${REF.brier.toFixed(4)}</td><td>${REF.auc.toFixed(3)}</td><td>${REF.logloss.toFixed(4)}</td><td></td><td></td></tr>`;
  $("ledger").innerHTML = head + `<tbody>${body}</tbody><tfoot>${foot}</tfoot>`;
}

// ---------- on deck ----------
function deck() {
  const up = DATA.conferences.filter(c => c.status !== "decided");
  $("deck").innerHTML = up.length ? up.map(c => {
    const rows = DATA.cases.filter(x => x.conf === c.date), sc = rows.filter(x => x.p != null).sort((a, b) => b.p - a.p);
    const exp = sc.reduce((s, x) => s + x.p, 0);
    return `<div><h3>${fdateY(c.date)}</h3><div class="ui" style="font-size:.8rem;color:var(--faint)">${sc.length} paid petitions logged · ${exp.toFixed(1)} grants expected here${c.status === "awaiting" ? " · held, orders pending" : ""}</div>
      <ol>${sc.slice(0, 5).map(x => `<li><a href="${caseUrl(x.dkt)}" target="_blank" rel="noopener">${esc(short(x.caption))}</a> <span>${pct(x.p)} here · ${pct(x.p_ever)} ever${x.relists ? ` · relisted ${x.relists}×` : ""}</span></li>`).join("")}</ol></div>`;
  }).join("") : `<p class="ui">No conferences scheduled.</p>`;
}

drawDots(); drawGains(); drawCalib(); ledger(); deck();
}

fetch("/scorecard/scorecard.json", { cache: "no-cache" })
  .then(r => { if (!r.ok) throw new Error("HTTP " + r.status); return r.json(); })
  .then(init)
  .catch(err => {
    const a = document.getElementById("asof");
    if (a) a.textContent = "The scorecard data could not be loaded. Try reloading the page.";
    console.error("scorecard:", err);
  });
})();
)---"
