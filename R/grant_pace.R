# The grant pace: cert grants made in a Term's window, day by day, against every
# other complete Term's, with the rest of the current Term projected from what
# the past Terms granted after the same day. Shown on each Justices Term page
# from OT2018 on (R/justices.R): the current Term's carries the projection, a
# finished Term's its whole line against the others.
#
# A grant is classify_petitions()'s "granted" (cert, cert before judgment,
# probable jurisdiction noted; never a GVR), unioned with the CERTIORARI GRANTED
# entries of the Court's order lists (orders/orders.json, R/orders_list.R). Each
# fills the other's gaps: the order lists are fresher than any docket fetch, and
# the dockets hold the grants of the few order documents the site never read
# (the first-Monday list of 3 Oct 2022 among them). A docket counts once, on its
# earliest grant date. The docket side is written by render_arguments.R, the
# run that holds the dockets, to arguments/grant_dates.json; the Justices render
# has no dockets and reads that file.
#
# The window is 1 August to 31 July, so the long conference's late-September
# grants open a Term and the June clean-up grants close it. That is NOT the
# Justices pages' own unit -- the cases argued in a Term -- and the panel says so.
#
# The projection is arithmetic, not a model: today's count plus what each past
# Term granted between this day of its window and the end; the dashed line is
# their mean and the band runs from the slowest to the fastest.

GRANT_PACE_FIRST <- 2018L   # the first window the site's data covers whole
NUM_WORDS <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten",
               "eleven", "twelve")
ORDINAL_WORDS <- c("first", "second", "third", "fourth", "fifth", "sixth", "seventh", "eighth", "ninth",
                   "tenth", "eleventh", "twelfth")

# Window year of a date: the Term whose August-to-July window holds it.
grant_window <- function(d) as.integer(ifelse(as.integer(format(d, "%m")) >= 8L,
                                              as.integer(format(d, "%Y")),
                                              as.integer(format(d, "%Y")) - 1L))

GRANT_DATES_FILE <- "arguments/grant_dates.json"   # under SITE_DIR

# The order lists' grants: one row per granted docket, dkt and date.
orders_grants <- function(orders_json) {
  empty <- data.frame(dkt = character(), date = as.Date(character()), stringsAsFactors = FALSE)
  if (is.null(orders_json) || !file.exists(orders_json)) return(empty)
  man <- tryCatch(jsonlite::fromJSON(orders_json, simplifyVector = FALSE), error = function(e) NULL)
  o <- do.call(rbind, lapply(man, function(v) if (length(v$granted))
    data.frame(dkt = vapply(v$granted, function(x) as.character(x$dkt), ""),
               date = as.Date(v$date), stringsAsFactors = FALSE)))
  if (is.null(o)) empty else o
}

# Earliest date per docket.
.first_grant <- function(g) { g <- g[!is.na(g$date), ]; g <- g[order(g$date), ]; g[!duplicated(g$dkt), ] }

# One row per granted docket: dkt, date. `cases` is a docket frame for
# classify_petitions(); `orders_json` the path to orders/orders.json (optional).
grant_dates <- function(cases, orders_json = NULL) {
  g <- classify_petitions(cases)
  g <- g[g$outcome %in% "granted" & !is.na(g$outcome_date), c("dkt", "outcome_date")]
  g <- data.frame(dkt = g$dkt, date = as.Date(g$outcome_date), stringsAsFactors = FALSE)
  .first_grant(rbind(g, orders_grants(orders_json)))
}

# Merged into what the file already holds, never replacing it: a grant does not
# un-happen, so a run whose dockets are thin cannot shrink the record.
write_grant_dates <- function(site_dir, gd) {
  path <- file.path(site_dir, GRANT_DATES_FILE)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  old <- read_grant_dates(site_dir, orders = FALSE)
  g <- .first_grant(rbind(old, gd[, c("dkt", "date")]))
  writeLines(jsonlite::toJSON(list(dkt = g$dkt, date = format(g$date))), path, useBytes = TRUE)
  invisible(nrow(g))
}

# The docket grants from GRANT_DATES_FILE, joined (unless orders = FALSE) with
# the order lists' grants, which are fresher than any docket fetch.
read_grant_dates <- function(site_dir, orders = TRUE) {
  path <- file.path(site_dir, GRANT_DATES_FILE)
  g <- data.frame(dkt = character(), date = as.Date(character()), stringsAsFactors = FALSE)
  if (file.exists(path)) {
    j <- jsonlite::fromJSON(path, simplifyVector = TRUE)
    if (length(j$dkt)) g <- data.frame(dkt = as.character(j$dkt), date = as.Date(j$date), stringsAsFactors = FALSE)
  }
  if (orders) g <- rbind(g, orders_grants(file.path(site_dir, "orders", "orders.json")))
  .first_grant(g)
}

# Build one view's chart payload and prose (shared by the grant-year window view
# and the argued-Term cohort view).
.gp_view <- function(terms, cur, others, start, end_day, today, done, as_of,
                     mode = c("window", "argued"), has_toggle = FALSE) {
  mode <- match.arg(mode)
  cum <- function(y, d) sum(terms[[as.character(y)]] <= d)
  now <- cum(cur, today)
  tot <- vapply(others, function(y) length(terms[[as.character(y)]]), 1L)
  ot <- function(y) paste0("OT", y)
  # Match JS Math.round() (round half up) so prose, table, and chart always agree.
  r_half_up <- function(x) as.integer(floor(x + 0.5))
  nw <- function(n) if (n >= 1 && n <= length(NUM_WORDS)) NUM_WORDS[n] else as.character(n)
  span <- paste0(ot(min(c(others, cur))), "&ndash;", ot(max(c(others, cur))))

  if (done) {
    n_lt <- sum(tot < now); n_gt <- sum(tot > now); L <- length(others)
    tied <- n_lt + n_gt < L
    of_all <- sprintf("of the %s Terms from %s to %s", nw(L + 1L), ot(min(c(others, cur))), ot(max(c(others, cur))))
    cmp <- if (n_gt == 0) paste(if (tied) "tied for the most" else "the most", of_all) else
           if (n_lt == 0) paste(if (tied) "tied for the fewest" else "the fewest", of_all) else
           paste0(if (tied) "tied for " else "", "the ", ORDINAL_WORDS[n_gt + 1L], "-most ", of_all)
    summary <- if (mode == "window") {
      sprintf(paste0(
        "The Court granted %d petitions between August 1, %d, and July 31, %d, %s. ",
        "The other %s granted between %d and %d (%.1f on average)."),
        now, cur, cur + 1L, cmp, nw(L), min(tot), max(tot), mean(tot))
    } else {
      sprintf(paste0(
        "The Court granted %d cases for argument in %s, %s. ",
        "The other %s ranged from %d to %d (%.1f on average)."),
        now, ot(cur), cmp, nw(L), min(tot), max(tot), mean(tot))
    }
    key <- paste0("<span><i></i>", ot(cur), "</span><span><i class='gp-past'></i>the other Terms, ", span, "</span>")
    yrs <- sort(c(others, cur), decreasing = TRUE)
    rows <- paste(vapply(yrs, function(y) sprintf("<tr%s><td>%s</td><td>%d</td></tr>",
      if (y == cur) " class='gp-cur'" else "", ot(y), length(terms[[as.character(y)]])), character(1)), collapse = "")
    thead <- if (mode == "window") "<tr><th>Term</th><th>Grants</th></tr>" else "<tr><th>Term</th><th>Cases</th></tr>"
    as_of_l <- if (mode == "window") "July 31" else "March 31"
  } else {
    by_now <- vapply(others, cum, 1L, d = today)
    rest <- tot - by_now
    proj <- now + mean(rest)
    rank_word <- if (now < min(by_now)) "fewer than in any of the last" else
                 if (now > max(by_now)) "more than in any of the last" else "within the range of the last"
    as_of_l <- if (mode == "argued" && as.integer(format(as_of, "%m")) <= 3L) {
      sprintf("%s %d, %d", format(as_of, "%B"), as.integer(format(as_of, "%d")), as.integer(format(as_of, "%Y")))
    } else {
      paste(format(as_of, "%B"), as.integer(format(as_of, "%d")))
    }
    summary <- if (mode == "window") {
      sprintf(paste0(
        "The Court has granted %d petitions since the window opened on August 1: %s %s Terms by %s, ",
        "which granted between %d and %d (%.1f on average). If the rest of the Term runs like an average past one, ",
        "it ends near %d grants; like the slowest or the fastest, %d or %d."),
        now, rank_word, nw(length(others)), as_of_l, min(by_now), max(by_now), mean(by_now),
        r_half_up(proj), now + min(rest), now + max(rest))
    } else {
      sprintf(paste0(
        "The Court has granted %d cases so far for argument in %s: %s %s Terms by %s, ",
        "which had granted between %d and %d (%.1f on average). If the rest of the grant calendar runs like an average past Term, ",
        "%s ends near %d argued cases; like the slowest or the fastest, %d or %d."),
        now, ot(cur), rank_word, nw(length(others)), as_of_l, min(by_now), max(by_now), mean(by_now),
        ot(cur), r_half_up(proj), now + min(rest), now + max(rest))
    }
    key <- paste0("<span><i></i>", ot(cur), ", so far</span><span><i class='gp-dash'></i>projected</span>",
      "<span><i class='gp-band'></i>range, if it runs like a past Term</span>",
      "<span><i class='gp-past'></i>", ot(min(others)), "&ndash;", ot(max(others)), "</span>")
    rows <- paste0(
      sprintf("<tr class='gp-cur'><td>%s</td><td>%d</td><td>&asymp; %d projected</td></tr>", ot(cur), now, r_half_up(proj)),
      paste0(sprintf("<tr><td>%s</td><td>%d</td><td>%d</td></tr>", ot(rev(others)), rev(by_now), rev(tot)), collapse = ""))
    thead <- paste0("<tr><th>Term</th><th>By ", as_of_l, "</th><th>Whole Term</th></tr>")
  }

  note <- if (mode == "window") {
    paste0(
      "Cumulative cert grants, counted by the date of the order from August 1 to July 31, ",
      "so the late-September grants open a Term and the June ones close it; GVRs are not counted. ",
      if (has_toggle) paste0("Switch to \u201cArgued in ", ot(cur), "\u201d to follow the cases argued in the Term instead.")
      else "This is not the page\u2019s count of cases argued in the Term\u2014grants made after January are mostly argued in the next.",
      if (!done) " The projection adds to this Term\u2019s count what each past Term granted after the same day; it is arithmetic, not a forecast." else "")
  } else {
    paste0(
      "Cumulative cases granted for argument in each Term (from the Granted &amp; Noted List), plotted by grant date ",
      "from January 1 of the Term year through March 31 of the next. Consolidated cases count once on their earliest grant date; ",
      "pre-argument Rule 46 dismissals and emergency stay arguments are excluded, and carryovers granted before January 1 start at January 1.",
      if (!done) " The projection adds to this Term\u2019s count what each past Term granted for argument after the same day; it is arithmetic, not a forecast." else "")
  }

  list(
    terms = terms, cur = as.character(cur), today = today, end = end_day,
    start = format(start), startMonth = if (mode == "window") 7L else 0L,
    nMonths = if (mode == "window") 12L else 15L,
    asOf = as_of_l, done = done, mode = mode,
    summary = summary, key = key, thead = thead, rows = rows, note = note
  )
}

.as_date_safe <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- as.character(x)
  x[!nzchar(trimws(x))] <- NA_character_
  as.Date(x)
}

# Build the argued-Term grant series from the Granted & Noted List (`gn`),
# filling any missing appeal grant dates from `grants`. One entry per distinct
# consolidated argument group, plotted on [YYYY-01-01, (YYYY+1)-03-31].
.gp_argued_view <- function(gn, grants, cur, open, as_of) {
  if (is.null(gn) || !is.data.frame(gn) || !nrow(gn)) return(NULL)
  if (!all(c("term", "dkt", "granted") %in% names(gn))) return(NULL)
  df <- gn
  df$term_yyyy <- ifelse(as.integer(df$term) < 100L, 2000L + as.integer(df$term), as.integer(df$term))
  df$granted <- .as_date_safe(df$granted)
  # Fill missing appeal grant dates (e.g. 21-1086, 22-807) from grant_dates.
  if (!is.null(grants) && is.data.frame(grants) && nrow(grants) && all(c("dkt", "date") %in% names(grants))) {
    miss <- is.na(df$granted) & !grepl("^\\d{2}A\\d+", df$dkt)
    if (any(miss)) {
      m <- match(df$dkt[miss], grants$dkt)
      df$granted[miss] <- .as_date_safe(grants$date[m])
    }
  }
  # Exclude pre-argument Rule 46 dismissals and emergency stay applications with no grant date.
  res <- if ("result" %in% names(df)) as.character(df$result) else rep("", nrow(df))
  res[is.na(res)] <- ""
  arg <- if ("argued" %in% names(df)) .as_date_safe(df$argued) else as.Date(rep(NA, nrow(df)))
  dec <- if ("decided" %in% names(df)) .as_date_safe(df$decided) else as.Date(rep(NA, nrow(df)))
  prearg_r46 <- grepl("Rule 46", res, ignore.case = TRUE) & (is.na(dec) | is.na(arg) | dec < arg)
  df <- df[!prearg_r46 & !is.na(df$granted) & df$granted <= as_of, , drop = FALSE]
  if (!nrow(df)) return(NULL)

  # Collapse consolidated cases sharing (term_yyyy, group) to 1 argued case on earliest grant date.
  grp <- if ("group" %in% names(df)) {
    g <- as.character(df$group)
    ifelse(is.na(g) | !nzchar(trimws(g)), df$dkt, g)
  } else df$dkt
  df$gkey <- paste(df$term_yyyy, grp, sep = "#")
  df <- df[order(df$granted), , drop = FALSE]
  df <- df[!duplicated(df$gkey), , drop = FALSE]

  others <- setdiff(seq.int(GRANT_PACE_FIRST, open - 1L), cur)
  others <- others[others %in% df$term_yyyy]
  if (!length(others) || !(cur %in% df$term_yyyy)) return(NULL)

  start <- as.Date(sprintf("%d-01-01", cur))
  end_date <- as.Date(sprintf("%d-03-31", cur + 1L))
  end_day <- as.integer(end_date - start)
  done <- as_of > end_date
  today <- if (done) end_day else max(0L, min(end_day, as.integer(as_of - start)))

  terms <- lapply(setNames(c(others, cur), c(others, cur)), function(y) {
    s_y <- as.Date(sprintf("%d-01-01", y))
    e_y <- as.integer(as.Date(sprintf("%d-03-31", y + 1L)) - s_y)
    ds <- df$granted[df$term_yyyy == y]
    sort(pmax(0L, pmin(e_y, as.integer(ds - s_y))))
  })
  .gp_view(terms, cur, others, start, end_day, today, done, as_of, mode = "argued")
}

# The panel's HTML for the window of `term` (a four-digit year), or "" when the
# Term is before GRANT_PACE_FIRST, not yet open, has granted nothing, or has no
# other Term to compare with. When `gn` (Granted & Noted List) is supplied, the
# panel carries a toggle between (a) grants ordered in the Term's Aug-Jul window
# and (b) cases granted for argument in the Term (Jan YYYY - Mar YYYY+1).
grant_pace_panel <- function(grants, term = grant_window(as_of), as_of = Sys.Date(), gn = NULL) {
  open <- grant_window(as_of)
  cur <- as.integer(term)
  if (cur < GRANT_PACE_FIRST || cur > open) return("")
  done <- cur < open
  start <- as.Date(sprintf("%d-08-01", cur))
  end_day <- 364L                                    # 31 July (30 July in a leap window)
  today <- if (done) end_day else as.integer(as_of - start)
  w <- grant_window(grants$date)
  day <- as.integer(grants$date - as.Date(sprintf("%d-08-01", w)))
  others <- setdiff(seq.int(GRANT_PACE_FIRST, open - 1L), cur)
  keep <- w %in% c(others, cur) & day <= end_day & grants$date <= as_of
  if (!length(others) || !any(w[keep] == cur)) return("")
  terms <- lapply(setNames(c(others, cur), c(others, cur)), function(y) sort(day[keep & w == y]))

  v_arg <- .gp_argued_view(gn, grants, cur, open, as_of)
  has_arg <- !is.null(v_arg)
  v_win <- .gp_view(terms, cur, others, start, end_day, today, done, as_of, mode = "window", has_toggle = has_arg)

  payload <- list(active = "window", views = c(list(window = v_win), if (has_arg) list(argued = v_arg)))
  data <- jsonlite::toJSON(payload, auto_unbox = TRUE)

  toggle_html <- if (has_arg) paste0(
    "<div class='gp-mode' id='gp-mode' role='group' aria-label='Choose what to count'>",
    "<button type='button' data-gp='window' aria-pressed='true'>Granted in OT", cur, "</button>",
    "<button type='button' data-gp='argued' aria-pressed='false'>Argued in OT", cur, "</button>",
    "</div>") else ""

  paste0(
    "<section class='jx gpace' id='grants' aria-labelledby='gp-h'>",
    "<style>", fill_palette(GRANT_PACE_CSS), "</style>",
    "<h2 id='gp-h'>The grant pace <span class='tag'>Order lists &amp; dockets</span></h2>",
    toggle_html,
    "<p class='gp-sum' id='gp-sum'>", v_win$summary, "</p>",
    "<div class='gp-key' id='gp-key'>", v_win$key, "</div>",
    "<div class='gp-chart' id='gp-chart'><div class='gp-tip' id='gp-tip' hidden></div></div>",
    "<details class='gp-tbl'><summary>The counts, Term by Term</summary><table>",
    "<thead id='gp-thead'>", v_win$thead, "</thead><tbody id='gp-tbody'>", v_win$rows, "</tbody></table></details>",
    "<p class='gp-note' id='gp-note'>", v_win$note, "</p>",
    "<script>var GRANT_PACE=", data, ";</script><script>", GRANT_PACE_JS, "</script>",
    "</section>")
}

GRANT_PACE_CSS <- "
.gpace{max-width:52rem}
.gp-mode{display:flex;flex-wrap:wrap;gap:.4rem;margin:0 0 .85rem}
.gp-mode button{font-family:system-ui,-apple-system,'Segoe UI',Roboto,sans-serif;font-size:.8rem;
  padding:.35rem .8rem;border:1px solid var(--rule);background:var(--panel);color:var(--ink-soft);
  border-radius:999px;cursor:pointer}
.gp-mode button:hover{border-color:var(--faint);color:var(--ink)}
.gp-mode button[aria-pressed=true]{background:var(--ink);color:var(--paper);border-color:var(--ink)}
.gp-mode button:focus-visible{outline:2px solid var(--accent);outline-offset:2px}
.gp-sum{margin:0 0 .8rem;max-width:46rem;color:var(--ink-soft);line-height:1.5}
.gp-key{display:flex;flex-wrap:wrap;gap:.3rem 1.1rem;font-size:.84rem;color:var(--ink-soft);margin:0 0 .3rem}
.gp-key i{display:inline-block;width:1.3rem;height:0;vertical-align:.3rem;margin-right:.4rem;border-top:2.5px solid var(--accent)}
.gp-key i.gp-dash{border-top-style:dashed;border-top-width:2px}
.gp-key i.gp-band{height:.7rem;border:0;vertical-align:-.05rem;background:rgba(@accent:rgb@,.13)}
.gp-key i.gp-past{border-top:1.5px solid rgba(@faint:rgb@,.55)}
.gp-chart{position:relative}
.gp-chart svg{display:block;width:100%;height:auto;overflow:visible}
.gp-chart .gp-bandfill{fill:rgba(@accent:rgb@,.13);stroke:none}
.gp-chart svg text{font-family:'Newsreader',Georgia,serif;fill:var(--faint);font-size:12px}
.gp-tip{position:absolute;pointer-events:none;background:var(--panel);border:1px solid var(--rule);
  box-shadow:0 6px 18px rgba(@ink:rgb@,.12);padding:.5rem .65rem;font-size:.82rem;line-height:1.35;min-width:10rem;z-index:5}
.gp-tip b{display:block;margin:0 0 .3rem}
.gp-tip table{border-collapse:collapse;width:100%}
.gp-tip td{padding:0;font-variant-numeric:tabular-nums}
.gp-tip td+td{text-align:right;padding-left:.8rem}
.gp-tip tr.gp-cur td{color:var(--accent);font-weight:600}
.gp-tip .gp-r{color:var(--faint);font-size:.76rem;margin-top:.25rem}
.gp-tbl{margin:.6rem 0 0;font-size:.9rem}
.gp-tbl summary{color:var(--accent);cursor:pointer;font-style:italic}
.gp-tbl table{border-collapse:collapse;margin:.5rem 0 0;font-variant-numeric:tabular-nums}
.gp-tbl th{font-weight:600;font-size:.72rem;letter-spacing:.12em;text-transform:uppercase;color:var(--faint);text-align:right;padding:.3rem .7rem;border-bottom:1px solid var(--ink)}
.gp-tbl td{text-align:right;padding:.3rem .7rem;border-bottom:1px solid var(--rule)}
.gp-tbl th:first-child,.gp-tbl td:first-child{text-align:left;padding-left:0}
.gp-tbl tr.gp-cur td{color:var(--accent);font-weight:600}
.gp-note{font-size:.84rem;font-style:italic;color:var(--faint);margin:.7rem 0 0;max-width:46rem}
"

# Drawn in the browser so the chart can size its text to the column (an SVG
# scaled down to a phone shrinks 12px labels to 5px). Plain ES5-ish, no library.
GRANT_PACE_JS <- r"---(
(function () {
  var P = window.GRANT_PACE, box = document.getElementById('gp-chart'), tip = document.getElementById('gp-tip');
  if (!P || !box) return;
  var VIEWS = P.views || { window: P };
  var active = P.active || 'window';
  if (!VIEWS[active]) active = Object.keys(VIEWS)[0];
  var NS = 'http://www.w3.org/2000/svg';
  var MON = ['Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec'];
  var svg;
  function el(n, a, p) { var e = document.createElementNS(NS, n); for (var k in a) e.setAttribute(k, a[k]); if (p) p.appendChild(e); return e; }
  function draw() {
    var G = VIEWS[active];
    if (!G) return;
    if (svg) svg.remove();
    tip.hidden = true;
    var T = G.terms, CUR = G.cur, TODAY = G.today, END = G.end, DONE = !!G.done;
    var past = Object.keys(T).filter(function (y) { return y !== CUR; });
    var start = new Date(G.start + 'T00:00:00Z');
    var startMo = typeof G.startMonth === 'number' ? G.startMonth : 7;
    var nMo = typeof G.nMonths === 'number' ? G.nMonths : 12;
    function cum(y, d) { var n = 0, a = T[y]; for (var i = 0; i < a.length && a[i] <= d; i++) n++; return n; }
    var now = cum(CUR, TODAY);
    function proj(d) {
      var inc = past.map(function (y) { return cum(y, d) - cum(y, TODAY); });
      return { mean: now + inc.reduce(function (a, b) { return a + b; }, 0) / inc.length,
               lo: now + Math.min.apply(null, inc), hi: now + Math.max.apply(null, inc) };
    }
    function fmt(d) {
      var dt = new Date(start.getTime() + d * 864e5);
      var opt = { month: 'short', day: 'numeric', timeZone: 'UTC' };
      if (nMo > 12 && dt.getUTCMonth() < 3) opt.year = 'numeric';
      return dt.toLocaleDateString('en-US', opt);
    }
    var ymax = 10 * Math.ceil(Math.max.apply(null, Object.keys(T).map(function (y) { return T[y].length; }).concat(DONE ? [] : [proj(END).hi])) / 10);
    if (ymax < 20) ymax = 20;
    var W = Math.max(300, box.clientWidth), narrow = W < 560, H = Math.round(narrow ? W * 0.9 : W * 0.5);
    var M = { t: 14, r: narrow ? 46 : 60, b: 28, l: 30 };
    function X(d) { return M.l + (W - M.l - M.r) * d / END; }
    function Y(v) { return H - M.b - (H - M.t - M.b) * v / ymax; }
    var labelWhat = G.mode === 'argued' ? 'Cumulative cases granted for argument in OT' : 'Cumulative cert grants by day of the Term: OT';
    svg = el('svg', { viewBox: '0 0 ' + W + ' ' + H, role: 'img',
      'aria-label': labelWhat + CUR + ' against the other Terms, OT' + past[0] + ' to OT' + past[past.length - 1] + '.' });
    box.insertBefore(svg, tip);
    for (var v = 0; v <= ymax; v += 10) {
      el('line', { x1: M.l, x2: W - M.r, y1: Y(v), y2: Y(v), stroke: 'var(--rule)', 'stroke-opacity': .6, 'stroke-width': 1 }, svg);
      if (v % 20 === 0) el('text', { x: M.l - 7, y: Y(v) + 4, 'text-anchor': 'end' }, svg).textContent = v;
    }
    var stepMo = nMo > 12 ? (narrow ? 3 : 2) : (narrow ? 2 : 1);
    for (var i = 0; i < nMo; i++) {
      var d = Math.round((Date.UTC(start.getUTCFullYear(), startMo + i, 1) - start) / 864e5);
      el('line', { x1: X(d), x2: X(d), y1: H - M.b, y2: H - M.b + 4, stroke: 'var(--rule)' }, svg);
      if (i % stepMo === 0) {
        var mi = (startMo + i) % 12;
        var labM = MON[mi];
        if (nMo > 12 && mi === 0) labM = i === 0 ? "Jan \u2019" + CUR.slice(2) : "Jan \u2019" + String(Number(CUR) + 1).slice(2);
        el('text', { x: X(d) + 2, y: H - M.b + 17 }, svg).textContent = labM;
      }
    }
    el('line', { x1: M.l, x2: W - M.r, y1: Y(0), y2: Y(0), stroke: 'var(--faint)' }, svg);
    var up = '', dn = '', mean = '';
    if (!DONE) for (var d = TODAY; d <= END; d++) { var p = proj(d), c = d === TODAY ? 'M' : 'L';
      up += c + X(d) + ',' + Y(p.hi); dn = 'L' + X(d) + ',' + Y(p.lo) + dn; mean += c + X(d) + ',' + Y(p.mean); }
    if (!DONE) el('path', { d: up + dn + 'Z', 'class': 'gp-bandfill' }, svg);
    function step(y, upTo) { var s = 'M' + X(0) + ',' + Y(0), n = 0;
      T[y].forEach(function (dd) { if (dd <= upTo) s += 'H' + X(dd) + 'V' + Y(++n); });
      return s + 'H' + X(upTo); }
    past.forEach(function (y) { el('path', { d: step(y, END), fill: 'none', stroke: 'var(--faint)', 'stroke-opacity': .55, 'stroke-width': 1.5 }, svg); });
    if (!DONE) el('path', { d: mean, fill: 'none', stroke: 'var(--accent)', 'stroke-width': 2, 'stroke-dasharray': '5 4' }, svg);
    el('path', { d: step(CUR, TODAY), fill: 'none', stroke: 'var(--accent)', 'stroke-width': 2.75 }, svg);
    el('circle', { cx: X(TODAY), cy: Y(now), r: 4.5, fill: 'var(--accent)', stroke: 'var(--paper)', 'stroke-width': 2 }, svg);
    if (!DONE) {
      var nearRight = X(TODAY) > W - M.r - 85;
      var lab = el('text', { x: nearRight ? X(TODAY) - 9 : X(TODAY) + 9, y: Y(now) + 4, 'text-anchor': nearRight ? 'end' : 'start' }, svg);
      lab.textContent = 'OT' + CUR + ' · ' + now; lab.style.fill = 'var(--accent)'; lab.style.fontWeight = 600;
    }
    var ends = past.map(function (y) { return { t: 'OT' + y.slice(2) + ' ' + T[y].length, y: Y(T[y].length) }; });
    if (DONE) ends.push({ t: 'OT' + CUR.slice(2) + ' ' + now, y: Y(now), acc: true });
    else { var pe = proj(END); ends.push({ t: '≈' + Math.round(pe.mean), y: Y(pe.mean), acc: true }); }
    ends.sort(function (a, b) { return a.y - b.y; });
    for (var k = 0; k < 30; k++) for (var j = 1; j < ends.length; j++) {
      var gap = ends[j].y - ends[j - 1].y; if (gap < 13) { var s = (13 - gap) / 2; ends[j].y += s; ends[j - 1].y -= s; } }
    ends.forEach(function (e) { var t = el('text', { x: X(END) + 6, y: e.y + 4 }, svg); t.textContent = e.t;
      if (e.acc) { t.style.fill = 'var(--accent)'; t.style.fontWeight = 600; } });
    if (!DONE) {
      el('line', { x1: X(TODAY), x2: X(TODAY), y1: M.t, y2: H - M.b, stroke: 'var(--rule)', 'stroke-dasharray': '2 3' }, svg);
      var nearR2 = X(TODAY) > W - M.r - 80;
      el('text', { x: nearR2 ? X(TODAY) - 4 : X(TODAY) + 4, y: M.t + 10, 'text-anchor': nearR2 ? 'end' : 'start' }, svg).textContent = G.asOf;
    }
    var cross = el('line', { y1: M.t, y2: H - M.b, stroke: 'var(--faint)', visibility: 'hidden' }, svg);
    var hit = el('rect', { x: M.l, y: M.t, width: W - M.l - M.r, height: H - M.t - M.b, fill: 'transparent' }, svg);
    function move(ev) {
      var r = svg.getBoundingClientRect(), px = (ev.clientX - r.left) * W / r.width;
      var d = Math.max(0, Math.min(END, Math.round((px - M.l) / (W - M.l - M.r) * END)));
      cross.setAttribute('x1', X(d)); cross.setAttribute('x2', X(d)); cross.setAttribute('visibility', 'visible');
      var rows = past.map(function (y) { return [y, cum(y, d)]; }).sort(function (a, b) { return b[1] - a[1]; });
      var p = DONE ? null : proj(d), head = d <= TODAY ? '<tr class="gp-cur"><td>OT' + CUR + '</td><td>' + cum(CUR, d) + '</td></tr>'
        : '<tr class="gp-cur"><td>OT' + CUR + ', projected</td><td>≈ ' + Math.round(p.mean) + '</td></tr>';
      tip.innerHTML = '<b>' + fmt(d) + '</b><table>' + head + rows.map(function (rw) { return '<tr><td>OT' + rw[0] + '</td><td>' + rw[1] + '</td></tr>'; }).join('') +
        '</table>' + (d > TODAY ? '<div class="gp-r">Projected range ' + p.lo + '–' + p.hi + '</div>' : '');
      tip.hidden = false;
      var bx = box.getBoundingClientRect(), tw = tip.offsetWidth, left = ev.clientX - bx.left + 14;
      if (left + tw > bx.width) left = ev.clientX - bx.left - tw - 14;
      tip.style.left = Math.max(0, left) + 'px'; tip.style.top = Math.max(0, ev.clientY - bx.top - 40) + 'px';
    }
    hit.addEventListener('pointermove', move); hit.addEventListener('pointerdown', move);
    hit.addEventListener('pointerleave', function () { tip.hidden = true; cross.setAttribute('visibility', 'hidden'); });
  }
  function setMode(m) {
    if (!VIEWS[m]) return;
    active = m;
    var G = VIEWS[active];
    var sum = document.getElementById('gp-sum'), key = document.getElementById('gp-key'),
        th = document.getElementById('gp-thead'), tb = document.getElementById('gp-tbody'),
        note = document.getElementById('gp-note');
    if (sum) sum.innerHTML = G.summary;
    if (key) key.innerHTML = G.key;
    if (th) th.innerHTML = G.thead;
    if (tb) tb.innerHTML = G.rows;
    if (note) note.innerHTML = G.note;
    var bar = document.getElementById('gp-mode');
    if (bar) bar.querySelectorAll('button').forEach(function (b) { b.setAttribute('aria-pressed', b.getAttribute('data-gp') === active ? 'true' : 'false'); });
    draw();
  }
  var bar = document.getElementById('gp-mode');
  if (bar) bar.addEventListener('click', function (ev) {
    var b = ev.target.closest ? ev.target.closest('button[data-gp]') : ev.target;
    var m = b && b.getAttribute('data-gp');
    if (m && m !== active) setMode(m);
  });
  draw();
  var rt; window.addEventListener('resize', function () { clearTimeout(rt); rt = setTimeout(draw, 120); });
})();
)---"
