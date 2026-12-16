# site_decisions.R -------------------------------------------------------------
# "Recent decisions": the cases the Court has most recently decided by written
# opinion, for the landing page. Argued or not. Spec and the measurements behind
# every rule here: docs/recent-decisions.md.
#
# WHY THIS IS A FILE ON DISK AND NOT A COMPUTATION.
#
# Same gap as site_calendar.R. The landing page is written by the daily, which
# fetches the trailing ~50 dockets of each bucket -- 5 days of paid filings, 12
# of applications. An argued case is decided months after filing, an emergency
# application a median 25 days after, a summary reversal a median 66. The daily's
# own fetch sees essentially none of them. So the weekly conferences run, which
# fetches the current and prior Terms in full, writes a manifest as it renders
# the Navigator, and the daily reads it. Staleness is handled at READ time by a
# date window, so a manifest written Monday still renders correctly on Sunday.
#
# The weekly run also writes a WATCH LIST: the dockets that could produce an
# opinion soon (argued and undecided; applications referred to the Court and not
# yet disposed of). The daily fetches those by name -- a few dozen requests at
# most -- and writes its own manifest beside the weekly one, so a Thursday
# opinion is on the page Thursday rather than the following Monday.
#
# THREE KINDS, ONE TEST.
#
#   argued       a merits grant decided after oral argument
#   application  an NNA### docket decided by the Court with a written opinion
#   summary      a petition granted and the judgment below reversed or vacated
#                in the same order, with a per curiam opinion, no argument
#
# The obvious test -- "the entry links a supremecourt.gov/opinions/ PDF" -- is
# wrong in both directions, measured over OT24-25 (10,614 dockets):
#
#   * NOT SUFFICIENT. Dissents from denial and statements respecting denial link
#     the same NNpdf/ directory as merits opinions: 18 of 31 unargued cert
#     dockets with an opinion link were denials with a separate writing.
#   * NOT NECESSARY. Of 37 applications whose entry carries an opinion marker,
#     4 link the PDF. The Court writes the per curiam INTO the docket entry, or
#     flags it "(Detached Opinion)".
#
# So the test reads the entry text, with the anchors stripped first: the JSON
# embeds <a href> around the word "Opinion", so the raw text of 26A203 reads
# "<a ...>Opinion</a> per curiam" and a literal phrase match misses it. The URL
# comes from that anchor -- the entry's Links[] array is empty for opinion PDFs.
# And when there is no anchor either (26A274), from the Court's opinion
# listings: see "the Court's opinion listings" below.

suppressPackageStartupMessages({ library(jsonlite); library(stringr) })

`%||%` <- function(a, b) if (is.null(a)) b else a

# The grammars this module leans on are audited elsewhere and are NOT duplicated
# here: classify_argument() (argument_nav.R), classify_application_events()
# (docket_page.R), classify_petition_events() + funnel_case_type() (cert_funnel.R),
# JUDGMENT_RX (counsel_table.R), strip_caption_roles() (page_style.R). Sourced by
# name because every entry point that relied on transitive sourcing in this repo
# has eventually lost a feature to it silently.
local({
  f <- function(x) if (file.exists(file.path("R", x))) file.path("R", x) else x
  need <- function(sym, file) if (!exists(sym) && file.exists(f(file)))
    sys.source(f(file), envir = globalenv())
  need("classify_petition_events",     "cert_funnel.R")
  need("classify_argument",            "argument_nav.R")
  need("classify_application_events",  "docket_page.R")
  need("JUDGMENT_RX",                  "counsel_table.R")
  need("strip_caption_roles",          "page_style.R")
})

DECISION_KINDS <- c("argued", "application", "summary")
DECIDED_FILE <- "decided.json"
WATCH_FILE   <- "watch.json"

# How far back the WRITER keeps rows. The reader applies its own, shorter window.
DECIDED_KEEP_DAYS <- 90L

# ---- the marker test ----------------------------------------------------------

# The Court's own opinion. "per curiam" is guarded against the citation form --
# 25A347 denies a stay and cites "Calderon v. Moore, 518 U. S. 149 (1996) (per
# curiam)", which is a case about someone else's opinion.
.DEC_COURT_RX <- regex(paste0(
  "opinion per curiam|(?<![(\\[])per curiam|delivered the opinion|",
  "announced the judgment|opinion of the court"), ignore_case = TRUE)
# A separate writing is present (dissent, concurrence, statement).
# Both of the Clerk's verb forms: "Justice Kagan, dissenting." and "Justice
# Kagan ... dissents." / "Justice Kavanaugh concurs." (25A11).
.DEC_SEPARATE_RX <- regex("dissent|concurr|concurs|statement of (the chief )?justice|respecting the denial",
                          ignore_case = TRUE)
# A GVR "for further consideration in light of" is an order, not an opinion,
# even when a Justice dissents from it in writing (25-273).
.DEC_GVR_RX <- regex("for further consideration in light of", ignore_case = TRUE)
# Slip-opinion URL, from the anchor in the RAW entry text.
.DEC_URL_RX <- "href\\s*=\\s*['\"]([^'\"]*supremecourt\\.gov/opinions/[^'\"]+)['\"]"

.strip_tags <- function(x) str_squish(str_remove_all(x, "<[^>]+>"))

.opinion_url <- function(raw) {
  m <- str_match(paste(raw, collapse = " "), .DEC_URL_RX)[1, 2]
  if (is.na(m)) NA_character_ else m
}

# Does this disposition entry carry an opinion OF THE COURT?
#   * the Court's marker is present                          -> yes
#   * no marker, a PDF is linked, and no separate writing     -> yes: the per
#     curiam is written inline (25A11: "The application is squarely controlled
#     by Trump v. Wilcox ...")
#   * no marker, a PDF is linked, and a separate writing      -> no: an order with
#     a dissent attached, which is most of the emergency docket
#   * nothing                                                 -> no
.is_court_opinion <- function(stripped, url) {
  s <- paste(stripped, collapse = " ")
  if (str_detect(s, .DEC_COURT_RX)) return(TRUE)
  !is.na(url) && !str_detect(s, .DEC_SEPARATE_RX)
}

# Does the entry carry a WRITTEN separate opinion -- not the Court's, a
# Justice's? "Justice Kavanaugh, concurring. (Detached Opinion) Justice Alito,
# joined by Justice Thomas, dissenting. (Detached Opinion)" (26A305) is one;
# "Justice Alito would deny the application" is not, and neither is a bare
# "Justice Sotomayor, dissenting." with nothing filed. The Clerk marks a filed
# writing with "(Detached Opinion)" or an anchor into /opinions/, and the test
# asks for one of those beside the writing word. An application decided this
# way is on the panel since 2026-09-14: the Court's own reasoning may be two
# sentences of the order, but the writings are the opinions of the day.
.DEC_DETACHED_RX <- regex("\\(\\s*Detached Opinion\\s*\\)", ignore_case = TRUE)
.has_separate_opinion <- function(stripped, url) {
  s <- paste(stripped, collapse = " ")
  str_detect(s, .DEC_SEPARATE_RX) && (str_detect(s, .DEC_DETACHED_RX) || !is.na(url))
}

# The separate writings named in an application's disposition entry, as one
# line in the Granted & Noted phrase style: "Kavanaugh concurring; Alito, joined
# by Thomas, dissenting". The Clerk's forms are "Justice X, concurring.",
# "Justice X, joined by Justice Y and Justice Z, dissenting.", "Justice X, with
# whom Justice Y joins, dissenting in part." and "The Chief Justice, ...". The
# kind phrase is kept whole up to its period ("concurring in the judgment",
# "dissenting from the denial of the application"). NA when none.
.APP_WHO_RX <- "(?:[Tt]he Chief Justice|Justice [A-Z][A-Za-z'\u2019-]+)"
# The Clerk occasionally types "which whom" for "with whom" (26A458, Dec 15 2026).
.APP_WRITING_RX <- paste0(
  "(", .APP_WHO_RX, ")",
  "(?:, (?:joined by|w(?:ith|hich) whom) ((?:", .APP_WHO_RX, "(?:, | and |, and )?)+?)(?: joins?)?)?",
  ",? ((?:concurring|dissenting|concurs|dissents)[^.()]*?)\\.")
.app_writings <- function(stripped) {
  s <- paste(stripped, collapse = " ")
  m <- str_match_all(s, .APP_WRITING_RX)[[1]]
  if (!nrow(m)) return(NA_character_)
  name <- function(x) if (str_detect(x, regex("chief justice", ignore_case = TRUE))) "Roberts, C.J."
                      else str_remove(x, "^Justice ")
  parts <- vapply(seq_len(nrow(m)), function(i) {
    lead <- name(m[i, 2])
    joiners <- if (is.na(m[i, 3])) character() else
      vapply(str_extract_all(m[i, 3], .APP_WHO_RX)[[1]], name, character(1))
    join <- if (!length(joiners)) "" else paste0(", joined by ",
      if (length(joiners) == 1) joiners else
        paste(paste(head(joiners, -1), collapse = ", "), "and", tail(joiners, 1)), ",")
    # One participle form for both of the Clerk's phrasings.
    kind <- str_replace(str_squish(m[i, 4]), "^(concur|dissent)s\\b", "\\1ing")
    kind <- str_replace(kind, "^concuring", "concurring")
    paste0(lead, join, " ", kind)
  }, character(1))
  paste(unique(parts), collapse = "; ")
}

# The writings' own PDFs, from the entry's RAW text: the Clerk anchors the
# word "Opinion" inside each "(Detached Opinion)" marker -- 25A11 carries
# "...25a11_2cp3.pdf" on the concurrence and "...#page=3" on the dissent --
# so the anchors fall in the writings' order and pair with them one to one.
# "Writer <url>" per line, or NA when the counts disagree or there are none;
# the listing (.writing_urls) fills what this leaves.
.app_writing_urls <- function(raw, writings) {
  if (is.na(writings) || !nzchar(writings)) return(NA_character_)
  urls <- str_match_all(paste(raw, collapse = " "),
                        regex("Detached\\s*<a[^>]*href\\s*=\\s*['\"]([^'\"]+)['\"]", ignore_case = TRUE))[[1]]
  if (!nrow(urls)) return(NA_character_)
  writers <- str_remove(strsplit(writings, "; ", fixed = TRUE)[[1]], ",? (joined by|concurring|dissenting).*$")
  if (length(writers) != nrow(urls)) return(NA_character_)
  paste(paste(writers, urls[, 2]), collapse = "\n")
}

# "Kagan" / "Roberts, C.J." / "Per Curiam" / NA. Same shape classify_argument()
# publishes, so the two cannot name one author two ways.
.decision_author <- function(stripped) {
  s <- paste(stripped, collapse = " ")
  am <- str_match(s, "([A-Z][A-Za-z'\u2019]+), ((?:C\\. )?J)\\.,.{0,120}?(?:delivered|announced)")
  if (!is.na(am[1, 2]))
    return(if (str_detect(am[1, 3], "C")) paste0(am[1, 2], ", C.J.") else am[1, 2])
  if (str_detect(s, regex("the chief justice delivered", ignore_case = TRUE)))
    return("Roberts, C.J.")
  if (str_detect(s, regex("opinion per curiam|(?<![(\\[])per curiam", ignore_case = TRUE)))
    return("Per Curiam")
  NA_character_
}

# The operative merits judgment as a short label, from the audited grammar.
.judgment_label <- function(stripped) {
  s <- paste(stripped, collapse = " ")
  m <- str_match(s, JUDGMENT_RX)[1, 1]
  if (is.na(m)) return(NA_character_)
  verb <- str_extract(tolower(m), "affirmed|reversed|vacated|appeal\\s+dismissed|improvidently granted")
  lab <- switch(verb,
    "affirmed" = "Affirmed", "reversed" = "Reversed", "vacated" = "Vacated",
    "improvidently granted" = "Dismissed as improvidently granted",
    if (!is.na(verb) && str_detect(verb, "appeal")) "Appeal dismissed" else NA_character_)
  if (is.na(lab)) return(NA_character_)
  if (str_detect(s, regex("in part", ignore_case = TRUE)) && lab %in% c("Affirmed", "Reversed", "Vacated"))
    lab <- paste(lab, "in part")
  if (str_detect(s, regex("\\bremanded\\b", ignore_case = TRUE)) && lab %in% c("Affirmed", "Reversed", "Vacated"))
    lab <- paste(lab, "and remanded")
  lab
}

# An application's disposition as a short label, from the docket page's outcome.
.application_label <- function(outcome, stripped) {
  s <- paste(stripped, collapse = " ")
  moot <- str_detect(s, regex("as moot", ignore_case = TRUE))
  switch(outcome,
    "granted"   = "Granted",
    "partial"   = "Granted in part",
    "denied"    = if (moot) "Denied as moot" else "Denied",
    "dismissed" = "Dismissed",
    NA_character_)
}

# ---- the Court's opinion listings: a failsafe for the URL --------------------
#
# The URL above comes from the anchor the Clerk embeds in the docket entry, and
# the Clerk does not always embed one. 26A274 (NRCC v. Brown, 4 Sep 2026) was
# granted "Opinion per curiam. Detached Opinion." with no anchor and an empty
# Links[] -- while the Court's own listing at /opinions/slipopinion/25 already
# carried the PDF (R-71, "PC"). The docket entry marks the decision; the listing
# is where the file is. So a row that still has no URL after the entry and the
# same-day companions have been read looks itself up in the listings for its
# Term: slip opinions (argued cases AND the emergency-docket per curiams) and
# opinions relating to orders (summary reversals issued with an orders list).
#
# Two pages per Term, fetched only when a row needs one, through the paced
# fetcher when it is loaded. Never fatal: a failed lookup is a row without a
# link, which is what it was before.
OPINION_LISTING_URL <- "https://www.supremecourt.gov/opinions/%s/%s"
OPINION_LISTING_KINDS <- c("slipopinion", "relatingtoorders")
# The slip opinions also come as RSS, back to OT17, and the feed is the better
# source: the caption and docket in the title, the author or "per curiam", the
# PDF, and -- as the description -- the Reporter's one-paragraph statement of
# the holding, which the HTML table does not carry. The HTML page stays as the
# fallback for the slip opinions and the only source for opinions relating to
# orders, which have no feed.
OPINION_RSS_URL <- "https://www.supremecourt.gov/rss/slipopinion_rss.aspx?TYear=%s"
OPINION_INCHAMBERS_URL <- "https://www.supremecourt.gov/opinions/in-chambers.aspx"

.listing_df <- function(dkt = character(), date = as.Date(character()), url = character(),
                        holding = rep(NA_character_, length(dkt)), author = rep(NA_character_, length(dkt)),
                        kind = rep(NA_character_, length(dkt)))
  data.frame(dkt = dkt, date = as.Date(date), url = url, holding = holding, author = author,
             kind = as.character(kind), stringsAsFactors = FALSE)

# One slip-opinion RSS feed -> (dkt, date, url, holding, author). An item:
#   <title><![CDATA[National Republican Congressional Committee v. Brown (26A274) - (per curiam) ]]></title>
#   <description><![CDATA[Because the Fourth Circuit likely lacked ... is granted. ]]></description>
#   <link>http://www.supremecourt.gov/opinions/25pdf/26a274_l537.pdf</link>
#   <pubDate>Fri, 04 Sep 2026 15:16:53 EDT</pubDate>
#   <category>Unsigned Per Curiam Opinion</category>  <category>609 U. S., Part 2</category>
# A signed opinion's author is a category ("Justice Brett M. Kavanaugh"; "Chief
# Justice John G. Roberts, Jr."), reduced to the surname form the docket rows
# use. Links come as http:// and, occasionally, root-relative.
.parse_slip_rss <- function(xml) {
  blocks <- str_match_all(xml, regex("<item>(.*?)</item>", dotall = TRUE))[[1]][, 2]
  if (!length(blocks)) return(.listing_df())
  field <- function(b, tag) {
    m <- str_match(b, regex(paste0("<", tag, ">(.*?)</", tag, ">"), dotall = TRUE))[1, 2]
    if (is.na(m)) return(NA_character_)
    str_squish(.strip_tags(str_remove_all(m, "<!\\[CDATA\\[|\\]\\]>")))
  }
  rows <- lapply(blocks, function(b) {
    title <- field(b, "title"); link <- field(b, "link"); pub <- field(b, "pubDate")
    if (is.na(title) || is.na(link)) return(NULL)
    # A revision's "_diff_" PDF (the marked-up changes) is not the opinion.
    if (str_detect(link, "_diff_")) return(NULL)
    dk <- unlist(str_extract_all(title, "\\d{2}[-A]\\d{1,5}|\\d{1,4}, Orig\\."))
    dk <- str_replace(dk, "^(\\d{1,4}), Orig\\.$", "22O\\1")
    if (!length(dk)) return(NULL)
    url <- str_replace(link, "^http://", "https://")
    if (str_starts(url, "/")) url <- paste0("https://www.supremecourt.gov", url)
    d <- suppressWarnings(lubridate::dmy(str_extract(pub %||% "", "\\d{1,2} [A-Za-z]{3} \\d{4}")))
    cats <- str_match_all(b, regex("<category>(.*?)</category>", dotall = TRUE))[[1]][, 2]
    cats <- str_squish(str_remove_all(cats, "<!\\[CDATA\\[|\\]\\]>"))
    author <- NA_character_
    if (any(str_detect(cats, regex("per curiam", ignore_case = TRUE)))) author <- "Per Curiam"
    j <- str_match(cats, "^(Chief )?Justice (.+)$"); j <- j[!is.na(j[, 1]), , drop = FALSE]
    if (nrow(j)) {
      surname <- str_remove(str_squish(j[1, 3]), ",?\\s*(Jr|Sr|II|III)\\.?$")
      surname <- tail(str_split(surname, "\\s+")[[1]], 1)
      author <- if (!is.na(j[1, 2]) && nzchar(j[1, 2])) paste0(surname, ", C.J.") else surname
    }
    holding <- field(b, "description")
    if (!is.na(holding) && !nzchar(holding)) holding <- NA_character_
    .listing_df(dk, rep(d, length(dk)), rep(url, length(dk)), rep(holding, length(dk)), rep(author, length(dk)))
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) .listing_df() else do.call(rbind, rows)
}

# The Court files a decision under the Term it was decided in: OT25 runs from
# the first Monday in October 2025 until its successor opens, so a September
# 2026 decision is on the "25" page.
.listing_terms <- function(dates) {
  dates <- as.Date(dates); dates <- dates[!is.na(dates)]
  if (!length(dates)) return(character())
  y <- as.integer(format(dates, "%Y")) - as.integer(as.integer(format(dates, "%m")) < 10L)
  sprintf("%02d", unique(y) %% 100L)
}

# One listing page -> (dkt, date, url). Column positions are NOT relied on: the
# slip-opinion table leads with an "R-" column that the relating-to-orders table
# lacks. The docket cell is the one whose whole text is a docket number, and the
# PDF is whichever cell links one. An original action is listed as "141, Orig."
# and the docket API knows it as 22O141 (R/original_dockets.R), so the cell is
# rewritten to that form; a row without a PDF drops out.
# The initials the Court's opinion tables print in their author column,
# tallied over three Terms of the relating-to-orders page (2026-09-14): SS 40,
# A 28, T 24, KJ 20, NG 17, BK 11, EK 9, AB 2, R 1. Surnames in the form the
# rows use; the Chief takes the suffix, per curiam its own label.
OPINION_AUTHOR_CODES <- c(
  R = "Roberts, C.J.", T = "Thomas", A = "Alito", SS = "Sotomayor", EK = "Kagan",
  NG = "Gorsuch", BK = "Kavanaugh", AB = "Barrett", KJ = "Jackson", KBJ = "Jackson",
  PC = "Per Curiam", B = "Breyer", SB = "Breyer", G = "Ginsburg", RBG = "Ginsburg",
  K = "Kennedy", AK = "Kennedy")

.parse_opinion_listing <- function(html) {
  rows <- str_match_all(html, regex("<tr[^>]*>(.*?)</tr>", dotall = TRUE))[[1]][, 2]
  if (!length(rows)) return(.listing_df())
  one <- function(r) {
    tds <- str_match_all(r, regex("<td[^>]*>(.*?)</td>", dotall = TRUE))[[1]][, 2]
    if (length(tds) < 3) return(NULL)
    txt <- .strip_tags(tds)
    txt <- str_replace(txt, regex("^(\\d{1,4}),?\\s*Orig\\.?$", ignore_case = TRUE), "22O\\1")
    dk <- txt[str_detect(txt, paste0("^", .DOCKET_REF_RX, "$")) | str_detect(txt, "^\\d{2}O\\d+$")]
    # Keep a "#page=N" fragment: two writings in one PDF are two rows that
    # differ only by it (26A305, BK at page 1 and A at "#page=2"), and a
    # pattern that stopped at ".pdf" dropped the second row outright.
    # The first PDF link that is not a revision's "_diff_" file. When the Court
    # revises an opinion the row's link moves to the "_new_" file and a
    # "Revisions" link to the marked-up diff appears -- sometimes in the same
    # row, sometimes as a row of its own -- and neither may become the opinion.
    hrefs <- str_match_all(r, "href\\s*=\\s*['\"]([^'\"]+\\.pdf(?:#[^'\"]*)?)['\"]")[[1]][, 2]
    hrefs <- hrefs[!str_detect(hrefs, "_diff_")]
    href <- if (length(hrefs)) hrefs[1] else NA_character_
    if (!length(dk) || is.na(href)) return(NULL)
    if (str_starts(href, "/")) href <- paste0("https://www.supremecourt.gov", href)
    d <- suppressWarnings(lubridate::mdy(txt[str_detect(txt, "^\\d{1,2}/\\d{1,2}/\\d{2,4}$")]))
    # The author column: the Court's initials code ("BK", "SS", "PC"), which
    # is how a docket with two writings on one day (26A305: BK and A) tells
    # its PDFs apart. Unknown code -> NA, never a guess.
    code <- txt[str_detect(txt, "^[A-Z]{1,3}$")]
    author <- if (length(code)) unname(OPINION_AUTHOR_CODES[code[1]]) else NA_character_
    .listing_df(dk[1], if (length(d)) d[1] else as.Date(NA), href, author = author)
  }
  out <- do.call(rbind, lapply(rows, one))
  if (is.null(out)) .listing_df() else out
}

.fetch_listing_page <- function(url) {
  resp <- if (exists("scotus_perform") && exists("scotus_req"))
    scotus_perform(scotus_req(url))
  else
    httr2::req_perform(httr2::req_user_agent(httr2::request(url), "ceRt SCOTUS docketing dashboard (httr2)"))
  if (httr2::resp_status(resp) != 200L) stop("HTTP ", httr2::resp_status(resp))
  httr2::resp_body_string(resp)
}

# ---- is this URL really the opinion? -------------------------------------------
#
# A dead link does not announce itself with a status code. On 2026-08-31 the
# Court posted the 26A203 per curiam at /opinions/25pdf/_1bn2.pdf -- the docket
# missing from the filename -- and corrected it to 26a203_2b8e.pdf minutes later;
# anything that read the listing in that window kept a URL that does not work,
# and the site answers a missing PDF with a 200 and an HTML error page as often
# as with a 404. So the test is the file's first bytes: a PDF starts "%PDF".
#
#   TRUE   the bytes are a PDF
#   FALSE  a 404/410, or a 200 whose body is not a PDF: do not publish it
#   NA     could not tell -- a 403/429/5xx is Akamai throttling, not a missing
#          file, and a transport error says nothing; keep the URL
#
# No retries: a throttled check is "could not tell", not something to wait out.
# Memoised for the run, since a manifest names the same PDF on several rows.
.pdf_check_memo <- new.env(parent = emptyenv())
pdf_url_ok <- function(url) {
  if (is.na(url) || !nzchar(url)) return(NA)
  u <- sub("#.*$", "", url)
  if (exists(u, envir = .pdf_check_memo, inherits = FALSE)) return(get(u, envir = .pdf_check_memo))
  if (exists("scotus_pace")) scotus_pace()
  ua <- if (exists("UA")) get("UA") else "ceRt SCOTUS docketing dashboard (httr2)"
  resp <- tryCatch(
    httr2::request(u) |> httr2::req_user_agent(ua) |> httr2::req_headers(Range = "bytes=0-127") |>
      httr2::req_timeout(30) |> httr2::req_error(is_error = \(r) FALSE) |> httr2::req_perform(),
    error = function(e) NULL)
  ok <- if (is.null(resp)) NA else {
    st <- httr2::resp_status(resp)
    if (st %in% c(200L, 206L)) {
      b <- tryCatch(httr2::resp_body_raw(resp), error = function(e) raw())
      length(b) >= 4 && identical(b[1:4], charToRaw("%PDF"))
    } else if (st %in% c(404L, 410L)) FALSE else NA
  }
  assign(u, ok, envir = .pdf_check_memo)
  ok
}

# Drop every URL a row carries that pdf_url_ok() says is not a PDF -- the
# opinion link and the separate writings' -- so the row goes out without the
# link, and the next run (which rebuilds the manifest from scratch) tries again.
.verify_urls <- function(out) {
  if (!nrow(out)) return(out)
  bad <- 0L
  for (i in seq_len(nrow(out))) {
    u <- out$opinion_url[i]
    if (!is.na(u) && nzchar(u) && isFALSE(pdf_url_ok(u))) { out$opinion_url[i] <- NA_character_; bad <- bad + 1L }
    w <- out$writing_urls[i]
    if (!is.na(w) && nzchar(w)) {
      lines <- strsplit(w, "\n", fixed = TRUE)[[1]]
      keep <- vapply(lines, function(l) !isFALSE(pdf_url_ok(sub("^.* ", "", l))), logical(1))
      bad <- bad + sum(!keep)
      out$writing_urls[i] <- if (any(keep)) paste(lines[keep], collapse = "\n") else NA_character_
    }
  }
  if (bad) cat("Opinion links: withheld", bad, "URL(s) that did not serve a PDF; the next run retries\n")
  out
}

# Has the Court replaced this opinion's file? When a slip opinion is revised the
# listing's link moves to a new file -- "_new_" (25-365, Trump v. Barbara),
# "_new2_" for a second revision (23-1197), or the U.S. Reports reprint
# ("609us1r55_h315.pdf") once a volume's pages are set -- and anything measured
# from the old file (the Justices' lineups and word counts) is stale. Measured
# 2026-09-29: 11 cached OT25 opinions pointed at superseded files, and only one
# of them by "_new_", so the test is "the link changed", not a filename pattern.
# Slip-opinion files only (/opinions/NNpdf/): a Term moving from a preliminary
# print to its bound volume is the same text, and re-reading 1,100-page volumes
# for a whole Term would buy nothing.
slip_url_superseded <- function(old, new) {
  base <- function(u) if (is.null(u) || length(u) != 1 || is.na(u)) NA_character_
                      else sub("^http:", "https:", sub("#.*$", "", u))
  o <- base(old); n <- base(new)
  !is.na(o) && !is.na(n) && grepl("/opinions/\\d{2}pdf/", o) && grepl("/opinions/\\d{2}pdf/", n) && o != n
}

# Combine the slip-opinion RSS feed and HTML table for one Term. The feed
# carries the Reporter's one-paragraph holding and any companion dockets named
# in the title, while its pubDate moves forward whenever an opinion is revised
# or reprinted in a U.S. Reports preliminary print. The HTML table carries the
# authoritative decision date. Merge both: keep the table's decision date,
# enrich each row with the feed's holding/author, and append any feed-only
# docket (a companion or an opinion posted to RSS moments before the table).
.merge_slip_listing <- function(rss, tbl) {
  has_rss <- !is.null(rss) && nrow(rss) > 0
  has_tbl <- !is.null(tbl) && nrow(tbl) > 0
  if (!has_rss && !has_tbl) return(.listing_df())
  if (!has_tbl) { rss$kind <- rep("slipopinion", nrow(rss)); return(rss) }
  if (!has_rss) { tbl$kind <- rep("slipopinion", nrow(tbl)); return(tbl) }
  norm_u <- function(u) ifelse(is.na(u), "", sub("^http:", "https:", sub("#.*$", "", u)))
  out <- tbl
  out$kind <- rep("slipopinion", nrow(out))
  out_u <- norm_u(out$url)
  rss_u <- norm_u(rss$url)
  for (i in seq_len(nrow(out))) {
    j <- which(rss$dkt == out$dkt[i])
    if (!length(j)) next
    same_u <- j[nzchar(out_u[i]) & rss_u[j] == out_u[i]]
    k <- if (length(same_u)) same_u[1] else j[1]
    if ((is.na(out$holding[i]) || !nzchar(out$holding[i])) && !is.na(rss$holding[k]))
      out$holding[i] <- rss$holding[k]
    if ((is.na(out$author[i]) || !nzchar(out$author[i])) && !is.na(rss$author[k]))
      out$author[i] <- rss$author[k]
    if ((is.na(out$url[i]) || !nzchar(out$url[i])) && !is.na(rss$url[k]))
      out$url[i] <- rss$url[k]
  }
  extra <- rss[!(rss$dkt %in% out$dkt), , drop = FALSE]
  if (nrow(extra)) {
    extra$kind <- rep("slipopinion", nrow(extra))
    ex_u <- norm_u(extra$url)
    for (i in seq_len(nrow(extra))) {
      m <- which(nzchar(ex_u[i]) & out_u == ex_u[i] & !is.na(out$date))
      if (length(m)) extra$date[i] <- out$date[m[1]]
    }
    out <- rbind(out, extra)
  }
  out
}

#' The Court's opinion listings for `terms` ("25", "26"), as (dkt, date, url, holding, author, kind).
#' A page that cannot be fetched or parsed contributes nothing and says so.
fetch_opinion_listing <- function(terms, kinds = OPINION_LISTING_KINDS) {
  parts <- list()
  for (t in unique(terms)) for (k in kinds) {
    got <- NULL
    if (k == "slipopinion") {
      # Read both the feed (holdings, companion dockets) and the HTML table
      # (authoritative decision dates that do not drift on reprints).
      rss_url <- sprintf(OPINION_RSS_URL, t)
      rss <- tryCatch(.parse_slip_rss(.fetch_listing_page(rss_url)), error = function(e) {
        cat("Opinion feed", rss_url, "unavailable:", conditionMessage(e), "\n"); NULL
      })
      tbl_url <- sprintf(OPINION_LISTING_URL, k, t)
      tbl <- tryCatch(.parse_opinion_listing(.fetch_listing_page(tbl_url)), error = function(e) {
        cat("Opinion listing", tbl_url, "unavailable:", conditionMessage(e), "\n"); NULL
      })
      got <- .merge_slip_listing(rss, tbl)
    } else {
      url <- sprintf(OPINION_LISTING_URL, k, t)
      got <- tryCatch(.parse_opinion_listing(.fetch_listing_page(url)), error = function(e) {
        cat("Opinion listing", url, "unavailable:", conditionMessage(e), "\n"); NULL
      })
      if (!is.null(got) && nrow(got)) got$kind <- rep(k, nrow(got))
    }
    if (!is.null(got) && nrow(got)) parts[[length(parts) + 1L]] <- got
  }
  # In-chambers opinions: a single Justice's opinion on an application, on one
  # page for every Term (rare: Navarro v. United States, 23A843, is the newest
  # as of 2026-09-07). Same table shape as the other listings; one request.
  got <- tryCatch(.parse_opinion_listing(.fetch_listing_page(OPINION_INCHAMBERS_URL)), error = function(e) {
    cat("In-chambers listing unavailable:", conditionMessage(e), "\n"); NULL })
  if (!is.null(got) && nrow(got)) {
    got$kind <- rep("inchambers", nrow(got))
    parts[[length(parts) + 1L]] <- got
  }
  if (!length(parts)) return(.listing_df())
  do.call(rbind, parts)
}

# Fill the holding (and an author the docket did not name) from the listing,
# for every row the listing knows; same-day entry preferred. The docket entry
# never carries a holding, so this is the one field that comes only from here.
.listing_holdings <- function(out, listing) {
  if (is.null(listing) || !nrow(listing) || !("holding" %in% names(listing))) return(out)
  if (!("holding" %in% names(out))) out$holding <- rep(NA_character_, nrow(out))
  for (i in seq_len(nrow(out))) {
    j <- which(listing$dkt == out$dkt[i] & !is.na(listing$holding))
    if (!length(j)) next
    same <- j[!is.na(listing$date[j]) & listing$date[j] == out$date[i]]
    k <- if (length(same)) same[1] else j[1]
    if (is.na(out$holding[i]) || !nzchar(out$holding[i])) out$holding[i] <- listing$holding[k]
    if ((is.na(out$author[i]) || !nzchar(out$author[i])) && !is.na(listing$author[k])) out$author[i] <- listing$author[k]
  }
  out
}

# Fill the URL of every row that lacks one from the listing. A docket normally
# has one opinion per Term, but a same-day entry wins over any other, and the
# slip-opinion page (listed first) wins over relating-to-orders.
.listing_urls <- function(out, listing) {
  if (is.null(listing) || !nrow(listing)) return(out)
  court <- if ("court_opinion" %in% names(out)) !(out$court_opinion %in% FALSE) else rep(TRUE, nrow(out))
  has_w <- if ("writings" %in% names(out)) !is.na(out$writings) & nzchar(out$writings) else rep(FALSE, nrow(out))
  # A row without an opinion of the Court has nothing for this link to point
  # at when its separate writings parsed cleanly: the listing's same-day rows
  # are linked by name through .writing_urls() instead. When writings failed
  # to parse despite a detached-opinion marker (e.g. an unexpected Clerk typo),
  # fall back to the same-day listing URL rather than publishing no link.
  need <- which((court | !has_w) & (is.na(out$opinion_url) | !nzchar(out$opinion_url)))
  for (i in need) {
    j <- which(listing$dkt == out$dkt[i])
    if (!length(j)) next
    same <- j[!is.na(listing$date[j]) & listing$date[j] == out$date[i]]
    if (!length(same)) {
      if (!court[i]) next
      same <- j
    }
    # The Court's own PDF first (feed rows carry no code; the table's is
    # "PC"), so a per curiam with a concurrence beside it links the per curiam.
    own <- is.na(listing$author[same]) | listing$author[same] == "Per Curiam"
    out$opinion_url[i] <- listing$url[same[order(!own)][1]]
  }
  out
}

# For every application row, the PDFs of its separate writings from the
# listing's same-day rows, by author: "Kavanaugh <url>\nAlito <url>". The
# panel turns each writer's name in the writings line into a link. Rows
# without a writings line are left alone.
.writing_urls <- function(out, listing) {
  if (is.null(listing) || !nrow(listing) || !("author" %in% names(listing))) return(out)
  if (!("writing_urls" %in% names(out))) out$writing_urls <- rep(NA_character_, nrow(out))
  for (i in seq_len(nrow(out))) {
    if (!identical(out$kind[i], "application")) next
    # The entry's own anchors (.app_writing_urls) win; the listing fills the rest.
    if (!is.na(out$writing_urls[i]) && nzchar(out$writing_urls[i])) next
    w <- out$writings[i]
    if (is.na(w) || !nzchar(w)) next
    j <- which(listing$dkt == out$dkt[i] & !is.na(listing$date) & listing$date == out$date[i] &
               !is.na(listing$author) & listing$author != "Per Curiam")
    if (!length(j)) next
    # Only writers the line names: a listing row for a Justice the entry
    # does not mention is a mismatch, not a link.
    surname <- str_remove(listing$author[j], ",.*$")
    keep <- vapply(surname, function(s) str_detect(w, fixed(s)), logical(1))
    if (!any(keep)) next
    out$writing_urls[i] <- paste(paste(listing$author[j][keep], listing$url[j][keep]), collapse = "\n")
  }
  out
}

# ---- rows -----------------------------------------------------------------------

.dec_df <- function(date = as.Date(character()), dkt = character(), caption = character(),
                    kind = character(), author = character(), disposition = character(),
                    opinion_url = character(), argued = as.Date(character()),
                    term = integer(), holding = rep(NA_character_, length(dkt)),
                    writings = rep(NA_character_, length(dkt)),
                    # FALSE for an application decided by an order whose only
                    # opinions are the Justices' separate writings (26A305).
                    # Such a row takes no "Opinion" link from the listing --
                    # there is no opinion of the Court to link -- and its
                    # writers link to their own PDFs through `writing_urls`,
                    # "Kavanaugh <url>\nAlito <url>", one writing per line.
                    court_opinion = rep(TRUE, length(dkt)),
                    writing_urls = rep(NA_character_, length(dkt))) {
  data.frame(date = as.Date(date), dkt = dkt, caption = caption, kind = kind,
             author = author, disposition = disposition, opinion_url = opinion_url,
             argued = as.Date(argued), term = as.integer(term),
             holding = as.character(holding), writings = as.character(writings),
             court_opinion = as.logical(court_opinion),
             writing_urls = as.character(writing_urls),
             stringsAsFactors = FALSE)
}

# The separate writings, from the Court's Granted & Noted List
# (R/granted_noted.R): "Thomas and Alito dissenting; Kagan concurring in the
# judgment". Argued cases only, since the list covers only those; the row's
# author is filled from the list where the docket entry did not name one.
.gn_fill <- function(out, gn) {
  if (is.null(gn) || !is.data.frame(gn) || !nrow(gn) || !nrow(out)) return(out)
  if (!("writings" %in% names(out))) out$writings <- rep(NA_character_, nrow(out))
  for (i in seq_len(nrow(out))) {
    j <- which(gn$dkt == out$dkt[i] & !is.na(gn$decided) & gn$decided == out$date[i])
    if (!length(j)) j <- which(gn$dkt == out$dkt[i] & !is.na(gn$decided))
    if (!length(j)) next
    k <- j[1]
    if (!is.na(gn$writings[k]) && nzchar(gn$writings[k])) out$writings[i] <- gn$writings[k]
    if ((is.na(out$author[i]) || !nzchar(out$author[i])) && !is.na(gn$author[k])) out$author[i] <- gn$author[k]
  }
  out
}

.events_ok <- function(ev) is.data.frame(ev) && nrow(ev) > 0 &&
  all(c("Date", "Proceedings and Orders") %in% names(ev))

.last_event <- function(ev) {
  if (!.events_ok(ev)) return(as.Date(NA))
  d <- suppressWarnings(lubridate::mdy(ev$Date))
  if (all(is.na(d))) as.Date(NA) else max(d, na.rm = TRUE)
}

# Every entry made on `day`, raw and stripped. Dispositions and their opinion
# markers are sometimes split across two same-day entries ("referred to the
# Court." then "granted by the Court. ... Opinion per curiam."), so the day is
# the unit, not the entry.
.entries_on <- function(ev, day) {
  d <- suppressWarnings(lubridate::mdy(ev$Date))
  raw <- ev[["Proceedings and Orders"]][!is.na(d) & d == day]
  raw[is.na(raw)] <- ""
  list(raw = raw, stripped = .strip_tags(raw))
}

# The other dockets an entry names ("in No. 26A124"). When one order disposes
# of several dockets, the Clerk attaches the slip-opinion anchors to the LEAD
# docket only: 26A124 (Trump v. California) carries them, and 26A139 (Alabama v.
# California) carries the identical order text with no anchors at all, checked
# live. The companion's entry still names the lead, so a row with no URL can
# borrow the URL from a same-day row for a docket it names.
.DOCKET_REF_RX <- "\\b(\\d{2}A\\d{1,4}|\\d{2}-\\d{1,5})\\b"
.named_dockets <- function(stripped, self) {
  m <- unlist(str_extract_all(paste(stripped, collapse = " "), .DOCKET_REF_RX))
  setdiff(unique(m), self)
}
.borrow_urls <- function(out, named) {
  need <- which(is.na(out$opinion_url) | !nzchar(out$opinion_url))
  for (i in need) {
    for (d in named[[i]]) {
      j <- which(out$dkt == d & out$date == out$date[i] &
                 !is.na(out$opinion_url) & nzchar(out$opinion_url))
      if (length(j)) { out$opinion_url[i] <- out$opinion_url[j[1]]; break }
    }
  }
  out
}

# One case -> zero or one decision row.
.classify_decision <- function(dkt, caption, ev) {
  if (!.events_ok(ev)) return(NULL)
  cap <- strip_caption_roles(caption %||% dkt)
  if (is.na(cap) || !nzchar(cap)) cap <- dkt
  type <- funnel_case_type(dkt)

  if (identical(type, "app")) {
    txt <- ev[["Proceedings and Orders"]]; txt[is.na(txt)] <- ""
    r <- classify_application_events(.strip_tags(txt), suppressWarnings(lubridate::mdy(ev$Date)), dkt)
    if (is.na(r$outcome) || !r$outcome %in% c("granted", "denied", "partial", "dismissed") ||
        is.na(r$date)) return(NULL)
    e <- .entries_on(ev, r$date)
    url <- .opinion_url(e$raw)
    court <- .is_court_opinion(e$stripped, url)
    if (!court && !.has_separate_opinion(e$stripped, url)) return(NULL)
    # An anchor in a separate-writings-only entry is a writing's PDF, not the
    # Court's; the row links its writers instead (writing_urls, below).
    w <- .app_writings(e$stripped)
    return(.dec_df(r$date, dkt, cap, "application", .decision_author(e$stripped),
                   .application_label(r$outcome, e$stripped),
                   if (court) url else NA_character_, as.Date(NA), NA_integer_,
                   writings = w, court_opinion = court,
                   writing_urls = .app_writing_urls(e$raw, w)))
  }

  # Argued first, and NOT gated on the funnel calling the case "granted": 25-1083
  # and 25-1084 (Mullin v. Doe, Trump v. Miot) were granted as "the applications
  # are treated as petitions for certiorari before judgment, and the petitions
  # are granted", a form the funnel's grant grammar does not know, so it holds
  # them "pending" while the docket says Argued and then Decided. An argument
  # entry followed by a decision is a merits decision whatever the grant looked
  # like.
  arg <- classify_argument(ev)
  cls <- classify_petition_events(ev)
  out <- cls$outcome[[1]]
  if (!is.na(arg$argued_date) || identical(out, "granted")) {
    if (!identical(arg$status, "Decided") || is.na(arg$decided_date)) return(NULL)
    e <- .entries_on(ev, arg$decided_date)
    url <- .opinion_url(e$raw)
    author <- .decision_author(e$stripped)
    # A bare "Judgment Issued" is the mandate, not an opinion. Any one of the
    # three -- author, per curiam marker, or a linked PDF -- says an opinion exists.
    if (is.na(author) && is.na(url) && !.is_court_opinion(e$stripped, url)) return(NULL)
    return(.dec_df(arg$decided_date, dkt, cap, "argued", author, .judgment_label(e$stripped),
                   url, arg$argued_date,
                   if (!is.na(arg$argued_date) && exists("argument_term"))
                     as.integer(argument_term(arg$argued_date)) else NA_integer_))
  }
  if (identical(out, "gvr") && !is.na(cls$outcome_date[[1]])) {
    e <- .entries_on(ev, cls$outcome_date[[1]])
    s <- paste(e$stripped, collapse = " ")
    url <- .opinion_url(e$raw)
    # The ordinary GVR is an order. Only the Court's own opinion makes it a row.
    if (str_detect(s, .DEC_GVR_RX) && !str_detect(s, .DEC_COURT_RX)) return(NULL)
    if (!.is_court_opinion(e$stripped, url)) return(NULL)
    return(.dec_df(cls$outcome_date[[1]], dkt, cap, "summary", .decision_author(e$stripped),
                   .judgment_label(e$stripped), url, as.Date(NA), NA_integer_))
  }
  NULL
}

# Slip opinions published by the Court whose per-docket JSON has not yet added
# the judgment entry. On opinion mornings the slip-opinion page and RSS feed
# carry the PDF, author, and holding at 10 a.m. while the Clerk's docket JSON
# can lag by hours. Only slip opinions of the Court (never relatingtoorders
# dissents from denial or in-chambers writings) and only dockets present in
# `cases` (so the case page exists and we know whether the case was argued)
# qualify. Once the docket JSON catches up, `.classify_decision()` takes over
# with the full disposition text.
.listing_decisions <- function(cases, out, listing, as_of, days) {
  if (is.null(listing) || !is.data.frame(listing) || !nrow(listing) ||
      is.null(cases) || !nrow(cases)) return(.dec_df())
  is_slip <- if ("kind" %in% names(listing))
    (is.na(listing$kind) | listing$kind == "slipopinion") else rep(TRUE, nrow(listing))
  in_win <- !is.na(listing$date) & listing$date >= as_of - days & listing$date <= as_of + 1L
  cand <- listing[is_slip & in_win & !is.na(listing$dkt) & nzchar(listing$dkt), , drop = FALSE]
  cand <- cand[!(cand$dkt %in% out$dkt) & !duplicated(cand$dkt), , drop = FALSE]
  if (!nrow(cand)) return(.dec_df())
  idx <- match(cand$dkt, cases$dkt)
  keep <- which(!is.na(idx))
  if (!length(keep)) return(.dec_df())
  caps <- if ("caption" %in% names(cases)) cases$caption else rep(NA_character_, nrow(cases))
  rows <- lapply(keep, function(k) {
    i <- idx[k]; dkt <- cand$dkt[k]; ev <- cases$events[[i]]
    cap <- strip_caption_roles(caps[i] %||% dkt)
    if (is.na(cap) || !nzchar(cap)) cap <- dkt
    type <- funnel_case_type(dkt)
    if (identical(type, "app")) {
      if (.events_ok(ev)) {
        txt <- ev[["Proceedings and Orders"]]; txt[is.na(txt)] <- ""
        r <- tryCatch(classify_application_events(.strip_tags(txt),
                                                  suppressWarnings(lubridate::mdy(ev$Date)), dkt),
                      error = function(e) NULL)
        # Guard against a reprint timestamp if the HTML table was unavailable.
        if (!is.null(r) && !is.na(r$outcome) &&
            r$outcome %in% c("granted", "denied", "partial", "dismissed") &&
            !is.na(r$date) && r$date < as_of - days) return(NULL)
      }
      kind <- "application"; argued <- as.Date(NA); term <- NA_integer_
    } else {
      arg <- if (.events_ok(ev)) tryCatch(classify_argument(ev), error = function(e) NULL) else NULL
      if (!is.null(arg) && identical(arg$status, "Decided") &&
          !is.na(arg$decided_date) && arg$decided_date < as_of - days) return(NULL)
      if (!is.null(arg) && !is.na(arg$argued_date)) {
        kind <- "argued"
        argued <- arg$argued_date
        term <- if (exists("argument_term")) as.integer(argument_term(arg$argued_date)) else NA_integer_
      } else {
        kind <- "summary"; argued <- as.Date(NA); term <- NA_integer_
      }
    }
    .dec_df(cand$date[k], dkt, cap, kind, cand$author[k], NA_character_,
            cand$url[k], argued, term, holding = cand$holding[k], court_opinion = TRUE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) .dec_df() else do.call(rbind, rows)
}

#' Every decision by opinion in `cases` within the last `days`, newest first.
#'
#' Prefiltered on the date of each docket's LAST entry: an opinion is always the
#' newest thing on its docket, so a docket quiet for longer than the window
#' cannot hold one. That turns a pass over the whole back-catalogue (~80k
#' dockets on the conferences run) into a pass over a few hundred. Slip opinions
#' posted to the Court's listing ahead of the Clerk's docket JSON are still
#' picked up for any docket present in `cases` (such as the daily watch list).
#'
#' `listing`: the Court's opinion listing as (dkt, date, url, holding, author,
#' kind). `NULL` fetches it for the Terms covering `[as_of - days, as_of]` and
#' any classified rows; pass `.listing_df()` to forbid the lookup.
recent_decisions <- function(cases, as_of = Sys.Date(), days = DECIDED_KEEP_DAYS,
                             listing = NULL, gn = NULL) {
  if (is.null(cases) || !nrow(cases) || !all(c("dkt", "events") %in% names(cases)))
    return(.dec_df())
  as_of <- as.Date(as_of)
  last <- as.Date(vapply(cases$events, function(e) as.numeric(.last_event(e)), numeric(1)),
                  origin = "1970-01-01")
  keep <- which(!is.na(last) & last >= as_of - days & last <= as_of + 1L)
  caps <- if ("caption" %in% names(cases)) cases$caption else rep(NA_character_, nrow(cases))
  out <- .dec_df()
  named <- list()
  if (length(keep)) {
    rows <- lapply(keep, function(i)
      tryCatch(.classify_decision(cases$dkt[i], caps[i], cases$events[[i]]),
               error = function(e) NULL))
    hit <- !vapply(rows, is.null, logical(1))
    if (any(hit)) {
      # The dockets each decision entry names, for .borrow_urls() below. Kept beside
      # the rows rather than in them: it is a list-column the manifest has no use for.
      named <- lapply(which(hit), function(k) {
        i <- keep[k]
        .named_dockets(.entries_on(cases$events[[i]], rows[[k]]$date)$stripped, cases$dkt[i])
      })
      out <- do.call(rbind, rows[hit])
      out <- .borrow_urls(out, named)
      ok <- !is.na(out$date) & out$date >= as_of - days & out$date <= as_of + 1L & !duplicated(out$dkt)
      out <- out[ok, , drop = FALSE]; named <- named[ok]
    }
  }
  if (is.null(listing))
    listing <- fetch_opinion_listing(.listing_terms(c(as_of, as_of - days, out$date)))
  # The listing failsafe, then the companions borrow again: the listing names
  # the lead docket, and a companion still needs the lead's URL.
  if (nrow(out)) {
    need <- is.na(out$opinion_url) | !nzchar(out$opinion_url)
    need_hold <- is.na(out$holding) | !nzchar(out$holding)
    if (any(need) || any(need_hold)) {
      out <- .listing_urls(out, listing)
      out <- .borrow_urls(out, named)
      out <- .listing_holdings(out, listing)
      out <- .writing_urls(out, listing)
      # A companion decided by the lead's opinion (26A139 by 26A124's) is not in
      # the feed under its own number; it shares the lead's URL, so it shares the
      # lead's holding.
      lack <- which(is.na(out$holding) | !nzchar(out$holding))
      for (i in lack) {
        j <- which(!is.na(out$opinion_url) & out$opinion_url == (out$opinion_url[i] %||% NA) &
                   !is.na(out$holding) & nzchar(out$holding))
        if (length(j)) out$holding[i] <- out$holding[j[1]]
      }
      filled <- sum(need) - sum(is.na(out$opinion_url) | !nzchar(out$opinion_url))
      if (filled > 0) cat("Opinion listing filled", filled, "URL(s) the docket entry lacked\n")
      got_h <- sum(!is.na(out$holding) & nzchar(out$holding))
      if (got_h > 0) cat("Opinion feed supplied", got_h, "holding(s)\n")
    }
  }
  extra <- .listing_decisions(cases, out, listing, as_of, days)
  if (nrow(extra)) {
    cat("Opinion listing supplied", nrow(extra), "decision(s) ahead of docket JSON\n")
    out <- rbind(out, extra)
  }
  if (!nrow(out)) return(.dec_df())
  had_w <- !is.na(out$writings) & nzchar(out$writings)   # applications carry their own
  out <- .gn_fill(out, gn)
  got_w <- sum(!is.na(out$writings) & nzchar(out$writings) & !had_w)
  if (got_w > 0) cat("Granted & Noted List supplied", got_w, "separate-writings line(s)\n")
  got_a <- sum(had_w & !is.na(out$writing_urls))
  if (got_a > 0) cat("Application entries and listings linked", got_a, "row(s) of separate writings\n")
  # Last: no URL reaches the manifest unless it serves a PDF (see pdf_url_ok()).
  out <- .verify_urls(out)
  out[order(out$date, out$dkt, decreasing = c(TRUE, FALSE), method = "radix"), , drop = FALSE]
}

# ---- manifest ---------------------------------------------------------------------

#' Always writes, even empty: an absent file and an empty one mean different
#' things, and only one of them is "this pipeline ran and found nothing".
write_decided <- function(rows, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  df <- if (is.null(rows) || !nrow(rows)) .dec_df() else rows
  df$date   <- format(as.Date(df$date), "%Y-%m-%d")
  df$argued <- ifelse(is.na(df$argued), NA_character_, format(as.Date(df$argued), "%Y-%m-%d"))
  # Event dates only, never a build time: the file must be byte-identical when
  # nothing happened, or publish_site.sh stops short-circuiting (see feeds.R).
  write_json(df, path, auto_unbox = TRUE, dataframe = "rows", na = "null", null = "null")
  invisible(path)
}

.read_decided_one <- function(p) {
  if (!file.exists(p)) return(NULL)
  j <- tryCatch(fromJSON(p, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (is.null(j) || !is.data.frame(j) || !nrow(j)) return(NULL)
  if (!all(c("date", "dkt", "caption", "kind") %in% names(j))) return(NULL)
  col <- function(nm, fill) if (nm %in% names(j)) j[[nm]] else rep(fill, nrow(j))
  chr <- function(x) { x <- as.character(x); x[!nzchar(x) | x == "NA"] <- NA_character_; x }
  .dec_df(as.Date(j$date), as.character(j$dkt), as.character(j$caption), as.character(j$kind),
          chr(col("author", NA_character_)), chr(col("disposition", NA_character_)),
          chr(col("opinion_url", NA_character_)),
          as.Date(chr(col("argued", NA_character_))), suppressWarnings(as.integer(col("term", NA))),
          chr(col("holding", NA_character_)), chr(col("writings", NA_character_)),
          # A manifest written before the column existed holds only rows that
          # passed the Court's-opinion test, so the default is TRUE.
          court_opinion = !(as.logical(col("court_opinion", TRUE)) %in% FALSE),
          writing_urls = chr(col("writing_urls", NA_character_)))
}

#' Merge every manifest found, dedupe by docket (first path wins, so pass the
#' fresher file first), drop anything outside the window, and return the newest
#' `n` GROUPS -- consolidated cases decided by one opinion share a `group` and
#' render as one row. Unreadable or missing files are skipped rather than
#' fatal: this is one panel on a page whose job is publishing dockets.
read_decided <- function(paths, as_of = Sys.Date(), n = 6L, days = 45L) {
  parts <- lapply(paths, .read_decided_one)
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (!length(parts)) return(.dec_df())
  all <- do.call(rbind, parts)
  all <- all[!duplicated(all$dkt), , drop = FALSE]
  all <- all[!is.na(all$date) & all$kind %in% DECISION_KINDS &
             all$date >= as.Date(as_of) - days & all$date <= as.Date(as_of) + 1L, , drop = FALSE]
  if (!nrow(all)) return(.dec_df())
  all <- all[order(all$date, all$dkt, decreasing = c(TRUE, FALSE), method = "radix"), , drop = FALSE]
  # One opinion, several dockets: group on the URL, and only where the rows
  # also agree on disposition -- 26A139 was "denied as moot" in the order that
  # granted 26A124, and those are two rows, not one.
  all$group <- ifelse(!is.na(all$opinion_url) & nzchar(all$opinion_url),
                      paste(all$opinion_url, all$disposition %||% "", sep = "|"), all$dkt)
  keep_groups <- unique(all$group)[seq_len(min(n, length(unique(all$group))))]
  all[all$group %in% keep_groups, , drop = FALSE]
}

# ---- the watch list ---------------------------------------------------------------

# An application is LIVE -- worth a daily request -- once the Court has engaged
# with it beyond docketing: referred to the full Court, argued, answered by the
# other side, or given an administrative stay while the Court considers it.
# "Referred to the Court" alone was too narrow: 26A203 was referred and granted
# in the same day's entries, after ten days under a Chief Justice's
# administrative stay, and 25A312 (Trump v. Cook) was argued on the application
# and decided by signed opinion. The referral gate would have watched neither.
.WATCH_APP_LIVE_RX <- regex(paste0(
  "referred to the Court|^Argued\\.|^Response (to application|of respondent)|",
  "^Reply of applicant|administrative(ly)? stay|is hereby stayed pending"),
  ignore_case = TRUE)

# A live signal older than this is not live; the classifier missed the
# disposition. Measured: the emergency docket resolves in a median 25 days,
# third quartile 72.
WATCH_APP_MAX_DAYS <- 120L

#' Dockets that could produce an opinion soon, for the daily to fetch by name:
#' argued-and-undecided merits cases, and applications referred to the Court
#' without a disposition since the referral.
decisions_watch <- function(cases, as_of = Sys.Date()) {
  empty <- data.frame(dkt = character(), kind = character(), since = character(),
                      stringsAsFactors = FALSE)
  if (is.null(cases) || !nrow(cases) || !all(c("dkt", "events") %in% names(cases))) return(empty)
  as_of <- as.Date(as_of)
  # Cheap text gate before any classifier runs: a case can only be on the watch
  # list if its docket says "Argued." or "referred to the Court", and that is a
  # regex over a few hundred strings, where the classifiers are not. On the
  # conferences run this is the difference between a pass over ~80k dockets
  # taking seconds and taking twenty minutes.
  gate <- vapply(cases$events, function(ev) .events_ok(ev) &&
    any(str_detect(coalesce(ev[["Proceedings and Orders"]], ""),
                   regex(paste0("^Argued\\.|", as.character(.WATCH_APP_LIVE_RX)), ignore_case = TRUE))),
    logical(1))
  rows <- lapply(which(gate), function(i) {
    ev <- cases$events[[i]]; dkt <- cases$dkt[i]
    last <- .last_event(ev)
    if (is.na(last) || last < as_of - 730L) return(NULL)   # dormant; not a live docket
    txt <- ev[["Proceedings and Orders"]]; txt[is.na(txt)] <- ""
    d <- suppressWarnings(lubridate::mdy(ev$Date))
    if (identical(funnel_case_type(dkt), "app")) {
      live <- which(str_detect(txt, .WATCH_APP_LIVE_RX))
      if (!length(live) || all(is.na(d[live]))) return(NULL)
      live_date <- max(d[live], na.rm = TRUE)
      # An ARGUED application is decided on the merits calendar's clock, not the
      # emergency docket's: 25A312 (Trump v. Cook) was argued in January and
      # decided in late June, and the 120-day cap would have dropped it in May.
      argued <- any(str_detect(txt, regex("^Argued\\.", ignore_case = TRUE)))
      if (!argued && live_date < as_of - WATCH_APP_MAX_DAYS) return(NULL)
      r <- tryCatch(classify_application_events(.strip_tags(txt), d, dkt), error = function(e) NULL)
      # A deferral is not a disposition: the ruling comes with the argued case
      # (Trump v. CASA, deferred April 17 and decided June 27, 2025), so the
      # application stays on the watch list until it lands.
      disposed <- !is.null(r) && !is.na(r$outcome) && !r$outcome %in% "deferred" &&
        !is.na(r$date) && r$date >= live_date
      if (disposed) return(NULL)
      return(data.frame(dkt = dkt, kind = "application", since = format(live_date),
                        stringsAsFactors = FALSE))
    }
    # Not gated on the funnel's "granted" -- see .classify_decision() for why.
    arg <- tryCatch(classify_argument(ev), error = function(e) NULL)
    if (is.null(arg) || !identical(arg$status, "Argued") || is.na(arg$argued_date)) return(NULL)
    data.frame(dkt = dkt, kind = "argued", since = format(arg$argued_date),
               stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows)
  out[order(out$kind, out$since, out$dkt), , drop = FALSE]
}

write_watch <- function(watch, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  df <- if (is.null(watch) || !nrow(watch))
    data.frame(dkt = character(), kind = character(), since = character(), stringsAsFactors = FALSE)
    else watch
  write_json(df, path, auto_unbox = TRUE, dataframe = "rows")
  invisible(path)
}

read_watch <- function(path) {
  if (!file.exists(path)) return(character())
  j <- tryCatch(fromJSON(path, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (is.null(j) || !is.data.frame(j) || !nrow(j) || !("dkt" %in% names(j))) return(character())
  unique(as.character(j$dkt[!is.na(j$dkt) & nzchar(j$dkt)]))
}
