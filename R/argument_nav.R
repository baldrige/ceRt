# argument_nav.R ---------------------------------------------------------------
# The Oral Argument Navigator: for every merits grant, extract its argument
# lifecycle from the docket events and present each Term's argument calendar,
# grouped by sitting (October, November, ... April sessions).
#
# A granted case's docket records the schedule directly:
#   "SET FOR ARGUMENT on Wednesday, April 23, 2025."   -> scheduled date
#   "Argued. For petitioners: ...  For respondents: ..." -> argued date + advocates
#   "Writ of certiorari DISMISSED as improvidently granted." -> DIG'd
#   a merits judgment / opinion entry                    -> decided
#
# A sitting draws cases from MULTIPLE docket-number terms (a 22-, 23- and 24-
# docket can all be argued in OT2024), so cases are grouped by the term they are
# ARGUED in, not their docket term. Grant detection is reused from cert_funnel.R
# (classify_petitions, adversarially verified); this module only adds the
# argument-stage extraction and rendering.

suppressPackageStartupMessages({
  library(tidyverse); library(lubridate); library(htmltools); library(httr2)
})

# Shared modules: classify_petitions()/term_label() from cert_funnel.R and the
# page helpers from page_style.R, sourced relative to this file.
local({
  here <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NA)
  find <- function(f) {
    if (!is.na(here) && file.exists(file.path(here, f))) file.path(here, f)
    else if (file.exists(file.path("R", f))) file.path("R", f)
    else f
  }
  if (!exists("classify_petitions")) sys.source(find("cert_funnel.R"), envir = globalenv())
  if (!exists("page_head"))          sys.source(find("page_style.R"), envir = globalenv())
  if (!exists("find_opening_doc_url")) sys.source(find("qp_extract.R"), envir = globalenv())
})

# ---- argument-stage classification --------------------------------------------

# A Court entry that dismisses the case as to one party only -- Rule 46.2 lets a
# single petitioner withdraw ("Case dismissed under Rule 46.2 only as to
# petitioner Cutberto Viramontes", 25-238). The case goes on for the rest. None
# of the OT2017-24 archives has one (2026-11-24); every "Case Dismissed" there
# is the whole case.
#
# Not argument_lean.R's PARTIAL_DISMISSAL_RX, which keeps such an entry from
# being read as the judgment: that one cannot cross the "." of "Rule 46.2", and
# it is hashed into the amicus fingerprint, so widening it re-bases that page.
# This was first written under the same name, and since build_dashboards.R
# sources argument_lean.R after this file, the narrower pattern won.
PARTY_DISMISSAL_RX <- regex(paste0(
  # .{0,80}, not [^.]{0,80}: the gap is "under Rule 46.2", and its period
  # would otherwise end the search before "only as to".
  "dismiss\\w*\\b.{0,80}?\\b(only )?as to (the )?",
  "(petitioner|respondent|appellant|appellee|applicant|plaintiff|defendant)s?\\b"),
  ignore_case = TRUE)

# Classify one granted case's argument lifecycle from its events. One-row tibble.
# NB: the JSON proceedings text embeds <a href> anchors (e.g. around "opinion"),
# which break literal phrases like "opinion of the Court" -- detection here is
# written to tolerate them, and the anchor is what yields the slip-opinion URL.
#
# `application`: TRUE for an application docket argued on its own (see
# build_argument_table()). Its decision can be an order with no opinion phrase
# at all -- "The applications for stays (21A244 & 21A247) ... are granted", the
# per curiam in the OSHA mandate case -- so for an application an entry granting
# or denying it, after the argument, also counts. Off for petitions: there a
# later stay application's disposition is not the merits decision.
classify_argument <- function(events, application = FALSE) {
  empty <- tibble(scheduled_date = as.Date(NA), argued_date = as.Date(NA),
                  decided_date = as.Date(NA), dismissed_date = as.Date(NA), n_settings = 0L,
                  vided = FALSE, dig = FALSE, argued_text = NA_character_,
                  first_argued_date = as.Date(NA), first_argued_text = NA_character_,
                  opinion_author = NA_character_, opinion_url = NA_character_,
                  status = "granted")
  if (!is.data.frame(events) || !("Proceedings and Orders" %in% names(events)) ||
      nrow(events) == 0) return(empty)
  txt <- events[["Proceedings and Orders"]]; txt[is.na(txt)] <- ""
  edate <- suppressWarnings(mdy(events$Date))
  ord <- order(edate); txt <- txt[ord]; edate <- edate[ord]

  # SET FOR ARGUMENT on [Weekday, ]Month D, YYYY.  The LAST setting is effective
  # (a reschedule re-sets it), so a "Reset for argument" is handled implicitly.
  set_hits <- str_match(txt, regex(
    "SET FOR ARGUMENT on (?:[A-Za-z]+,\\s+)?([A-Za-z]+ \\d{1,2}, \\d{4})",
    ignore_case = TRUE))[, 2]
  set_idx <- which(!is.na(set_hits))
  scheduled <- if (length(set_idx)) mdy(tail(set_hits[set_idx], 1)) else as.Date(NA)

  # The LAST argument, not the first. A case restored to the calendar for
  # reargument -- Knick v. Township of Scott (17-647, argued Oct 2018 and Jan
  # 2019), Louisiana v. Callais (24-109, Mar 2025 and Oct 2025) -- is decided
  # after its last argument, and taking the first put Callais's June 2025
  # reargument order (a dissent's PDF attached) down as its decision, ten
  # months early. Measured against the Court's Granted & Noted Lists
  # (docs/granted-noted-audit-2026-09.md).
  arg_idx <- which(str_detect(txt, regex("^Argued\\.", ignore_case = TRUE)))
  argued_date <- if (length(arg_idx)) edate[arg_idx[length(arg_idx)]] else as.Date(NA)
  argued_text <- if (length(arg_idx)) txt[arg_idx[length(arg_idx)]] else NA_character_
  # ... and the FIRST, which build_argument_table() lists in its own Term when
  # the reargument fell in a later one (Callais: OT2024 and OT2025).
  first_argued_date <- if (length(arg_idx)) edate[arg_idx[1]] else as.Date(NA)
  first_argued_text <- if (length(arg_idx)) txt[arg_idx[1]] else NA_character_

  dig <- any(str_detect(txt, regex("DISMISSED as improvidently granted", ignore_case = TRUE)))
  # Post-grant dismissal (parties settle/withdraw): "Case Dismissed - Rule 46."
  # or removed from the docket. The COURT'S entry only. The first version also
  # matched "Rule 46 ... dismiss" loosely, which a "Joint stipulation to
  # dismiss the case pursuant to Rule 46.1 filed" satisfies on the day it is
  # filed, before the Court has acted. Dated, so the page can say when.
  dis_idx <- which(
    str_detect(txt, regex("^Case [Dd]ismissed", ignore_case = TRUE)) |
    str_detect(txt, regex("^(the )?(petition|case|appeal)[^.]{0,60}\\bis dismissed\\b[^.]{0,40}Rule 46", ignore_case = TRUE)) |
    # The CASE removed, not a filing: 25-886's May 2026 entry has a suggestion
    # of mootness "removed from the docket" mid-sentence, and the bare phrase
    # called the case dismissed four months early.
    str_detect(txt, regex("^(the )?case (is |was )?removed from the docket|^removed from the docket", ignore_case = TRUE)))
  # A dismissal as to ONE party leaves the case standing: 25-238's "Case
  # dismissed under Rule 46.2 only as to petitioner Cutberto Viramontes" came
  # nine days before its argument, which went ahead for the other petitioners.
  dis_idx <- dis_idx[!str_detect(txt[dis_idx], PARTY_DISMISSAL_RX)]
  dismissed <- length(dis_idx) > 0
  dismissed_date <- if (dismissed) edate[dis_idx[length(dis_idx)]] else as.Date(NA)

  # Decision entry. Several tolerant signals; the caps-disposition uses a dot-
  # crossing gap because the docket infixes the case number ("Judgment in No.
  # 24-1287 is VACATED"). A linked supremecourt.gov/opinions/ PDF is definitive.
  dec_idx <- which(
    str_detect(txt, "href\\s*=\\s*['\"][^'\"]*supremecourt\\.gov/opinions/") |
    str_detect(txt, "Judgment.{0,80}(AFFIRMED|REVERSED|VACATED)") |
    str_detect(txt, regex("announced the judgment", ignore_case = TRUE)) |
    str_detect(txt, regex("delivered the .{0,180}?opinion", ignore_case = TRUE)) |
    str_detect(txt, regex("Adjudged to be (AFFIRMED|REVERSED)", ignore_case = TRUE)) |
    str_detect(txt, "^Judgment Issued") |
    (isTRUE(application) &
       str_detect(txt, regex(paste0("^(the )?applications?\\b[^.]{0,200}?\\b(are |is )?",
                                    "(granted|denied)\\b"), ignore_case = TRUE)))
  )
  # A case that was argued is decided AFTER it was argued. Without this, 25-332
  # (Trump v. Slaughter) was "decided" on 22 Sep 2025 -- its grant date -- because
  # the same day's entry granted the companion stay application with a linked
  # per curiam, and the first decision-shaped entry won. The merits opinion came
  # nine months later.
  if (!is.na(argued_date)) dec_idx <- dec_idx[edate[dec_idx] >= argued_date]
  decided_date <- if (length(dec_idx)) edate[dec_idx[1]] else as.Date(NA)

  # Opinion author + slip-opinion URL from the decision entries.
  opinion_author <- NA_character_; opinion_url <- NA_character_
  if (length(dec_idx)) {
    dtext <- paste(txt[dec_idx], collapse = " ")
    am <- str_match(dtext, "([A-Z][A-Za-z'’]+), ((?:C\\. )?J)\\.,.{0,120}?(?:delivered|announced)")
    if (!is.na(am[1, 2])) {
      opinion_author <- if (str_detect(am[1, 3], "C")) paste0(am[1, 2], ", C.J.") else am[1, 2]
    } else if (str_detect(dtext, regex("per curiam", ignore_case = TRUE))) {
      opinion_author <- "Per Curiam"
    }
    um <- str_match(dtext, "href\\s*=\\s*['\"]([^'\"]*supremecourt\\.gov/opinions/[^'\"]+)['\"]")
    if (!is.na(um[1, 2])) opinion_url <- um[1, 2]
  }

  # Dismissed outranks Argued and Scheduled: a case can be set for argument and
  # then withdrawn (Genalo v. Black, 25-886, set for 13 Oct 2026 and dismissed
  # under Rule 46 on 11 Sep 2026), and the first version put Dismissed below
  # Scheduled on the assumption that a withdrawal comes before a setting. It
  # stays below Decided: a case with an opinion is decided whatever came after.
  status <- if (dig) "DIG'd"
    else if (!is.na(decided_date)) "Decided"
    else if (dismissed) "Dismissed"
    else if (!is.na(argued_date)) "Argued"
    else if (!is.na(scheduled)) "Scheduled"
    else "Granted"

  tibble(scheduled_date = scheduled, argued_date = argued_date,
         decided_date = decided_date, dismissed_date = dismissed_date, n_settings = length(set_idx),
         vided = any(str_detect(txt, regex("SET FOR ARGUMENT.*VIDED", ignore_case = TRUE))),
         dig = dig, argued_text = argued_text,
         first_argued_date = first_argued_date, first_argued_text = first_argued_text,
         opinion_author = opinion_author, opinion_url = opinion_url,
         status = status)
}

# Compact "argued by" from an "Argued. For <side>: <Name>, <City>. ..." entry:
# the lead advocate name from each side, joined.
extract_advocates <- function(argued_text) {
  if (is.na(argued_text) || argued_text == "") return(NA_character_)
  t <- str_remove(argued_text, regex("^Argued\\.\\s*", ignore_case = TRUE))
  segs <- str_match_all(t, "For [^:]+:\\s*([A-Z][^,;]+)")[[1]]
  if (nrow(segs) == 0) return(str_trunc(str_squish(t), 70))
  str_trunc(paste(unique(str_squish(segs[, 2])), collapse = " · "), 70)
}

# Clean one advocate name from an "Argued." entry ("Joshua I. Hammack,
# Washington, D. C." -> "Joshua I. Hammack"; keeps ", Jr." / ", III").
.arg_clean_adv <- function(x) {
  x <- str_squish(gsub("<[^>]+>", " ", x %||% ""))
  if (!nzchar(x)) return(NA_character_)
  parts <- str_squish(strsplit(x, ",", fixed = TRUE)[[1]])
  if (!length(parts) || !nzchar(parts[1])) return(NA_character_)
  nm <- sub("(?<=[a-z]{2})\\.\\s+.*$", "", parts[1], perl = TRUE)
  if (length(parts) >= 2 && grepl("^(Jr|Sr|II|III|IV)\\.?$", parts[2], ignore.case = TRUE))
    nm <- paste0(nm, ", ", parts[2])
  nm <- str_remove(nm, "\\s*\\([^)]*\\)$")
  nm <- str_squish(nm)
  if (grepl("(?<=[a-z]{2})\\.$", nm, perl = TRUE) && !grepl("(Jr|Sr)\\.$", nm))
    nm <- sub("\\.$", "", nm)
  if (!nzchar(nm)) NA_character_ else nm
}

# Parse per-side advocates from the docket's "Argued. For <side>: ..." entry.
.arg_parse_argued_counsel <- function(argued_text) {
  empty <- list(pet = NA_character_, resp = NA_character_, amicus = NA_character_, kind = NA_character_)
  if (is.null(argued_text) || is.na(argued_text) || !nzchar(str_squish(argued_text))) return(empty)
  t <- str_squish(str_remove(gsub("<[^>]+>", " ", argued_text), regex("^Argued\\.\\s*", ignore_case = TRUE)))
  locs <- str_locate_all(t, "For [^:]{1,120}:")[[1]]
  if (!nrow(locs)) return(empty)
  pet <- character(); resp <- character(); amic <- character()
  for (k in seq_len(nrow(locs))) {
    hdr <- substr(t, locs[k, 1], locs[k, 2] - 1L)
    body_end <- if (k < nrow(locs)) locs[k + 1L, 1] - 1L else nchar(t)
    body <- str_squish(substr(t, locs[k, 2] + 1L, body_end))
    chunks <- str_split(body, ";\\s*(?:and\\s+)?")[[1]]
    nms <- unique(stats::na.omit(vapply(chunks, .arg_clean_adv, character(1))))
    if (!length(nms)) next
    if (str_detect(hdr, regex("amicus|invited|appointed", ignore_case = TRUE))) {
      sup <- if (str_detect(hdr, regex("supporting\\s+(?:the\\s+)?(?:petitioner|appellant|plaintiff|applicant)", ignore_case = TRUE)))
               " (for pet.)"
             else if (str_detect(hdr, regex("supporting\\s+(?:the\\s+)?(?:respondent|appellee|defendant)", ignore_case = TRUE)))
               " (for resp.)"
             else ""
      amic <- c(amic, paste0(nms, sup))
    } else if (str_detect(hdr, regex("petitioner|appellant|plaintiff|applicant", ignore_case = TRUE))) {
      pet <- c(pet, nms)
    } else if (str_detect(hdr, regex("respondent|appellee|defendant", ignore_case = TRUE))) {
      resp <- c(resp, nms)
    } else {
      amic <- c(amic, nms)
    }
  }
  pet <- unique(pet); resp <- unique(resp); amic <- unique(amic)
  if (!length(pet) && !length(resp) && !length(amic)) return(empty)
  list(
    pet    = if (length(pet)) paste(pet, collapse = ", ") else NA_character_,
    resp   = if (length(resp)) paste(resp, collapse = ", ") else NA_character_,
    amicus = if (length(amic)) paste(amic, collapse = ", ") else NA_character_,
    kind   = "argued"
  )
}

# Parse per-side advocates from a Day Call slice for one docket.
.arg_parse_daycall_counsel <- function(dc_rows) {
  empty <- list(pet = NA_character_, resp = NA_character_, amicus = NA_character_, kind = NA_character_)
  if (is.null(dc_rows) || !is.data.frame(dc_rows) || !nrow(dc_rows)) return(empty)
  pet <- character(); resp <- character(); amic <- character()
  for (i in seq_len(nrow(dc_rows))) {
    nm <- str_squish(as.character(dc_rows$name[i] %||% ""))
    # Repair str_to_title() quirks from Day Call PDFs ("Mccloud" -> "McCloud", "W.h." -> "W.H.")
    nm <- gsub("\\bMc([a-z])", "Mc\\U\\1", nm, perl = TRUE)
    nm <- gsub("(?<=\\.)([a-z])(?=\\.)", "\\U\\1", nm, perl = TRUE)
    sd <- tolower(as.character(dc_rows$side[i] %||% ""))
    if (!nzchar(nm)) next
    if (startsWith(sd, "amicus")) {
      sup <- if (grepl("petitioner|appellant|plaintiff|applicant", sd)) " (for pet.)"
             else if (grepl("respondent|appellee|defendant", sd)) " (for resp.)" else ""
      amic <- c(amic, paste0(nm, sup))
    } else if (identical(sd, "petitioner")) {
      pet <- c(pet, nm)
    } else if (identical(sd, "respondent")) {
      resp <- c(resp, nm)
    }
  }
  pet <- unique(pet); resp <- unique(resp); amic <- unique(amic)
  if (!length(pet) && !length(resp) && !length(amic)) return(empty)
  list(
    pet    = if (length(pet)) paste(pet, collapse = ", ") else NA_character_,
    resp   = if (length(resp)) paste(resp, collapse = ", ") else NA_character_,
    amicus = if (length(amic)) paste(amic, collapse = ", ") else NA_character_,
    kind   = "daycall"
  )
}

# Extract Counsel of Record for each side from `cases$parties` (both live JSON
# and archive schemas) for granted cases not yet argued or on a Day Call.
.arg_parse_parties_counsel <- function(parties) {
  empty <- list(pet = NA_character_, resp = NA_character_, amicus = NA_character_, kind = NA_character_)
  if (!is.data.frame(parties) || !nrow(parties) || !("attys" %in% names(parties))) return(empty)
  role <- if ("type" %in% names(parties)) parties$type
          else if ("party" %in% names(parties)) parties$party else NULL
  if (is.null(role)) return(empty)
  role <- as.character(role); role[is.na(role)] <- ""
  one_side <- function(rx) {
    sub_df <- parties[str_detect(role, regex(rx, ignore_case = TRUE)), , drop = FALSE]
    if (!nrow(sub_df)) return(NA_character_)
    atts <- vapply(seq_len(nrow(sub_df)), function(k) {
      a <- sub_df$attys[[k]]
      if (is.null(a) || !length(a)) "" else paste(unlist(a, use.names = FALSE), collapse = ", ")
    }, character(1))
    atts[is.na(atts)] <- ""
    idx <- if ("counsel_of_record" %in% names(sub_df)) which(sub_df$counsel_of_record %in% TRUE)
           else which(str_detect(atts, regex("counsel of record", ignore_case = TRUE)))
    if (!length(idx)) idx <- 1L
    nms <- unique(str_squish(str_remove(atts[idx], regex("\\s*Counsel of Record.*$", ignore_case = TRUE))))
    nms <- nms[nzchar(nms)]
    if (!length(nms)) NA_character_ else paste(head(nms, 2L), collapse = ", ")
  }
  pet  <- one_side("petition|appellant|applicant|plaintiff")
  resp <- one_side("respond|appellee|defendant")
  if (is.na(pet) && is.na(resp)) return(empty)
  list(pet = pet, resp = resp, amicus = NA_character_, kind = "cor")
}

.arg_counsel_sides <- function(argued_text, dc_rows = NULL, parties = NULL) {
  res <- .arg_parse_argued_counsel(argued_text)
  if (!is.na(res$kind)) return(res)
  res <- .arg_parse_daycall_counsel(dc_rows)
  if (!is.na(res$kind)) return(res)
  .arg_parse_parties_counsel(parties)
}

# Petition-for-certiorari URL from a case's events -- or, for a direct appeal,
# the jurisdictional statement standing in for it. Thin alias; see
# find_opening_doc_url() in qp_extract.R. This was a byte-for-byte copy of
# conference_dash.R's find_petition_url(), which is why neither learned about
# appeals when the other did.
arg_petition_url <- function(events) find_opening_doc_url(events)

# ---- oral-argument media (transcript + audio) ---------------------------------
# The docket JSON does not carry the argument transcript/audio, but supremecourt
# .gov exposes them at stable locations. Audio is a predictable per-case URL;
# the transcript PDF has an unpredictable filename suffix, so its per-Term index
# is scraped once to map docket -> URL.

# Scrape one Term's transcript index -> named vector (docket -> absolute PDF URL).
# Returns an empty vector on any failure (media is best-effort, never fatal).
.media_get <- function(url) {
  if (exists("scotus_perform") && exists("scotus_req")) {
    resp <- scotus_perform(scotus_req(url))
    if (resp_status(resp) != 200L) stop("HTTP ", resp_status(resp))
    return(resp_body_string(resp))
  }
  request(url) |>
    req_user_agent("ceRt oral-argument navigator (github.com/baldrige/ceRt)") |>
    req_timeout(30) |> req_perform() |> resp_body_string()
}

fetch_transcript_map <- function(term) {
  url <- paste0("https://www.supremecourt.gov/oral_arguments/argument_transcript/", term)
  html <- tryCatch(.media_get(url), error = function(e) "")
  m <- str_match_all(html, "argument_transcripts/(\\d{4})/([^\"'>\\s]+\\.pdf)")[[1]]
  if (nrow(m) == 0) return(setNames(character(), character()))
  files <- m[, 3]; yrs <- m[, 2]
  dockets <- str_extract(files, "^[^_]+")               # "24-316_1a72.pdf" -> "24-316"
  urls <- paste0("https://www.supremecourt.gov/oral_arguments/argument_transcripts/",
                 yrs, "/", files)
  keep <- !duplicated(dockets)
  setNames(urls[keep], dockets[keep])
}

# The Court's argument feeds, one per Term and per medium:
#   /rss/argument_audio_rss.aspx?TYear=NN        item: title "Sripetch v. SEC (25-466)",
#   /rss/argument_transcripts_rss.aspx?TYear=NN        link, pubDate (when it was posted)
# Back to OT17. Every title names exactly one docket (checked over six feeds,
# 2026-09-06), an original action as "141-Orig". The transcript link is the PDF; the audio link is the Court's
# player page for the case. Returns (dkt, url, posted) or an empty frame when
# the feed is down, which the caller treats as "fall back to the scrape".
.media_df <- function() data.frame(dkt = character(), url = character(), posted = as.Date(character()), stringsAsFactors = FALSE)
# Memoised for the run: transcript_arguments() reads the transcript feeds to
# find arguments a docket does not record, and attach_media() reads them again
# for the links -- one request per Term, not two.
.media_feed_memo <- new.env(parent = emptyenv())
fetch_media_feed <- function(kind = c("audio", "transcripts"), term) {
  kind <- match.arg(kind)
  key <- paste(kind, as.integer(term) %% 100L)
  if (exists(key, envir = .media_feed_memo, inherits = FALSE)) return(get(key, envir = .media_feed_memo))
  out <- .fetch_media_feed(kind, term)
  assign(key, out, envir = .media_feed_memo)
  out
}
.fetch_media_feed <- function(kind, term) {
  url <- sprintf("https://www.supremecourt.gov/rss/argument_%s_rss.aspx?TYear=%02d", kind, as.integer(term) %% 100L)
  xml <- tryCatch(.media_get(url), error = function(e) { message("argument ", kind, " feed for OT", term %% 100L, " unavailable: ", conditionMessage(e)); "" })
  blocks <- str_match_all(xml, regex("<item>(.*?)</item>", dotall = TRUE))[[1]][, 2]
  if (!length(blocks)) return(.media_df())
  field <- function(b, tag) {
    m <- str_match(b, regex(paste0("<", tag, ">(.*?)</", tag, ">"), dotall = TRUE))[1, 2]
    if (is.na(m)) NA_character_ else str_squish(str_remove_all(m, "<!\\[CDATA\\[|\\]\\]>"))
  }
  rows <- lapply(blocks, function(b) {
    title <- field(b, "title"); link <- field(b, "link"); pub <- field(b, "pubDate")
    # An original action is titled "(141-Orig)"; the docket API calls it 22O141.
    dk <- str_extract(title %||% "", "\\d{2}-\\d{1,5}|\\d{2}A\\d{1,4}|22O\\d{1,4}|\\d{1,4}-Orig")
    if (!is.na(dk)) dk <- str_replace(dk, "^(\\d{1,4})-Orig$", "22O\\1")
    if (is.na(dk) || is.na(link) || !nzchar(link)) return(NULL)
    data.frame(dkt = dk, url = str_replace(link, "^http://", "https://"),
               posted = suppressWarnings(lubridate::dmy(str_extract(pub %||% "", "\\d{1,2} [A-Za-z]{3} \\d{4}"))),
               stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(.media_df())
  out <- do.call(rbind, rows)
  out[!duplicated(out$dkt), , drop = FALSE]
}

# Arguments the Court's transcript feeds record, as (dkt, argued): one row per
# docket, dated by the day its transcript was posted -- the day of the argument,
# since the Court posts transcripts the same day (21-588's went up at 2:42 pm on
# 1 Nov 2021, the afternoon it was argued). build_argument_table() uses it only
# for a case whose own docket records no argument. `terms`: four-digit Terms.
transcript_arguments <- function(terms) {
  parts <- lapply(terms, function(t) {
    f <- fetch_media_feed("transcripts", t)
    if (!nrow(f)) return(NULL)
    data.frame(dkt = f$dkt, argued = f$posted, stringsAsFactors = FALSE)
  })
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (!length(parts)) return(data.frame(dkt = character(), argued = as.Date(character())))
  out <- do.call(rbind, parts)
  out <- out[!is.na(out$argued), , drop = FALSE]
  out <- out[order(out$dkt, out$argued), , drop = FALSE]
  out[!duplicated(out$dkt), , drop = FALSE]      # the first argument, where there were two
}

# Add transcript_url, audio_url (and their posting dates) to an argument table.
#
# The feeds first: a link the feed carries is a file the Court has posted. The
# old way built the audio URL for every argued case the moment the docket said
# "Argued.", which linked a page that 404s until the Court posts the audio, and
# scraped the transcript index page. The scrape stays as the fallback for a
# Term whose feed is down, and the built audio URL as the fallback for a Term
# whose audio feed is down, so a feed outage costs nothing that was there
# before. Two requests per Term.
attach_media <- function(tbl) {
  terms <- sort(unique(tbl$term[!is.na(tbl$term)]))
  feeds <- lapply(terms, function(t) list(
    audio = fetch_media_feed("audio", t),
    transcripts = fetch_media_feed("transcripts", t)))
  names(feeds) <- as.character(terms)
  tmap <- setNames(lapply(terms, function(t)
    if (nrow(feeds[[as.character(t)]]$transcripts)) NULL else fetch_transcript_map(t)), as.character(terms))
  look <- function(d, t, kind) {
    if (is.na(t)) return(list(url = NA_character_, posted = as.Date(NA), have_feed = FALSE))
    f <- feeds[[as.character(t)]][[kind]]
    if (nrow(f)) {
      i <- match(d, f$dkt)
      return(list(url = if (is.na(i)) NA_character_ else f$url[i],
                  posted = if (is.na(i)) as.Date(NA) else f$posted[i], have_feed = TRUE))
    }
    list(url = NA_character_, posted = as.Date(NA), have_feed = FALSE)
  }
  n <- nrow(tbl)
  tr_url <- character(n); tr_posted <- as.Date(rep(NA, n)); au_url <- character(n); au_posted <- as.Date(rep(NA, n))
  for (i in seq_len(n)) {
    d <- tbl$dkt[i]; t <- tbl$term[i]
    tr <- look(d, t, "transcripts")
    tr_url[i] <- if (tr$have_feed) tr$url else {
      m <- if (is.na(t)) NULL else tmap[[as.character(t)]]
      if (!is.null(m) && d %in% names(m)) unname(m[[d]]) else NA_character_ }
    tr_posted[i] <- tr$posted
    au <- look(d, t, "audio")
    au_url[i] <- if (au$have_feed) au$url
      else if (!is.na(tbl$argued_date[i])) paste0("https://www.supremecourt.gov/oral_arguments/audio/", t, "/", d)
      else NA_character_
    au_posted[i] <- au$posted
  }
  tbl$transcript_url <- tr_url; tbl$transcript_posted <- tr_posted
  tbl$audio_url <- au_url; tbl$audio_posted <- au_posted
  message(sprintf("attach_media(): %d Term(s); transcripts %d, audio %d of %d rows (feeds%s)",
                  length(terms), sum(!is.na(tr_url)), sum(!is.na(au_url)), n,
                  if (any(vapply(feeds, function(f) nrow(f$audio) > 0, logical(1)))) "" else " unavailable; scrape and built URLs"))
  tbl
}

# ---- assemble the argument table ----------------------------------------------

# The Term a case is ARGUED in: Oct-Dec -> that year's Term; Jan-Jun -> prior.
argument_term <- function(d) if_else(is.na(d), NA_integer_,
                                     if_else(month(d) >= 9L, year(d), year(d) - 1L))

# Projected argument Term for a granted case with no argument date yet. A grant
# made after the current Term's argument calendar has filled -- roughly mid-
# January onward through the summer -- is held to the following Term; grants in
# the fall and early winter belong to the Term in session. (A case granted late
# January, like the Jan-23-conference grants, is already too late for the spring
# sittings.)
unscheduled_arg_term <- function(grant_date) {
  m <- month(grant_date); d <- day(grant_date)
  gterm <- if_else(m >= 9L, year(grant_date), year(grant_date) - 1L)
  held <- (m >= 2L & m <= 8L) | (m == 1L & d >= 15L)
  as.integer(if_else(is.na(grant_date), NA_integer_, if_else(held, gterm + 1L, gterm)))
}

# Build a tidy table of every merits grant with an argument date (scheduled or
# argued), across all docket terms present in `cases`. `qp_map` (optional) maps
# raw docket -> QP <details> HTML.
# Apply the Court's monthly argument calendar (R/argument_calendar.R) to the
# classified rows: a docket with no "SET FOR ARGUMENT" entry yet but a place on
# a published calendar is Scheduled for that day. Where both exist and differ,
# the docket wins and the disagreement is logged -- the calendar is a
# cross-check, and it is amended as cases are added or moved.
.apply_calendar <- function(arg0, calendar) {
  if (is.null(calendar) || !is.data.frame(calendar) || !nrow(calendar)) return(arg0)
  cal1 <- calendar |> filter(!is.na(date)) |> arrange(desc(date)) |> distinct(dkt, .keep_all = TRUE) |>
    transmute(dkt, cal_date = date, cal_slot = slot)
  arg0 <- arg0 |> left_join(cal1, by = "dkt")
  fill <- is.na(arg0$scheduled_date) & is.na(arg0$argued_date) & !is.na(arg0$cal_date)
  if (any(fill)) {
    arg0$scheduled_date[fill] <- arg0$cal_date[fill]
    arg0$status[fill & arg0$status == "Granted"] <- "Scheduled"
    message("calendar: scheduled ", sum(fill), " case(s) the docket has not yet set: ",
            paste(arg0$dkt[fill], collapse = ", "))
  }
  differ <- !is.na(arg0$scheduled_date) & !is.na(arg0$cal_date) & is.na(arg0$argued_date) &
            arg0$scheduled_date != arg0$cal_date
  if (any(differ))
    message("calendar: ", sum(differ), " case(s) where the docket's argument date differs from the calendar's: ",
            paste(sprintf("%s (docket %s, calendar %s)", arg0$dkt[differ], arg0$scheduled_date[differ], arg0$cal_date[differ]), collapse = "; "))
  arg0
}

build_argument_table <- function(cases, qp_map = NULL, calendar = NULL, daycalls = NULL,
                                 transcripts = NULL) {
  cls <- classify_petitions(cases)
  # No petitions at all (a frame of original actions alone) unnests to a frame
  # with no columns, and filter() on it would error.
  granted <- if (nrow(cls)) cls |> filter(outcome == "granted") |> distinct(dkt, .keep_all = TRUE) |>
    transmute(dkt, grant_date = outcome_date) else tibble(dkt = character(), grant_date = as.Date(character()))
  # Original actions (22O###) are not petitions and classify_petitions() no
  # longer sees them, but 16 of the 44 have been argued -- on exceptions to a
  # Special Master's report -- and a sitting that hears one should name it. The
  # "grant" is the order granting leave to file the bill of complaint, or the
  # docketing date for the handful with no such entry. Known limitation: a case
  # argued twice (No. 141: 2018 and 2024) keeps its first argument only, because
  # classify_argument() does. See docs/original-jurisdiction.md.
  if (exists("classify_original_events")) {
    oi <- which(str_detect(cases$dkt, "^\\d{2}O\\d+$"))
    oi <- oi[vapply(cases$events[oi], function(ev)
      is.data.frame(ev) && any(str_detect(coalesce(ev[["Proceedings and Orders"]], ""),
        regex("^Argued\\.|SET FOR ARGUMENT", ignore_case = TRUE))), logical(1))]
    if (length(oi)) {
      og <- tibble(dkt = cases$dkt[oi], grant_date = as.Date(vapply(oi, function(i) {
        ev <- cases$events[[i]]
        oc <- classify_original_events(ev[["Proceedings and Orders"]], suppressWarnings(mdy(ev$Date)))
        as.numeric(if (!is.na(oc$leave_granted)) oc$leave_granted else cases$date[i])
      }, numeric(1)), origin = "1970-01-01"))
      granted <- bind_rows(granted, og |> filter(!dkt %in% granted$dkt))
    }
  }
  # Emergency applications the Court set for argument and heard on their own
  # docket: 25A312 (Trump v. Cook), 24A884-886 (Trump v. CASA), 23A349-351 and
  # 23A384 (Ohio v. EPA), 21A240-247 (the vaccine mandates). They are not
  # petitions, so classify_petitions() never sees them, and every Term that had
  # one was a case short against the Court's own Granted & Noted List.
  #
  # The test is an "Argued." or "SET FOR ARGUMENT" entry ON THE APPLICATION'S
  # OWN DOCKET. "Consideration ... deferred pending oral argument" alone is not
  # enough: TikTok (24A587), Trump v. United States (23A745) and United States v.
  # Texas (21A85) were deferred and then argued as petitions (24-656, 23-939,
  # 21-588), which the Navigator already lists -- including their applications
  # would list each argument twice. The "grant" is the order that set the
  # argument (or deferred the application pending it), else the docketing date.
  ai <- which(str_detect(cases$dkt, "^\\d{2}A\\d+$"))
  if (length(ai)) {
    ai <- ai[vapply(cases$events[ai], function(ev)
      is.data.frame(ev) && any(str_detect(coalesce(ev[["Proceedings and Orders"]], ""),
        regex("^Argued\\.|^SET FOR ARGUMENT", ignore_case = TRUE))), logical(1))]
    if (length(ai)) {
      ag <- tibble(dkt = cases$dkt[ai], grant_date = as.Date(vapply(ai, function(i) {
        ev <- cases$events[[i]]
        po <- coalesce(ev[["Proceedings and Orders"]], "")
        d  <- suppressWarnings(mdy(ev$Date))
        k  <- which(!is.na(d) & str_detect(po, regex("SET FOR ARGUMENT|deferred pending oral argument",
                                                    ignore_case = TRUE)))
        as.numeric(if (length(k)) min(d[k]) else as.Date(cases$date[i]))
      }, numeric(1)), origin = "1970-01-01"))
      granted <- bind_rows(granted, ag |> filter(!dkt %in% granted$dkt))
    }
  }
  orig_dkts <- granted$dkt[str_detect(granted$dkt, "^\\d{2}O\\d+$")]
  g <- cases |> filter(dkt %in% granted$dkt) |> distinct(dkt, .keep_all = TRUE)
  if (nrow(g) == 0) return(tibble())

  arg0 <- bind_cols(
    g |> transmute(dkt, caption = str_squish(caption %||% dkt)),
    map2_dfr(g$events, str_detect(g$dkt, "^\\d{2}A\\d+$"), classify_argument)
  ) |> .apply_calendar(calendar)
  # A granted case argued without its docket saying so. United States v. Texas
  # (21-588) was argued on 1 Nov 2021 beside Whole Woman's Health v. Jackson and
  # dismissed as improvidently granted in December; its docket has no "Argued."
  # entry, so it had no argument date and fell out of OT2021. The Court's own
  # transcript is the evidence it was heard: `transcripts` (transcript_arguments())
  # dates it. Not the Granted & Noted List, which records a SCHEDULED date as
  # "argued" -- Becerra v. Gresham, taken off the March 2021 calendar, and two
  # cases dismissed before argument, are "argued" there and were not.
  if (!is.null(transcripts) && nrow(transcripts)) {
    fill <- which(is.na(arg0$argued_date) & arg0$dkt %in% transcripts$dkt)
    if (length(fill)) {
      d <- transcripts$argued[match(arg0$dkt[fill], transcripts$dkt)]
      arg0$argued_date[fill] <- d
      arg0$first_argued_date[fill] <- d
      arg0$status[fill] <- ifelse(arg0$status[fill] %in% c("Granted", "Scheduled"), "Argued", arg0$status[fill])
      message("Navigator: argument dated from the Court's transcript for ",
              paste(arg0$dkt[fill], collapse = ", "))
    }
  }
  # The Day Call's advocates, for a case not yet argued (the docket's own
  # "Argued. For petitioner: ..." entry comes after the argument).
  if (!is.null(daycalls) && is.data.frame(daycalls) && nrow(daycalls) && exists("day_call_line")) {
    dcl <- daycalls |> group_by(dkt) |> summarise(advocates_dc = day_call_line(pick(everything())),
                                                  minutes_total = suppressWarnings(max(minutes_total, na.rm = TRUE)), .groups = "drop") |>
      mutate(minutes_total = if_else(is.finite(minutes_total), minutes_total, NA_integer_))
    arg0 <- arg0 |> left_join(dcl, by = "dkt")
  } else arg0$advocates_dc <- NA_character_
  # Per-side counsel: Argued. entry -> Day Call -> Counsel of Record from parties.
  has_parties <- "parties" %in% names(g)
  dc_by_dkt <- if (!is.null(daycalls) && is.data.frame(daycalls) && nrow(daycalls))
    split(daycalls, daycalls$dkt) else list()
  csides <- lapply(seq_len(nrow(arg0)), function(i) {
    .arg_counsel_sides(arg0$argued_text[i], dc_by_dkt[[arg0$dkt[i]]],
                       if (has_parties) g$parties[[i]] else NULL)
  })
  arg0$counsel_pet    <- vapply(csides, `[[`, character(1), "pet")
  arg0$counsel_resp   <- vapply(csides, `[[`, character(1), "resp")
  arg0$counsel_amicus <- vapply(csides, `[[`, character(1), "amicus")
  arg0$counsel_kind   <- vapply(csides, `[[`, character(1), "kind")

  arg <- arg0 |>
    left_join(granted, by = "dkt") |>
    mutate(
      petition_url = map_chr(g$events, arg_petition_url),
      advocates = map_chr(argued_text, extract_advocates),
      arg_ref = coalesce(argued_date, scheduled_date),
      # Argued/scheduled cases key off the argument date; granted-but-unscheduled
      # cases are projected to the Term they will likely be heard in.
      term = if_else(!is.na(arg_ref), argument_term(arg_ref),
                     unscheduled_arg_term(grant_date)),
      sitting_date = if_else(is.na(arg_ref), as.Date(NA),
                             floor_date(arg_ref, "month")),
      sitting = if_else(is.na(arg_ref), NA_character_, format(arg_ref, "%B %Y")),
      qp = if (is.null(qp_map)) NA_character_ else unname(qp_map[dkt])
    ) |>
    # Keep cases with an argument date, or still pending ("Granted"). Drop cases
    # that ended before ever being scheduled (dismissed/DIG'd with no argument),
    # e.g. a Rule 46 settlement after cert -- they are not oral arguments.
    filter(!is.na(term), !is.na(arg_ref) | status == "Granted")
  # Set for argument, never argued, and decided anyway: Becerra v. Gresham
  # (20-37/38) was set for 29 March 2021, taken off the calendar, and its
  # judgments vacated as moot in April 2022 -- and read "Decided" under an
  # argument date on which nothing was heard. It stays listed (it was on that
  # sitting's calendar, as Genalo v. Black is listed "Dismissed"), as "Not
  # argued". Only once the setting is past: a case decided before its date
  # comes round is the ordinary Dismissed/DIG'd path.
  if (nrow(arg)) {
    gone <- is.na(arg$argued_date) & !is.na(arg$scheduled_date) &
            arg$status == "Decided" & arg$scheduled_date < Sys.Date()
    arg$status[gone] <- "Not argued"
  }
  # A case reargued in a later Term is listed in BOTH: the Term of its first
  # argument as well as the one where it was reargued and decided. Only the
  # last argument used to count, so Louisiana v. Callais (24-109/110, argued
  # March 2025, restored to the calendar in June, reargued October 2025) was
  # missing from OT2024 altogether -- a Term whose argument calendar it was on.
  # The earlier row is that argument: its date, sitting and advocates, the
  # status "Reargued", and no decision (the decision belongs to the later row).
  # A reargument within the same Term (Knick v. Township of Scott, October 2018
  # and January 2019) stays one row.
  if (nrow(arg) && "first_argued_date" %in% names(arg)) {
    early <- arg |>
      filter(!is.na(first_argued_date), !is.na(argued_date),
             argument_term(first_argued_date) != argument_term(argued_date)) |>
      mutate(reargued_term = term,
             argued_date = first_argued_date, scheduled_date = first_argued_date,
             arg_ref = first_argued_date, term = argument_term(first_argued_date),
             sitting_date = floor_date(first_argued_date, "month"),
             sitting = format(first_argued_date, "%B %Y"),
             argued_text = first_argued_text,
             advocates = map_chr(first_argued_text, extract_advocates),
             counsel_pet = vapply(first_argued_text, function(x) .arg_parse_argued_counsel(x)$pet, character(1)),
             counsel_resp = vapply(first_argued_text, function(x) .arg_parse_argued_counsel(x)$resp, character(1)),
             counsel_amicus = vapply(first_argued_text, function(x) .arg_parse_argued_counsel(x)$amicus, character(1)),
             counsel_kind = if_else(!is.na(counsel_pet) | !is.na(counsel_resp), "argued", NA_character_),
             status = "Reargued", decided_date = as.Date(NA),
             opinion_author = NA_character_, opinion_url = NA_character_)
    if (nrow(early)) arg <- bind_rows(arg, early)
  }
  # Original actions only in Terms the Navigator already covers: the archive
  # begins at OT17, and No. 8 (Arizona v. California) was argued in 1962. A
  # one-case page for OT1961 is not a Navigator Term.
  if (length(orig_dkts)) {
    pet_terms <- unique(arg$term[!arg$dkt %in% orig_dkts])
    arg <- arg |> filter(!(dkt %in% orig_dkts) | term %in% pet_terms)
  }
  arg
}

# ---- rendering ----------------------------------------------------------------

# Parchment-toned status tints, in status-factor-level order.
# Must list every status classify_argument() can return.
STATUS_LEVELS <- c("Granted", "Scheduled", "Argued", "Reargued", "Decided", "DIG'd", "Dismissed",
                   "Not argued")
# STATUS_FILL itself lives in palette.R; STATUS_LEVELS above is the legend order.

.an_esc <- function(x) htmltools::htmlEscape(as.character(x %||% ""))
.an_date <- function(d) {
  if (is.null(d) || is.na(d)) return(NA_character_)
  str_squish(format(as.Date(d), "%b %e, %Y"))
}

# Shorten a raw QP text if qp_line() returned NA or wasn't precomputed.
.an_short_qp <- function(raw_txt, pre_short = NA_character_, max_chars = 360L) {
  if (!is.na(pre_short) && nzchar(str_squish(pre_short))) return(str_squish(pre_short))
  if (is.na(raw_txt) || !nzchar(str_squish(raw_txt))) return(NA_character_)
  if (exists("qp_line")) {
    s <- tryCatch(qp_line(raw_txt, max_chars = max_chars), error = function(e) NA_character_)
    if (!is.na(s) && nzchar(s)) return(s)
  }
  s <- str_squish(gsub("<[^>]+>", " ", raw_txt))
  if (!nzchar(s)) return(NA_character_)
  if (nchar(s) <= max_chars) return(s)
  cut <- substr(s, 1L, max_chars)
  cut <- sub("\\s+\\S*$", "", cut)
  paste0(cut, "\u2026")
}

.an_status_slug <- function(st) {
  tolower(gsub("[^a-z0-9]+", "-", as.character(st %||% "")))
}

.an_status_css <- function() {
  # Map STATUS_FILL from R/palette.R into CSS rules so no hex literal ever
  # lives in argument_nav.R.
  rules <- vapply(STATUS_LEVELS, function(st) {
    col <- unname(STATUS_FILL[[st]] %||% GRANT_NA)
    sprintf(".an-st-%s{background:%s}", .an_status_slug(st), col)
  }, character(1))
  paste(rules, collapse = "")
}

ARG_TERM_CSS <- fill_palette("
  :root{--stripe:@stripe@;--field:@field@;--link-hover:@link-hover@;
    --side-pet:@side-pet@;--side-resp:@side-resp@;
    --side-pet-tint:@side-pet-tint@;--side-resp-tint:@side-resp-tint@}
  main.wrap{max-width:60rem}
  .an-stats{display:flex;flex-wrap:wrap;gap:.35rem .9rem;margin:.55rem 0 0;
    font-size:.88rem;color:var(--faint);font-variant-numeric:tabular-nums}
  .an-stats b{color:var(--ink);font-weight:600}

  /* Filter toolbar */
  .an-bar{display:flex;flex-wrap:wrap;gap:.55rem .75rem;align-items:end;
    padding:.75rem .9rem;margin:0 0 1.6rem;background:var(--field);
    border:1px solid var(--rule);border-radius:3px}
  .an-ctl{display:flex;flex-direction:column;gap:.2rem;min-width:8.5rem}
  .an-ctl.grow{flex:1 1 13rem}
  .an-ctl label{font:600 .66rem/1 'Newsreader',Georgia,serif;letter-spacing:.14em;
    text-transform:uppercase;color:var(--faint)}
  .an-ctl select,.an-ctl input{font:400 .9rem/1.3 'Newsreader',Georgia,serif;
    color:var(--ink);background:var(--panel);border:1px solid var(--rule);
    border-radius:2px;padding:.38rem .55rem;min-height:2.05rem}
  .an-ctl select:focus,.an-ctl input:focus{outline:2px solid var(--accent);outline-offset:1px}
  .an-bar-end{display:flex;align-items:center;gap:.65rem;margin-left:auto}
  .an-count{font-size:.84rem;color:var(--faint);font-variant-numeric:tabular-nums;white-space:nowrap}
  .an-toggle{font:600 .8rem/1 'Newsreader',Georgia,serif;letter-spacing:.03em;
    color:var(--ink-soft);background:var(--panel);border:1px solid var(--rule);
    border-radius:2px;padding:.45rem .7rem;cursor:pointer;white-space:nowrap}
  .an-toggle:hover{border-color:var(--accent);color:var(--accent)}

  /* Sitting sections */
  .an-sit{margin:0 0 2.2rem}
  .an-sit[hidden]{display:none}
  .an-sit-hd{display:flex;align-items:baseline;gap:.7rem;margin:0 0 .55rem;
    padding-bottom:.3rem;border-bottom:2px solid var(--ink)}
  .an-sit-hd h2{font-family:'Fraunces',Georgia,serif;font-weight:600;
    font-size:1.32rem;letter-spacing:-.01em;margin:0;color:var(--ink)}
  .an-sit-hd .an-cnt{font:600 .72rem/1 'Newsreader',Georgia,serif;letter-spacing:.14em;
    text-transform:uppercase;color:var(--faint);font-variant-numeric:tabular-nums}

  /* Grid header + summary row share identical column tracks on desktop */
  .an-grid{display:grid;
    grid-template-columns:minmax(15rem,1.6fr) 7rem minmax(7.2rem,.72fr) 10.6rem 10.6rem 2.2rem;
    align-items:stretch}
  .an-nosubj .an-grid{
    grid-template-columns:minmax(16rem,1.8fr) 7rem 11rem 11rem 2.2rem}
  .an-cols{border:1px solid var(--rule);border-bottom:0;background:var(--stripe)}
  .an-cols>div{padding:.42rem .65rem;font:600 .68rem/1.2 'Newsreader',Georgia,serif;
    letter-spacing:.14em;text-transform:uppercase;color:var(--accent)}
  .an-cols>div+div{border-left:1px solid var(--rule)}

  /* Case cards (<details open>) */
  .an-card{border:1px solid var(--rule);margin-top:-1px;background:var(--panel);
    position:relative;transition:border-color .12s}
  .an-card[hidden]{display:none}
  .an-card:hover{border-color:rgba(@accent:rgb@,.55);z-index:2}
  .an-card>summary{list-style:none;cursor:pointer;display:block}
  .an-card>summary::-webkit-details-marker{display:none}
  .an-sum>div{padding:.68rem .65rem;min-width:0;display:flex;flex-direction:column;
    justify-content:center;align-items:flex-start}
  .an-sum>div+div{border-left:1px solid var(--rule)}

  /* Cells */
  .an-dkt{display:block;font:600 .74rem/1.2 ui-monospace,SFMono-Regular,Menlo,monospace;
    letter-spacing:.03em;color:var(--faint);margin-bottom:.16rem}
  .an-name{display:block;font-family:'Fraunces',Georgia,serif;font-weight:600;font-size:1.02rem;
    line-height:1.28;color:var(--ink);text-decoration:none}
  .an-name:hover{color:var(--accent);text-decoration:underline;text-underline-offset:2px}
  .an-pill{display:inline-block;padding:.18rem .46rem;border-radius:2px;
    font:600 .7rem/1.2 'Newsreader',Georgia,serif;letter-spacing:.09em;
    text-transform:uppercase;color:var(--ink);white-space:nowrap}
  .an-pill a{color:inherit;text-decoration:none;border-bottom:1px solid rgba(@ink:rgb@,.35)}
  .an-pill a:hover{color:var(--accent);border-bottom-color:var(--accent)}
  .an-subj{font-size:.86rem;line-height:1.35;color:var(--ink-soft)}
  .an-dt{display:block;font-size:.88rem;line-height:1.3;color:var(--ink);
    font-style:italic;font-variant-numeric:tabular-nums}
  .an-au{display:block;font-weight:600;font-size:.9rem;line-height:1.25;color:var(--ink)}
  .an-sub{display:flex;flex-wrap:wrap;gap:.2rem .45rem;align-items:baseline;
    margin-top:.22rem;font-size:.82rem;line-height:1.35}
  .an-sub a{color:var(--link);text-decoration:none;
    border-bottom:1px solid rgba(@link:rgb@,.35)}
  .an-sub a:hover{color:var(--link-hover);border-bottom-color:var(--link-hover)}
  .an-lean{display:inline-block;padding:.05rem .36rem;border-radius:2px;
    font:600 .72rem/1.35 'Newsreader',Georgia,serif;font-variant-numeric:tabular-nums;
    white-space:nowrap}
  .an-lean.pet{background:var(--side-pet-tint);color:var(--side-pet)}
  .an-lean.resp{background:var(--side-resp-tint);color:var(--side-resp)}
  .an-wr{display:block;margin-top:.2rem;font-size:.78rem;line-height:1.35;color:var(--faint)}
  .an-dash{color:var(--faint);font-size:.9rem}
  .an-chev-cell{display:flex;align-items:center;justify-content:center;padding:.65rem .3rem!important}
  .an-chev{display:inline-flex;align-items:center;justify-content:center;
    width:1.45rem;height:1.45rem;border:1px solid var(--rule);border-radius:2px;
    color:var(--faint);font-size:.78rem;line-height:1;transition:transform .14s,border-color .14s}
  .an-card[open]>summary .an-chev{transform:rotate(90deg);border-color:rgba(@accent:rgb@,.4);color:var(--accent)}

  /* Expanded detail panel */
  .an-body{border-top:1px solid var(--rule);background:var(--paper);
    padding:.85rem 1.05rem .95rem;display:flex;flex-direction:column;gap:.72rem}
  .an-blk{max-width:48rem}
  .an-k{display:block;font:600 .66rem/1.2 'Newsreader',Georgia,serif;letter-spacing:.14em;
    text-transform:uppercase;color:var(--faint);margin-bottom:.22rem}
  .an-k.hold{color:var(--accent)}
  .an-qp{margin:0;font-size:.94rem;line-height:1.5;color:var(--ink)}
  .an-hold{margin:0;font-size:.92rem;line-height:1.5;color:var(--ink-soft)}
  .an-fullqp{margin-top:.32rem}
  .an-fullqp>summary{display:inline-block;cursor:pointer;font-size:.82rem;
    color:var(--link);border-bottom:1px solid rgba(@link:rgb@,.35);list-style:none}
  .an-fullqp>summary::-webkit-details-marker{display:none}
  .an-fullqp>summary:hover{color:var(--link-hover)}
  .an-qptxt{margin:.42rem 0 0;padding:.55rem .75rem;border-left:2px solid var(--rule);
    background:var(--panel);font-size:.88rem;line-height:1.5;color:var(--ink-soft)}
  .an-qptxt p{margin:0 0 .45rem}.an-qptxt p:last-child{margin-bottom:0}

  /* Counsel line */
  .an-csl{display:flex;flex-wrap:wrap;gap:.3rem 1.25rem;align-items:baseline;
    font-size:.87rem;line-height:1.4;color:var(--ink-soft)}
  .an-csl-item b{font-weight:600;color:var(--ink)}
  .an-csl-role{font:600 .68rem/1 'Newsreader',Georgia,serif;letter-spacing:.1em;
    text-transform:uppercase;color:var(--faint);margin-right:.35rem}
  .an-csl-note{font-size:.78rem;font-style:italic;color:var(--faint)}

  /* Action links */
  .an-acts{display:flex;flex-wrap:wrap;gap:.45rem .55rem;align-items:center;padding-top:.1rem}
  .an-btn{display:inline-flex;align-items:center;gap:.3rem;padding:.32rem .68rem;
    font:600 .83rem/1.2 'Newsreader',Georgia,serif;text-decoration:none;border-radius:2px;
    border:1px solid var(--rule);background:var(--panel);color:var(--ink-soft)}
  .an-btn:hover{border-color:var(--accent);color:var(--accent)}
  .an-btn.pri{border-color:rgba(@accent:rgb@,.65);background:rgba(@accent:rgb@,.05);color:var(--accent)}
  .an-btn.pri:hover{background:var(--accent);border-color:var(--accent);color:var(--paper)}

  .an-empty{padding:1.6rem 1rem;text-align:center;font-style:italic;color:var(--faint);
    border:1px solid var(--rule);background:var(--panel);margin:0 0 1.6rem}
  .an-empty[hidden]{display:none}
  .an-foot{margin:2rem 0 0;padding-top:1rem;border-top:1px solid var(--rule);
    font-size:.88rem;line-height:1.55;color:var(--faint)}
  .an-foot a{color:var(--link);text-decoration:none;border-bottom:1px solid rgba(@link:rgb@,.35)}
  .an-foot a:hover{color:var(--link-hover)}
  .an-back{margin:1.4rem 0 0;font-size:.92rem}
  .an-back a{color:var(--link);text-decoration:none;border-bottom:1px solid rgba(@link:rgb@,.35)}
  .an-back a:hover{color:var(--link-hover)}

  /* Mobile stacked card header */
  .an-mob-lbl{display:none}
  @media (max-width:52rem){
    .an-cols{display:none!important}
    .an-grid,.an-nosubj .an-grid{display:flex;flex-wrap:wrap;gap:.55rem 1.25rem;padding:.72rem .85rem}
    .an-sum>div{padding:0;border-left:0!important;justify-content:flex-start}
    .an-sum .an-case-cell{flex:1 1 100%;padding-right:2.2rem}
    .an-sum .an-st-cell{align-self:center}
    .an-sum .an-chev-cell{position:absolute;top:.7rem;right:.7rem;padding:0!important}
    .an-mob-lbl{display:block;font:600 .64rem/1.2 'Newsreader',Georgia,serif;
      letter-spacing:.12em;text-transform:uppercase;color:var(--faint);margin:0 0 .14rem}
    .an-body{padding:.75rem .85rem .85rem}
    .an-bar-end{margin-left:0;width:100%;justify-content:space-between}
  }
")

ARG_TERM_JS <- "
(function(){
  var fSit = document.getElementById('an-sit');
  var fSt  = document.getElementById('an-st');
  var fSub = document.getElementById('an-subj');
  var fQ   = document.getElementById('an-q');
  var cnt  = document.getElementById('an-cnt');
  var emp  = document.getElementById('an-empty');
  var btn  = document.getElementById('an-exp');
  var sits = Array.prototype.slice.call(document.querySelectorAll('.an-sit'));
  var cards = Array.prototype.slice.call(document.querySelectorAll('.an-card'));
  var total = cards.length;

  function apply() {
    var s = fSit ? fSit.value : '';
    var st = fSt ? fSt.value : '';
    var sb = fSub ? fSub.value : '';
    var q = fQ ? fQ.value.trim().toLowerCase() : '';
    var shown = 0;
    sits.forEach(function(sec){
      var secCards = Array.prototype.slice.call(sec.querySelectorAll('.an-card'));
      var secShown = 0;
      secCards.forEach(function(c){
        var ok = (!s || c.dataset.sit === s)
              && (!st || c.dataset.st === st)
              && (!sb || c.dataset.subj === sb)
              && (!q || (c.dataset.q || '').indexOf(q) !== -1);
        c.hidden = !ok;
        if (ok) { secShown++; shown++; }
      });
      sec.hidden = secShown === 0;
      var sc = sec.querySelector('.an-cnt');
      if (sc) sc.textContent = secShown + (secShown === 1 ? ' case' : ' cases');
    });
    if (cnt) cnt.textContent = shown === total ? (total + (total === 1 ? ' case' : ' cases')) : ('Showing ' + shown + ' of ' + total);
    if (emp) emp.hidden = shown > 0;
    syncBtn();
  }

  function syncBtn() {
    if (!btn) return;
    var vis = cards.filter(function(c){ return !c.hidden; });
    var anyOpen = vis.some(function(c){ return c.open; });
    btn.textContent = anyOpen ? 'Collapse all' : 'Expand all';
    btn.setAttribute('aria-pressed', anyOpen ? 'true' : 'false');
  }

  if (btn) btn.addEventListener('click', function(){
    var vis = cards.filter(function(c){ return !c.hidden; });
    var anyOpen = vis.some(function(c){ return c.open; });
    vis.forEach(function(c){ c.open = !anyOpen; });
    syncBtn();
  });

  document.querySelectorAll('.an-card > summary a').forEach(function(a){
    a.addEventListener('click', function(e){ e.stopPropagation(); });
  });
  cards.forEach(function(c){ c.addEventListener('toggle', syncBtn); });
  [fSit, fSt, fSub].forEach(function(el){ if (el) el.addEventListener('change', apply); });
  if (fQ) fQ.addEventListener('input', apply);
  syncBtn();
})();
"

# Render one Term's argument dashboard as a native editorial HTML page:
# grouped by sitting, expandable cards open by default with shortened QP,
# holding (when decided), per-side counsel, status, argument/opinion links,
# and instant client-side filtering.
argument_term_page <- function(tbl, term, out_dir) {
  d <- tbl |>
    filter(term == !!term) |>
    arrange(is.na(sitting_date), sitting_date, arg_ref,
            if_else(is.na(arg_ref), str_to_lower(strip_caption_roles(caption)), ""),
            desc(grant_date), as.integer(str_extract(dkt, "\\d+$")))
  if (nrow(d) == 0) return(invisible(NULL))

  col_or <- function(nm, fill) if (nm %in% names(d)) d[[nm]] else rep(fill, nrow(d))
  d$reargued_term  <- col_or("reargued_term", NA_integer_)
  d$reader_href    <- col_or("reader_href", NA_character_)
  d$lean_p         <- col_or("lean_p", NA_real_)
  d$transcript_url <- col_or("transcript_url", NA_character_)
  d$audio_url      <- col_or("audio_url", NA_character_)
  d$gn_writings    <- col_or("gn_writings", NA_character_)
  d$gn_author      <- col_or("gn_author", NA_character_)
  d$gn_decided     <- as.Date(col_or("gn_decided", as.Date(NA)))
  d$subject        <- col_or("subject", NA_character_)
  d$opinion_page   <- col_or("opinion_page", NA_character_)
  d$holding        <- col_or("holding", NA_character_)
  d$qp_raw         <- col_or("qp_raw", NA_character_)
  d$qp_short       <- col_or("qp_short", NA_character_)
  d$counsel_pet    <- col_or("counsel_pet", NA_character_)
  d$counsel_resp   <- col_or("counsel_resp", NA_character_)
  d$counsel_amicus <- col_or("counsel_amicus", NA_character_)
  d$counsel_kind   <- col_or("counsel_kind", NA_character_)

  # Fill missing opinion author/date from Granted & Noted List when docket lacks them
  no_au <- d$status == "Decided" & (is.na(d$opinion_author) | !nzchar(d$opinion_author)) &
           !is.na(d$gn_author) & nzchar(d$gn_author)
  d$opinion_author[no_au] <- d$gn_author[no_au]
  no_dt <- d$status == "Decided" & is.na(d$decided_date) & !is.na(d$gn_decided)
  d$decided_date[no_dt] <- d$gn_decided[no_dt]
  d$gn_writings[d$status %in% "Reargued"] <- NA_character_

  d$Sitting <- if_else(is.na(d$sitting), "Not yet scheduled", d$sitting)
  all_unscheduled <- all(is.na(d$arg_ref))
  has_subjects <- any(!is.na(d$subject) & nzchar(d$subject))

  render_card <- function(i) {
    r <- d[i, ]
    dkt <- r$dkt
    cap <- strip_caption_roles(r$caption)
    if (is.na(cap) || !nzchar(cap)) cap <- dkt
    case_href <- paste0("../cases/", dkt, ".html")
    st <- as.character(r$status)
    st_slug <- .an_status_slug(st)
    st_html <- if (identical(st, "Reargued") && !is.na(r$reargued_term)) {
      sprintf("<span class='an-pill an-st-%s'><a href='arg_%d.html'>Reargued in OT%d</a></span>",
              st_slug, r$reargued_term, r$reargued_term)
    } else if (identical(st, "Not argued")) {
      sprintf("<span class='an-pill an-st-%s'>Not argued</span>", st_slug)
    } else {
      sprintf("<span class='an-pill an-st-%s'>%s</span>", st_slug, .an_esc(st))
    }

    subj <- if (!is.na(r$subject) && nzchar(r$subject)) r$subject else ""
    subj_cell <- if (has_subjects) {
      sprintf("<div class='an-subj'><span class='an-mob-lbl'>Subject</span>%s</div>",
              if (nzchar(subj)) .an_esc(subj) else "<span class='an-dash'>&mdash;</span>")
    } else ""

    arg_dt <- .an_date(r$arg_ref)
    has_rd <- !is.na(r$reader_href) && nzchar(r$reader_href)
    has_tr <- !is.na(r$transcript_url) && nzchar(r$transcript_url)
    has_au <- !is.na(r$audio_url) && nzchar(r$audio_url)
    arg_links <- character()
    if (has_rd) {
      arg_links <- c(arg_links, sprintf("<a href='%s'>Listen &amp; read</a>", .an_esc(r$reader_href)))
      if (!is.na(r$lean_p) && is.finite(r$lean_p)) {
        pct <- as.integer(round(100 * as.numeric(r$lean_p)))
        lcls <- if (pct >= 50L) "pet" else "resp"
        arg_links <- c(arg_links, sprintf("<span class='an-lean %s'>%d%% pet.</span>", lcls, pct))
      }
    } else {
      if (has_tr) arg_links <- c(arg_links, sprintf("<a href='%s' target='_blank' rel='noopener'>Transcript</a>", .an_esc(r$transcript_url)))
      if (has_au) arg_links <- c(arg_links, sprintf("<a href='%s' target='_blank' rel='noopener'>Audio</a>", .an_esc(r$audio_url)))
    }
    arg_cell <- sprintf(
      "<div class='an-arg-cell'><span class='an-mob-lbl'>Argument</span>%s%s</div>",
      if (!is.na(arg_dt)) sprintf("<span class='an-dt'>%s</span>", .an_esc(arg_dt)) else "<span class='an-dash'>&mdash;</span>",
      if (length(arg_links)) paste0("<div class='an-sub'>", paste(arg_links, collapse = " "), "</div>") else ""
    )

    is_dec <- identical(st, "Decided")
    au_txt <- if (is_dec && !is.na(r$opinion_author) && nzchar(r$opinion_author)) {
      if (identical(tolower(r$opinion_author), "per curiam")) "Per curiam" else r$opinion_author
    } else NA_character_
    dec_dt <- if (is_dec) .an_date(r$decided_date) else NA_character_
    has_op_page <- is_dec && !is.na(r$opinion_page) && nzchar(r$opinion_page)
    has_op_pdf  <- is_dec && !is.na(r$opinion_url) && nzchar(r$opinion_url)
    op_links <- character()
    if (has_op_page) op_links <- c(op_links, sprintf("<a href='%s'>Opinion</a>", .an_esc(r$opinion_page)))
    if (has_op_pdf)  op_links <- c(op_links, sprintf("<a href='%s' target='_blank' rel='noopener'>%s</a>",
                                                     .an_esc(r$opinion_url), if (has_op_page) "PDF" else "Opinion PDF"))
    wr_html <- if (is_dec && !is.na(r$gn_writings) && nzchar(r$gn_writings))
      sprintf("<span class='an-wr'>%s</span>", .an_esc(r$gn_writings)) else ""

    op_inner <- if (!is_dec || (is.na(au_txt) && is.na(dec_dt) && !length(op_links))) {
      "<span class='an-dash'>&mdash;</span>"
    } else {
      paste0(
        if (!is.na(au_txt)) sprintf("<span class='an-au'>%s</span>", .an_esc(au_txt)) else "",
        if (!is.na(dec_dt)) sprintf("<span class='an-dt'>%s</span>", .an_esc(dec_dt)) else "",
        if (length(op_links)) paste0("<div class='an-sub'>", paste(op_links, collapse = " &middot; "), "</div>") else "",
        wr_html
      )
    }
    op_cell <- sprintf("<div class='an-op-cell'><span class='an-mob-lbl'>Opinion</span>%s</div>", op_inner)

    raw_qp <- r$qp_raw
    if ((is.na(raw_qp) || !nzchar(raw_qp)) && "qp" %in% names(r) && !is.na(r$qp) && nzchar(r$qp) && r$qp != "\u2014") {
      raw_qp <- str_squish(gsub("<[^>]+>", " ", sub("^.*?<div[^>]*>", "", r$qp)))
    }
    short_qp <- .an_short_qp(raw_qp, r$qp_short)
    qp_html <- if (!is.na(short_qp) && nzchar(short_qp)) {
      full_clean <- if (!is.na(raw_qp)) str_squish(raw_qp) else ""
      full_btn <- if (nzchar(full_clean) && nchar(full_clean) > nchar(str_squish(short_qp)) + 25L) {
        paras <- strsplit(str_trim(raw_qp), "\\n\\s*\\n+")[[1]]
        paras <- paras[nzchar(str_squish(paras))]
        phtml <- paste0("<p>", .an_esc(str_squish(paras)), "</p>", collapse = "")
        paste0("<details class='an-fullqp'><summary>Full question</summary><div class='an-qptxt'>", phtml, "</div></details>")
      } else ""
      paste0("<div class='an-blk'><span class='an-k'>Question presented</span><p class='an-qp'>",
             .an_esc(short_qp), "</p>", full_btn, "</div>")
    } else ""

    hold_html <- if (is_dec && !is.na(r$holding) && nzchar(str_squish(r$holding))) {
      paste0("<div class='an-blk'><span class='an-k hold'>Holding</span><p class='an-hold'>",
             .an_esc(str_squish(r$holding)), "</p></div>")
    } else ""

    c_items <- character()
    if (!is.na(r$counsel_pet) && nzchar(r$counsel_pet))
      c_items <- c(c_items, sprintf("<span class='an-csl-item'><span class='an-csl-role'>Petitioner</span><b>%s</b></span>",
                                    .an_esc(r$counsel_pet)))
    if (!is.na(r$counsel_resp) && nzchar(r$counsel_resp))
      c_items <- c(c_items, sprintf("<span class='an-csl-item'><span class='an-csl-role'>Respondent</span><b>%s</b></span>",
                                    .an_esc(r$counsel_resp)))
    if (!is.na(r$counsel_amicus) && nzchar(r$counsel_amicus))
      c_items <- c(c_items, sprintf("<span class='an-csl-item'><span class='an-csl-role'>Amicus</span>%s</span>",
                                    .an_esc(r$counsel_amicus)))
    if (!length(c_items)) {
      fb <- coalesce(if ("advocates" %in% names(r)) r$advocates else NA_character_,
                     if ("advocates_dc" %in% names(r)) r$advocates_dc else NA_character_)
      if (!is.na(fb) && nzchar(fb) && fb != "\u2014")
        c_items <- c(c_items, sprintf("<span class='an-csl-item'><span class='an-csl-role'>Argued by</span>%s</span>", .an_esc(fb)))
    }
    c_note <- if (identical(r$counsel_kind, "cor"))
      "<span class='an-csl-note'>(counsel of record)</span>"
    else if (identical(r$counsel_kind, "daycall"))
      "<span class='an-csl-note'>(scheduled counsel)</span>"
    else ""
    csl_html <- if (length(c_items)) {
      paste0("<div class='an-csl'>", paste(c_items, collapse = ""), c_note, "</div>")
    } else ""

    acts <- c(sprintf("<a class='an-btn pri' href='%s'>View case page &rarr;</a>", .an_esc(case_href)))
    if (has_rd) acts <- c(acts, sprintf("<a class='an-btn' href='%s'>Listen &amp; read argument</a>", .an_esc(r$reader_href)))
    else if (has_tr) acts <- c(acts, sprintf("<a class='an-btn' href='%s' target='_blank' rel='noopener'>Transcript PDF</a>", .an_esc(r$transcript_url)))
    if (has_op_page) acts <- c(acts, sprintf("<a class='an-btn' href='%s'>Read opinion</a>", .an_esc(r$opinion_page)))
    if (has_op_pdf)  acts <- c(acts, sprintf("<a class='an-btn' href='%s' target='_blank' rel='noopener'>Opinion PDF</a>", .an_esc(r$opinion_url)))
    acts_html <- paste0("<div class='an-acts'>", paste(acts, collapse = ""), "</div>")

    q_text <- tolower(str_squish(paste(
      dkt, cap, st, subj, r$Sitting, au_txt %||% "",
      r$counsel_pet %||% "", r$counsel_resp %||% "", r$counsel_amicus %||% "",
      short_qp %||% "", r$holding %||% ""
    )))

    paste0(
      sprintf("<details class='an-card' open data-sit='%s' data-st='%s' data-subj='%s' data-q='%s'>",
              .an_esc(r$Sitting), .an_esc(st), .an_esc(subj), .an_esc(q_text)),
      "<summary><div class='an-grid an-sum'>",
      sprintf("<div class='an-case-cell'><span class='an-dkt'>No. %s</span><a class='an-name' href='%s'>%s</a></div>",
              .an_esc(dkt), .an_esc(case_href), .an_esc(cap)),
      sprintf("<div class='an-st-cell'>%s</div>", st_html),
      subj_cell,
      arg_cell,
      op_cell,
      "<div class='an-chev-cell'><span class='an-chev' aria-hidden='true'>&#9656;</span></div>",
      "</div></summary>",
      "<div class='an-body'>", qp_html, hold_html, csl_html, acts_html, "</div>",
      "</details>"
    )
  }

  sit_order <- unique(d$Sitting)
  col_hdr <- paste0(
    "<div class='an-grid an-cols' aria-hidden='true'>",
    "<div>Case</div><div>Status</div>",
    if (has_subjects) "<div>Subject</div>" else "",
    "<div>Argument</div><div>Opinion</div><div></div>",
    "</div>"
  )
  sections <- vapply(sit_order, function(sit) {
    idx <- which(d$Sitting == sit)
    cards <- paste(vapply(idx, render_card, character(1)), collapse = "\n")
    sprintf(
      "<section class='an-sit' data-sit='%s'><div class='an-sit-hd'><h2>%s</h2><span class='an-cnt'>%d %s</span></div>%s%s</section>",
      .an_esc(sit), .an_esc(sit), length(idx), if (length(idx) == 1L) "case" else "cases",
      col_hdr, cards
    )
  }, character(1))

  st_counts <- table(factor(d$status, levels = STATUS_LEVELS))
  st_counts <- st_counts[st_counts > 0]
  stat_bits <- paste(sprintf("<span><b>%d</b> %s</span>",
                             as.integer(st_counts), tolower(names(st_counts))), collapse = " &middot; ")

  sit_opts <- paste0("<option value=''>All sittings</option>",
                     paste(sprintf("<option value='%s'>%s</option>", .an_esc(sit_order), .an_esc(sit_order)), collapse = ""))
  st_present <- names(st_counts)
  st_opts <- paste0("<option value=''>All statuses</option>",
                    paste(sprintf("<option value='%s'>%s</option>", .an_esc(st_present), .an_esc(st_present)), collapse = ""))
  subj_ctl <- if (has_subjects) {
    subjs <- sort(unique(d$subject[!is.na(d$subject) & nzchar(d$subject)]))
    sopts <- paste0("<option value=''>All subjects</option>",
                    paste(sprintf("<option value='%s'>%s</option>", .an_esc(subjs), .an_esc(subjs)), collapse = ""))
    paste0("<div class='an-ctl'><label for='an-subj'>Subject</label><select id='an-subj'>", sopts, "</select></div>")
  } else ""

  n <- nrow(d)
  filter_bar <- paste0(
    "<div class='an-bar' role='region' aria-label='Filter cases'>",
    "<div class='an-ctl'><label for='an-sit'>Sitting</label><select id='an-sit'>", sit_opts, "</select></div>",
    "<div class='an-ctl'><label for='an-st'>Status</label><select id='an-st'>", st_opts, "</select></div>",
    subj_ctl,
    "<div class='an-ctl grow'><label for='an-q'>Search</label>",
    "<input id='an-q' type='search' placeholder='Case, docket, counsel, or question\u2026'></div>",
    "<div class='an-bar-end'>",
    sprintf("<span class='an-count' id='an-cnt'>%d %s</span>", n, if (n == 1L) "case" else "cases"),
    "<button type='button' class='an-toggle' id='an-exp' aria-pressed='true'>Collapse all</button>",
    "</div></div>"
  )

  dek <- if (all_unscheduled)
    paste0(n, if (n == 1) " granted case" else " granted cases",
           " awaiting an argument date &mdash; filterable by status or search.")
  else
    paste0(n, if (n == 1) " case" else " cases",
           " argued or scheduled, grouped by sitting.")

  footer_html <- paste0(
    "<p class='an-foot'>Status tracks each grant from Granted through Scheduled, ",
    "Argued, and Decided (with the majority author and opinion links). ",
    "<em>Listen &amp; read</em> opens the argument with its recording and transcript; ",
    "the percentage badge is the bench&rsquo;s estimated lean toward petitioner from oral argument. ",
    "Counsel names who argued each side, or counsel of record before argument.",
    if (term >= 2016L) paste0(
      " <a href='/justices/ot", term, ".html'>The Justices in OT", term, " &rarr;</a>",
      " &middot; <a href='/justices/opinion-watch.html'>Opinion Watch &rarr;</a>"
    ) else "",
    "</p>"
  )

  crumb <- list(href = "/arguments/", label = "Arguments")
  page_title <- paste0(term_label(term - 2000L), " — Oral Arguments — Supreme Court Report")
  page_path  <- paste0("/arguments/arg_", term, ".html")
  out_path   <- file.path(out_dir, str_c("arg_", term, ".html"))

  html <- paste0(
    "<!DOCTYPE html>\n<html lang=\"en\">\n",
    page_head(page_title, site_breadcrumb_jsonld(paste0("October Term ", term), crumb),
              extra_css = paste0(ARG_TERM_CSS, "\n", .an_status_css()),
              description = paste0("October Term ", term, " oral arguments at the Supreme Court: ",
                                   n, " cases with questions presented, counsel, argument audio/transcripts, and opinions."),
              path = page_path),
    "<body>",
    site_masthead(active = "/arguments/"),
    sprintf("<main class='wrap%s' id='main'>", if (has_subjects) "" else " an-nosubj"),
    site_breadcrumb(paste0("October Term ", term), crumb),
    "<p class='kicker'>Supreme Court of the United States</p>",
    "<h1>", term_label(term - 2000L), " &mdash; Oral Arguments</h1>",
    "<p class='dek'>", dek, "</p>",
    if (nzchar(stat_bits)) paste0("<div class='an-stats'>", stat_bits, "</div>") else "",
    "<hr class='brule'>",
    filter_bar,
    paste(sections, collapse = "\n"),
    "<div class='an-empty' id='an-empty' hidden>No cases match the current filter.</div>",
    footer_html,
    "<!--PNAV--><!--/PNAV-->",
    "<p class='an-back'><a href='index.html'>&larr; All argument Terms</a></p>",
    "</main>",
    "<script>", ARG_TERM_JS, "</script>",
    "</body>\n</html>\n"
  )
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(smarten_html(html)), out_path, useBytes = TRUE)
  invisible(out_path)
}

# Styled Term index over the arg_*.html pages (case counts read back from each).
argument_index <- function(out_dir) {
  files <- list.files(out_dir, pattern = "^arg_\\d{4}\\.html$")
  if (length(files) == 0) return(invisible(NULL))
  terms <- as.integer(str_extract(files, "\\d{4}"))
  ord <- order(terms, decreasing = TRUE); files <- files[ord]; terms <- terms[ord]

  read_count <- function(f) {
    h <- paste(readLines(file.path(out_dir, f), warn = FALSE, encoding = "UTF-8"),
               collapse = " ")
    # Subtitle is "N case(s) argued or scheduled" or, for an all-unscheduled
    # Term, "N granted case(s) awaiting an argument date" -- allow the "granted".
    m <- str_match(h, "([0-9,]+)\\s+(?:granted\\s+)?cases?")[, 2]
    if (is.na(m)) NA_integer_ else as.integer(str_remove_all(m, ","))
  }
  items <- purrr::map2(files, terms, function(f, t) {
    n <- read_count(f)
    list(href = f, label = term_label(t - 2000L),
         meta = if (!is.na(n)) paste0(n, if (n == 1) " case" else " cases") else "")
  })
  pod_panel <- if (file.exists(file.path(out_dir, "podcast.xml"))) {
    tags$p(
      class = "feeds",
      tags$span(class = "flabel", "Listen as a podcast"),
      tags$a(href = "/arguments/podcast.xml", type = "application/rss+xml",
             "Oral arguments RSS feed (with chapters & transcripts)")
    )
  } else NULL
  styled_index_page(
    file.path(out_dir, "index.html"),
    title = "Oral Argument Navigator — SCOTUS",
    kicker = "Supreme Court of the United States",
    heading = "Oral Argument Navigator",
    dek = "Every granted case and when it is heard, Term by Term and sitting by sitting.",
    items = items,
    panel = pod_panel,
    active = "/arguments/",   # was back = "← All dashboards" -> "/" (wrong both ways)
    # Canonical URL for this page (see social_meta()).
    path = "/arguments/"
  )
  patch_prev_next(out_dir, "^arg_\\d{4}\\.html$", "Term",
                  key   = function(f) as.integer(str_extract(f, "\\d{4}")),
                  label = function(f) paste0("October Term ", str_extract(f, "\\d{4}")),
                  end_label = "Current Term")
  invisible(file.path(out_dir, "index.html"))
}

# Build the table (or use a prebuilt `tbl`), render a page per argued Term, and
# (re)build the index. Passing `tbl` avoids re-running the classifier when the
# caller has already built the table (e.g. to attach QP from a cache).
render_argument_nav <- function(cases = NULL, out_dir, qp_map = NULL, tbl = NULL, first_term = NULL) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  if (is.null(tbl)) tbl <- build_argument_table(cases, qp_map = qp_map)
  if (nrow(tbl) == 0) { message("No argued/scheduled grants found."); return(invisible(NULL)) }
  if (!"audio_url" %in% names(tbl)) tbl <- attach_media(tbl)   # transcript + audio links
  terms <- tbl |> distinct(term) |> filter(!is.na(term)) |> arrange(term) |> pull(term)
  # A Term's fall sitting is argued from the PRIOR docket term, so the earliest
  # Term in the archive is incomplete (we lack the term before it). Drop it so it
  # doesn't read as a data error; every later Term has both docket terms present.
  #
  # With `first_term` (the first Term the transcript index covers, from
  # render_arguments.R), that Term is the floor instead: the run fetches every
  # argued docket the index names, so from it on each Term is complete, and the
  # docket-year rule would let a lone reargued case open a Term of its own.
  if (!is.null(first_term)) {
    terms <- terms[terms >= first_term]
  } else {
    min_dkt_year <- 2000L + suppressWarnings(min(as.integer(str_sub(tbl$dkt, 1, 2)), na.rm = TRUE))
    if (length(terms) > 1) terms <- terms[terms > min_dkt_year]
  }
  for (t in terms) argument_term_page(tbl, t, out_dir)
  argument_index(out_dir)
  invisible(terms)
}
