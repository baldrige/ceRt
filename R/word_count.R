# word_count.R -----------------------------------------------------------------
# The petition's length as the filer certified it. Rule 33.1(h) requires every
# booklet-format petition to carry a certificate stating its word count, and
# the Clerk dockets it as its own document ("Certificate of Word Count", or a
# "Certificate of Compliance") beside the petition -- or, for the Solicitor
# General and some private filers, inside the proof of service. 91-94% of paid
# petitions across OT19/22/24 carry a separate certificate (measured
# 2026-09-11); it is a page or two, and 14 of 15 sampled parsed on the first
# pattern (the fifteenth was a scanned image, which OCR now reads).
#
# Why this and not the petition text's length: the text length counts the
# appendix whenever it is bound into the same PDF, which 2 petitions in 7 do
# and which is itself a grant-correlated house style. The certified count is
# the body alone, under the Rule's own exclusions, and reads directly against
# the 9,000-word limit.
#
# Same shape as the QP and petition-signal resolvers: a JSON cache keyed by
# docket, incremental and resumable, `max_new` new fetches per run.

suppressPackageStartupMessages({
  library(tidyverse); library(httr2); library(pdftools); library(jsonlite)
})

WORD_COUNT_UA <- "Mozilla/5.0 (ceRt SCOTUS research; +https://supremecourt.report)"
WORD_COUNT_DOC_RE <- "(?i)word\\s*count|certificate\\s+of\\s+compliance"
# The Solicitor General dockets no separate certificate: its Rule 33.1(h)
# certification sits inside the "Proof of Service" document (6 of 6 sampled
# OT24 SG petitions, all parsing). Private filers sometimes combine the two the
# same way, so the proof of service is the fallback for anyone.
WORD_COUNT_FALLBACK_RE <- "(?i)proof\\s+of\\s+service|^\\s*certificate\\b"

# URL of the document that carries the petition's word-count certificate, from
# an `events` tibble in either layout (Document_k/links_k for the archive,
# docs_k/links_k for the JSON build): a "Certificate of Word Count" when one is
# docketed, else the proof of service. Only the "Petition for a writ of
# certiorari filed" entry is read, so a certificate filed with a later brief is
# never mistaken for it. NA when there is neither.
find_word_count_url <- function(events) {
  if (!is.data.frame(events) || nrow(events) == 0) return(NA_character_)
  pcol <- intersect(c("Proceedings and Orders", "text", "Text"), names(events))[1]
  desc_cols <- str_subset(names(events), "^(docs_|Document_)")
  link_cols <- str_subset(names(events), "^links_")
  if (is.na(pcol) || !length(desc_cols) || !length(link_cols)) return(NA_character_)
  rows <- which(str_detect(coalesce(events[[pcol]], ""),
                           "(?i)^Petition for a writ of certiorari filed"))
  for (rx in c(WORD_COUNT_DOC_RE, WORD_COUNT_FALLBACK_RE)) for (i in rows) {
    descs <- unlist(events[i, desc_cols], use.names = FALSE)
    links <- unlist(events[i, link_cols], use.names = FALSE)
    hit <- which(!is.na(descs) & str_detect(descs, rx))
    hit <- hit[hit <= length(links)]
    if (length(hit) && !is.na(links[hit[1]]) && nzchar(links[hit[1]])) return(links[hit[1]])
  }
  NA_character_
}

# The stated count. "contains 8,608 words", "consists of 7,446 words", "a total
# of 2,559 words", "8996 words" -- the verb varies and the comma is optional.
# The first number that precedes "words" wins; a certificate quotes only one.
# NA when nothing matches (a scanned certificate, or an empty fetch).
#
# The thousands separator arrives damaged: "8, 796 words", "8 ,803", "8.436",
# "8;983", "8 108". Until 2026-12-24 only a clean comma was read, and each of
# those was cached as its last three digits -- 165 of the 282 training petitions
# held at under 1,000 words, Cunningham v. Cornell's 8,436 as 436. So the
# damaged forms are read first, and a bare three-digit number counts only when
# what precedes it is a word: after "8,g" or "\\2." or a stray bracket it is the
# tail of a number the scan mangled, and NA is the honest reading.
RX_WORD_COUNT_SPLIT <- "(?i)(?<![\\d.,])(\\d{1,2})(?:\\s?[,.;:'\u2019]\\s?|\\s)(\\d{3})\\s*words?\\b"
RX_WORD_COUNT <- "(?i)(?:^|[a-z(]{2,}[:;]?\\s*|[_\u2014\u2013-]\\s+)(\\d{3,5})\\s*words?\\b"
# Some text layers put a space between every character ("8 , 4 9 6 w o r d s")
# or break "words" across a line; a second pass over the text with every space
# removed catches those.
RX_WORD_COUNT_TIGHT <- "(?i)(?:^|[a-z]{2})(\\d{1,2}[,.;:]\\d{3}|\\d{3,5})words?"
# What sits between the number and "words" on some certificates, and a phrase
# that puts a number there which is not the count: "contains [4,796] words",
# "8,875 (eight thousand ...) words", "3,710 ___ words", "the petition word count
# is 1062"; "falls below the 9,000 word limit" (26-719, held as 9,000).
.tidy_count_text <- function(t) {
  t |>
    str_remove_all("(?i)\\bword(\\s*perfect)?\\s+(19|20)\\d\\d(?!\\d)") |>
    str_remove_all("(?i)\\(?\\b\\d[\\d,. ]*\\)?[\\s-]*words?([\\s-]+words?)*[\\s-]+(limit|maximum|cap)\\w*") |>
    str_remove_all("(?i)\\b(limits?|limited|exceed|(?<!no )(less|fewer) than)\\b[^.;]{0,50}?\\b9[,.]?000\\s+words?\\b") |>
    str_replace_all("[\\[(]\\s*(\\d{1,2}[,. ]*\\d{3})\\s*[\\])](?=\\s*words?\\b)", "\\1") |>
    str_replace_all("(?i)\\b(contain|comprise)s?\\s+just\\s+(\\d{1,2},?\\d{3})\\b(?!\\s*words?\\b)", "contains \\2 words") |>
    str_replace_all("(?i)(\\d)\\s+(total|countable)\\s+(?=words\\b)", "\\1 ") |>
    str_replace_all("(?i)(\\d)\\s*\\([a-z][a-z ,-]{5,70}\\)\\s*(?=words?\\b)", "\\1 ") |>
    str_replace_all("(?i)(\\d)\\s*[.,_\u2014\u2013-]+\\s*(?=words?\\b)", "\\1 ") |>
    str_replace_all("(?i)\\bword\\s+count\\s*(?:is|of|:)\\s*(?:about\\s+|approximately\\s+)?(\\d{1,2},?\\d{3})\\b(?!\\s*words?\\b)", "contains \\1 words") |>
    str_replace_all("(?i)\\btotal\\s+number\\s+of\\s+words\\b.{0,330}?\\bis\\s*:?\\s*(\\d{4}|\\d{1,2},\\d{3})\\b(?!\\s*words?\\b)", "contains \\1 words") |>
    str_replace_all("(?i)\\bnumber\\s+of\\s+words\\s+(?:in|contained\\s+in)\\s+[a-z ]{3,60}?\\s+is\\s*:?\\s*(\\d{1,2},?\\d{3})\\b(?!\\s*words?\\b)", "contains \\1 words")
}
parse_word_count <- function(text) {
  t <- .tidy_count_text(str_squish(text %||% ""))
  at <- function(rx) str_locate(t, rx)[, "start"]
  s <- str_match(t, RX_WORD_COUNT_SPLIT)
  m <- str_match(t, RX_WORD_COUNT)[, 2]
  # Whichever comes first; the split form wins a tie, since the bare form can
  # only be reading its tail.
  if (!is.na(s[1, 1]) && (is.na(m) || at(RX_WORD_COUNT_SPLIT) <= at(RX_WORD_COUNT) + 25))
    m <- paste0(s[1, 2], s[1, 3])
  m2 <- str_match(str_remove_all(t, "\\s"), RX_WORD_COUNT_TIGHT)[, 2]
  m <- ifelse(is.na(m), m2, m)
  # No count starts with a zero: "0,452" is 5,452 misread by OCR.
  if (length(m) == 1L && !is.na(m) && str_starts(m, "0")) m <- NA_character_
  # Three digits stuck to a letter are the tail of a mangled number ("E833" for
  # a handwritten 8,833).
  if (length(m) == 1L && !is.na(m) && str_detect(m, "^\\d{3}$") && str_detect(t, paste0("[A-Za-z]", m, "\\b"))) m <- NA_character_
  n <- suppressWarnings(as.integer(str_remove_all(m, "[^0-9]")))
  # A count under 100 or over 40,000 is not a petition's; treat as unparsed.
  out <- ifelse(!is.na(n) & n >= 100 & n <= 40000, n, NA_integer_)
  # Exactly one integer, always: a zero-length text (a download that returned
  # nothing) fell through the matchers as a zero-length result, the cache
  # wrote it as {} (52 entries on 2026-09-14), and every reader that expected
  # one number stopped -- including the docket-page render, which then
  # published a dashboard with no pages behind its new dockets.
  if (length(out) != 1L) NA_integer_ else as.integer(out)
}

# The text of a scanned certificate whose count two passes agree on, or `txt`
# with no count. One pass is not enough: checked by eye on 2026-12-25, the
# default 600 dpi read a 5 in one printer's type as 0 or 9 ("5,452" as "0,452"),
# and 300 dpi read a faint 3,549 as 8,549 and a handwritten 8,995 as 3,995.
# `read(dpi)` returns the OCR text at that resolution.
.ocr_count_text <- function(read, txt = "") {
  seen <- list()
  for (dpi in c("300", "200", "400")) {
    o <- read(as.numeric(dpi)); w <- parse_word_count(o)
    if (!is.na(w) && w %in% unlist(lapply(seen, `[[`, "w"))) return(o)
    seen[[dpi]] <- list(w = w, o = o)
  }
  # No two agree. Keep words that hold no count, so the reading is NA.
  none <- purrr::detect(seen, function(x) is.na(x$w))
  if (!is.null(none) && nchar(none$o) > nchar(txt)) none$o else txt
}

fetch_word_count_text <- function(url) {
  failed <- structure("", failed = TRUE)   # nothing came down: not a reading
  if (is.na(url) || !nzchar(url)) return(failed)
  tf <- tempfile(fileext = ".pdf")
  on.exit(unlink(tf), add = TRUE)
  ok <- tryCatch({
    st <- request(url) |> req_user_agent(WORD_COUNT_UA) |> req_timeout(60) |>
      req_error(is_error = \(resp) FALSE) |> req_perform(path = tf) |> resp_status()
    st == 200L && identical(readBin(tf, "raw", 4L), charToRaw("%PDF"))
  }, error = function(e) FALSE)
  if (!isTRUE(ok)) return(failed)
  txt <- tryCatch(paste(suppressWarnings(pdf_text(tf)), collapse = "\n"), error = function(e) "")
  # A scanned certificate (a page image, no text layer) is common in the older
  # terms -- 2 of 6 sampled from OT19 -- and a garbage text layer ("^POOwords")
  # is the same problem wearing text. Either way the count did not parse, the
  # document is a page or two: OCR the first page.
  if (is.na(parse_word_count(txt)) && file.exists(tf) && file.size(tf) > 0 &&
      requireNamespace("tesseract", quietly = TRUE)) {
    txt <- .ocr_count_text(function(dpi) tryCatch(
      paste(suppressWarnings(pdftools::pdf_ocr_text(tf, pages = 1, dpi = dpi)), collapse = "\n"),
      error = function(e) ""), txt)
  }
  txt
}

# Without the tesseract R package a scanned certificate reads as nothing, and
# reads that way every night: none of the live jobs installed it, so by
# 2026-12-24 some 95 of OT2026's 743 cached counts were blank and the log called
# them throttled downloads. Say so instead.
warn_no_ocr <- function() if (!requireNamespace("tesseract", quietly = TRUE))
  cat("::warning::word counts: the tesseract package is not installed; scanned certificates cannot be read\n")

# Resolve certified word counts for `dkts` (with matching certificate `urls`),
# backed by a JSON cache keyed by docket: {words: int|null, chars: int}. A
# docket whose certificate yielded no count is cached too (words null), so it
# is not re-fetched. Returns tibble(dkt, words) with NA where unresolved or
# unparsed. `pace` seconds between fetches keeps a corpus pass polite.
#
# `retry_unparsed` re-fetches cached dockets that hold no count: an empty
# download (a corpus pass paced at 0.25 s between fetches came back empty for
# 8,593 of 9,514 on 2026-09-11 -- the per-IP rate limit CLAUDE.md warns about
# for the docket JSON applies to the PDFs too), or text the parser could not
# read, which a widened pattern or the OCR fallback may now handle. A
# certificate that genuinely states no number costs one fetch per pass.
#
# `max_consecutive_empty`: once that many downloads in a row come back with no
# text, the runner's IP is being throttled and every further fetch this run
# would only write another empty entry -- the first conferences.yml run after
# this shipped (2026-09-12) had already pulled ~1,200 petition PDFs for QPs and
# cues, and all 595 certificates it then fetched came back empty. Stop, keep
# what was learned, and let the next run (with retry_unparsed) take the rest.
#
# An entry the pre-2026-12-24 parser cached at under 1,000 words may be the tail
# of a longer number (see RX_WORD_COUNT_SPLIT), and carries no `v`; it is
# fetched again, once.
#
# v3 (2026-12-25): "contains fewer than 9000 words (...), that is, no more than
# 6801 words" was read as 9,000, and a certificate citing 28 U.S.C. 1746 or
# naming "Word 2007" as that number. Entries at such a number are fetched again,
# once. site_word_counts() in cert_model.R applies the same rule.
WORD_COUNT_VERSION <- 3L
word_count_suspect <- function(entry) {
  w <- word_count_of(entry)
  v <- as.integer(entry$v %||% 1L)
  !is.na(w) && ((v < 2L && w < 1000L) || (v < 3L && w %in% c(9000L, 1746L, 2000:2030)))
}
resolve_word_counts <- function(dkts, urls, cache_path, max_new = 0L, pace = 0.75,
                                retry_unparsed = FALSE, max_consecutive_empty = 10L) {
  cache <- if (file.exists(cache_path)) fromJSON(cache_path, simplifyDataFrame = FALSE) else list()
  is_cached <- function(dk) !is.null(cache[[dk]]) && !word_count_suspect(cache[[dk]]) &&
    (!retry_unparsed || !is.na(word_count_of(cache[[dk]])))
  todo <- dkts[!vapply(dkts, is_cached, logical(1)) & !is.na(urls) & nzchar(urls)]
  todo <- head(unique(todo), max_new)
  if (length(todo)) {
    warn_no_ocr()
    message("word counts: fetching ", length(todo), " of ",
            sum(!vapply(dkts, is_cached, logical(1))), " uncached (cap ", max_new, ")")
    url_of <- setNames(urls, dkts)
    empties <- 0L
    for (i in seq_along(todo)) {
      dk <- todo[i]
      txt <- fetch_word_count_text(url_of[[dk]])
      # An unparsed count is written as JSON null, not the string "NA" that
      # jsonlite's default would emit for an NA integer.
      # Exactly one integer or NA, never a length-0 result: an empty download
      # once wrote {"words": {}} (2026-09-14, 52 entries; again 09-16, five),
      # and a reader that expected a scalar fell over the whole cache.
      w <- parse_word_count(txt)
      if (length(w) != 1L) w <- NA_integer_
      # A failed download is not recorded: whatever was there stays, and the
      # docket is tried again. A document that came down but holds no readable
      # count is recorded as blank.
      failed <- isTRUE(attr(txt, "failed"))
      if (!failed) cache[[dk]] <- list(words = w, chars = nchar(txt), v = WORD_COUNT_VERSION)
      empties <- if (failed) empties + 1L else 0L
      if (empties >= max_consecutive_empty) {
        message("word counts: ", empties, " failed downloads in a row after ", i,
                " fetch(es) -- throttled; stopping this run (retry next run)")
        break
      }
      if (i %% 100 == 0) { write_json(cache, cache_path, auto_unbox = TRUE, na = "null"); message("  ...", i, "/", length(todo)) }
      if (pace > 0) Sys.sleep(pace)
    }
    write_json(cache, cache_path, auto_unbox = TRUE, na = "null")
    message("word counts: ", sum(!is.na(vapply(todo[seq_len(i)], function(d) word_count_of(cache[[d]]), integer(1)))),
            " parsed of ", i, " fetched")
  }
  # A suspect count that could not be fetched again is unknown, not a number.
  tibble(dkt = dkts, words = vapply(dkts, function(dk)
    if (word_count_suspect(cache[[dk]])) NA_integer_ else word_count_of(cache[[dk]]), integer(1), USE.NAMES = FALSE))
}

# The integer count out of a cache entry: NA for a missing entry, a null, or
# the string "NA" the first corpus pass wrote.
word_count_of <- function(entry) {
  w <- if (is.list(entry)) entry$words else NULL
  # NULL, a JSON null, the string "NA" the first pass wrote, the {} of
  # 2026-09-14, or anything but a single value: no count. A missing count is
  # what `retry_unparsed` re-fetches, so a malformed entry heals on the next
  # pass rather than needing the cache edited.
  if (is.null(w) || is.list(w) || length(w) != 1L) return(NA_integer_)
  suppressWarnings(as.integer(w))
}

# The committed corpus-wide file (data-raw/word_counts.json) is read by
# load_word_counts() in cert_model.R, which needs no pdftools -- the model is
# scored from many entry points that never fetch a PDF. attach_word_counts(),
# which merges counts into a signals map, lives there too, for the same reason.
