# What one Term's circuit petitions say about the decision below: the text after
# each "Opinions Below" heading, and every "not for publication" marking in
# context. Only excerpts are kept; they are classified later, so that a change of
# rule needs no second download. See docs/published-below-test.md.
# Env: TERM_YEAR, OUT, LIMIT. Run from the repo root.
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
source("R/qp_extract.R"); source("R/petition_signals.R")
term <- Sys.getenv("TERM_YEAR"); out <- Sys.getenv("OUT")
lim <- as.integer(Sys.getenv("LIMIT", "100000"))
HEAD_RX <- regex("(?:OPINIONS?|DECISIONS?|ORDERS?|JUDGMENTS?|RULINGS?)(?: (?:AND|&) (?:ORDERS?|JUDGMENTS?|OPINIONS?|DECISIONS?))? (?:IN THE COURTS? )?BELOW|(?:REPORTS?|CITATIONS?) (?:OF|TO) (?:THE )?(?:OPINIONS?|DECISIONS?)", ignore_case = TRUE)
MARK_RX <- regex("not (?:recommended )?for (?:full-text )?publication|unpublished|not (?:be )?published|not precedential|non-?precedential|not (?:binding )?precedent|summary order|unreported", ignore_case = TRUE)
excerpts <- function(txt) {
  x <- str_squish(txt)
  h <- str_locate_all(x, HEAD_RX)[[1]][, "end"]
  h <- h[!str_detect(str_sub(x, h + 1, h + 40), "^\\W*(?:\\.\\s?){3,}|^[ .]*\\d+ ")]   # contents entries
  m <- head(str_locate_all(x, MARK_RX)[[1]][, "start"], 12)
  list(chars = nchar(x), at = I(head(h, 8)), below = I(str_sub(x, head(h, 8) + 1, head(h, 8) + 1200)),
       mark_at = I(m), marks = I(str_sub(x, pmax(1, m - 120), m + 120)))
}
t <- read_csv("data-raw/dissent_test/targets.csv", col_types = cols(.default = "c")) |>
  filter(term_year == term, str_detect(lower, "Court of Appeals for the .* Circuit"))
raw <- readRDS(sprintf("data-raw/ot_%s.rds", term)) |> filter(dkt %in% t$dkt) |> distinct(dkt, .keep_all = TRUE)
t$url <- map_chr(raw$events, find_opening_doc_url)[match(t$dkt, raw$dkt)]
cat("OT", term, ": ", nrow(t), " petitions, ", sum(is.na(t$url)), " without a petition link\n", sep = "")
t <- t |> filter(!is.na(url), nzchar(url)) |> slice_head(n = lim)
res <- list(); failed <- 0L; streak <- 0L
for (i in seq_len(nrow(t))) {
  txt <- fetch_petition_text(t$url[i])
  if (is.na(txt)) {                     # a failed fetch is not "says nothing"
    failed <- failed + 1L; streak <- streak + 1L
    # A run of failures is the WAF: wait it out, as hammering prolongs it.
    if (streak %% 5L == 0L) Sys.sleep(120)
    if (streak >= 30L) { cat("::warning::OT", term, " stopped at ", i, "\n", sep = ""); break }
    next
  }
  streak <- 0L
  res[[t$dkt[i]]] <- excerpts(txt)
  if (i %% 100 == 0) { write_json(res, out, auto_unbox = TRUE); cat(i, "of", nrow(t), "\n") }
}
write_json(res, out, auto_unbox = TRUE)
cat("OT", term, ": ", length(res), " read, ", failed, " failed, ",
    sum(map_int(res, ~ length(.x$below)) > 0), " with an Opinions Below section\n", sep = "")
