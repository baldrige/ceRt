# The dissent cues in one Term's SEPARATELY FILED appendices, for the
# dissent-below test (docs/dissent-below-test.md). Uses the shipped v2 patterns
# on the appendix alone; the petition's own cues are already in
# data-raw/petition_signals.json. Env: TERM_YEAR, OUT. Run from the repo root.
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
source("R/petition_signals.R")
term <- as.integer(Sys.getenv("TERM_YEAR")); out <- Sys.getenv("OUT")
lim <- as.integer(Sys.getenv("LIMIT", "100000"))
t <- read_csv("data-raw/dissent_test/targets.csv", col_types = cols(.default = "c")) |>
  filter(as.integer(term_year) == term, !is.na(appx)) |> slice_head(n = lim)
res <- list(); failed <- 0L; streak <- 0L
for (i in seq_len(nrow(t))) {
  txt <- vapply(str_split(t$appx[i], " ")[[1]], fetch_petition_text, "")
  if (anyNA(txt)) {                     # a failed fetch is not "no dissent"
    failed <- failed + 1L; streak <- streak + 1L
    # A run of failures is the WAF: wait it out, as hammering prolongs it.
    if (streak %% 5L == 0L) Sys.sleep(120)
    if (streak >= 30L) { cat("::warning::OT", term, " stopped at ", i, "\n", sep = ""); break }
    next
  }
  streak <- 0L
  s <- extract_petition_signals("", paste(txt, collapse = "\n"))
  res[[t$dkt[i]]] <- list(chars = s$appx_chars, byline = s$dissent_byline, toc = s$dissent_toc)
  if (i %% 100 == 0) { write_json(res, out, auto_unbox = TRUE); cat(i, "of", nrow(t), "\n") }
}
write_json(res, out, auto_unbox = TRUE)
cat("OT", term, ": ", length(res), " of ", nrow(t), " read, ", failed, " failed, ",
    sum(map_lgl(res, ~ .x$chars > 500)), " with text, ",
    sum(map_lgl(res, ~ isTRUE(.x$byline) || isTRUE(.x$toc))), " with a dissent\n", sep = "")
