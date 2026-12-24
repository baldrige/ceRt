# What a petition says of the decision below, in excerpts classify.py reads.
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
