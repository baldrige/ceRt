# Fetch the text of every paid, resolved petition in one archive (OCR'd where the
# PDF has no usable text layer) and of the word-count certificates that need
# re-reading, and save them for docs/petition-readers-test.md. Test branch only.
suppressPackageStartupMessages({library(tidyverse); library(httr2); library(pdftools); library(jsonlite); library(parallel)})
source("R/cert_funnel.R"); source("R/conference_dash.R"); source("R/petition_signals.R"); source("R/word_count.R")
term <- Sys.getenv("TERM_YEAR"); part <- as.integer(Sys.getenv("PART", "1")); parts <- as.integer(Sys.getenv("PARTS", "1"))
f <- switch(term, refresh = "data-raw/snapshot_refresh.rds", closed2025 = "data-raw/closed_2025.rds", sprintf("data-raw/ot_%s.rds", term))
stopifnot(requireNamespace("tesseract", quietly = TRUE))
cases <- readRDS(f)
sel <- cases |> left_join(classify_petitions(cases) |> select(dkt, outcome), by = "dkt") |>
  filter(funnel_case_type(dkt) == "paid", outcome %in% c("granted", "denied", "gvr", "dismissed")) |>
  distinct(dkt, .keep_all = TRUE) |>
  mutate(url = map_chr(events, find_petition_url), wurl = map_chr(events, find_word_count_url)) |>
  select(dkt, url, wurl) |> filter((row_number() - 1) %% parts == part - 1)
old <- fromJSON("data-raw/word_counts.json", simplifyDataFrame = FALSE)
sel$need_w <- !is.na(sel$wurl) & map_lgl(sel$dkt, ~ is.na(word_count_of(old[[.x]])) || word_count_suspect(old[[.x]]))
cat(term, "petitions", nrow(sel), "with a PDF", sum(!is.na(sel$url)), "certificates to re-read", sum(sel$need_w), "\n")
dir.create("pdf", showWarnings = FALSE)
get <- function(url, to) {
  .pace_petition()
  st <- tryCatch(request(url) |> req_user_agent(PETITION_UA) |> req_timeout(90) |> req_error(is_error = \(r) FALSE) |>
                   req_perform(path = to) |> resp_status(), error = function(e) NA_integer_)
  ok <- isTRUE(st == 200L) && identical(tryCatch(readBin(to, "raw", 4L), error = function(e) raw()), charToRaw("%PDF"))
  if (!ok) unlink(to); ok
}
jobs <- bind_rows(sel |> filter(!is.na(url), nzchar(url)) |> transmute(dkt, kind = "pet", url),
                  sel |> filter(need_w) |> transmute(dkt, kind = "cert", url = wurl)) |>
  mutate(path = file.path("pdf", paste0(dkt, ".", kind, ".pdf")), done = FALSE)
t0 <- Sys.time()
for (pass in 1:4) {
  if (pass > 1) { if (sum(!jobs$done) <= 3) break; cat("pass", pass, "left", sum(!jobs$done), "\n"); Sys.sleep(300) }
  bad <- 0L
  for (i in which(!jobs$done)) {
    jobs$done[i] <- get(jobs$url[i], jobs$path[i]); bad <- if (jobs$done[i]) 0L else bad + 1L
    if (bad >= 15L) { cat("throttled at", i, "- pausing\n"); Sys.sleep(300); bad <- 0L }
    if (difftime(Sys.time(), t0, units = "mins") > 150) break
  }
}
cat("downloaded", sum(jobs$done), "of", nrow(jobs), "\n")
read1 <- function(i) {
  p <- jobs$path[i]
  if (jobs$kind[i] == "pet") {
    pages <- in_child(function(p) suppressWarnings(pdftools::pdf_text(p)), list(normalizePath(p)), 60) %||% character()
    ok <- text_layer_usable(pages)
    list(text = if (ok) paste(pages, collapse = "\n") else read_petition_pdf(p), native_ok = ok, pages = length(pages))
  } else {
    p <- normalizePath(p)
    t <- paste(in_child(function(p) suppressWarnings(pdftools::pdf_text(p)), list(p), 60) %||% "", collapse = "\n")
    if (is.na(parse_word_count(t))) {
      o <- paste(in_child(function(p) pdftools::pdf_ocr_text(p, pages = 1), list(p), 120) %||% "", collapse = "\n")
      if (!is.na(parse_word_count(o)) || nchar(str_squish(t)) < 20) t <- o
    }
    list(text = t, native_ok = NA, pages = NA_integer_)
  }
}
k <- which(jobs$done); out <- tibble()
for (ch in split(k, ceiling(seq_along(k) / 200))) {
  r <- mclapply(ch, function(i) tryCatch(read1(i), error = function(e) NULL), mc.cores = 4, mc.preschedule = FALSE)
  good <- map_lgl(r, is.list); j <- ch[good]; r <- r[good]
  out <- bind_rows(out, tibble(dkt = jobs$dkt[j], kind = jobs$kind[j], text = map_chr(r, "text"), native_ok = map_lgl(r, "native_ok"), pages = map_int(r, ~ as.integer(.x$pages))))
  saveRDS(list(sel = sel, texts = out, failed = jobs$dkt[!jobs$done]), "texts.rds", compress = "xz")
  cat(format(Sys.time(), "%H:%M"), "read", nrow(out), "of", length(k), "\n")
}
cat("DONE", term, "read", nrow(out), "| petitions OCR'd", sum(out$kind == "pet" & !out$native_ok), "| still unreadable", sum(out$kind == "pet" & nchar(out$text) < 2000), "| failed downloads", sum(!jobs$done), "\n")
