# Read every word-count certificate twice: its text layer, and OCR of page 1.
# docs/certificate-scans-test.md. Test branch only; writes certs.rds.
suppressPackageStartupMessages({library(tidyverse); library(httr2); library(parallel)})
source("R/word_count.R")
part <- as.integer(Sys.getenv("PART")); all <- read_csv(".github/scripts/cert_scan/certificates.csv", col_types = "cc")
s <- all[(seq_len(nrow(all)) - 1) %% 8 == part - 1, ]; dir.create("pdf", FALSE); s$path <- file.path("pdf", paste0(s$dkt, ".pdf"))
get <- function(u, p) { Sys.sleep(0.75)
  ok <- tryCatch({ st <- request(u) |> req_user_agent(WORD_COUNT_UA) |> req_timeout(60) |> req_error(is_error = \(r) FALSE) |> req_perform(path = p) |> resp_status()
    st == 200L && identical(readBin(p, "raw", 4L), charToRaw("%PDF")) }, error = function(e) FALSE)
  if (!isTRUE(ok)) unlink(p); isTRUE(ok) }
read1 <- function(i) { p <- normalizePath(s$path[i]); ocr <- function(d) tryCatch({ f <- tempfile(fileext = ".png"); on.exit(unlink(f))
    pdftools::pdf_convert(p, dpi = d, pages = 1, filenames = f, verbose = FALSE); tesseract::ocr(f) }, error = function(e) "")
  t <- tryCatch(paste(suppressWarnings(pdftools::pdf_text(p)), collapse = "\n"), error = function(e) "")
  inf <- tryCatch(pdftools::pdf_info(p), error = function(e) NULL); nf <- tryCatch(nrow(pdftools::pdf_fonts(p)), error = function(e) NA_integer_)
  o3 <- ocr(300); n <- parse_word_count(t); a <- parse_word_count(o3); same <- !is.na(n) && !is.na(a) && n == a
  o2 <- if (same) NA_character_ else ocr(200); o4 <- if (same) NA_character_ else ocr(400)
  tibble(dkt = s$dkt[i], native = t, o300 = o3, o200 = o2, o400 = o4, fonts = nf, pages = inf$pages %||% NA_integer_, producer = inf$keys$Producer %||% NA_character_, creator = inf$keys$Creator %||% NA_character_) }
done <- tibble(); bad <- 0L; t0 <- Sys.time()
for (pass in 1:3) { todo <- which(!s$dkt %in% done$dkt); if (!length(todo)) break; if (pass > 1) Sys.sleep(120)
  for (ch in split(todo, ceiling(seq_along(todo) / 100))) {
    ok <- logical(length(ch)); for (k in seq_along(ch)) { ok[k] <- get(s$url[ch[k]], s$path[ch[k]]); bad <- if (ok[k]) 0L else bad + 1L
      if (bad >= 15L) { cat("throttled, pausing\n"); Sys.sleep(300); bad <- 0L } }
    r <- mclapply(ch[ok], function(i) tryCatch(read1(i), error = function(e) NULL), mc.cores = 4, mc.preschedule = FALSE)
    done <- bind_rows(done, Filter(is.data.frame, r)); saveRDS(done, "certs.rds", compress = "xz"); unlink(s$path[ch])
    cat(format(Sys.time(), "%H:%M"), "pass", pass, "read", nrow(done), "of", nrow(s), "\n")
    if (difftime(Sys.time(), t0, units = "mins") > 310) quit(status = 0) } }
