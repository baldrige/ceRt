# OT2025 data for the second test in docs/published-below-test.md: refreshes the
# dockets still pending in the snapshot, and excerpts every paid circuit petition.
# Prints no outcomes by status. Run from the repo root. Env: OUT_DIR.
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
source("R/scotus_fetch.R"); source("R/cert_funnel.R"); source("R/petition_signals.R"); source("R/cert_model.R")
source(".github/scripts/published_test/excerpts.R")
out <- Sys.getenv("OUT_DIR"); dir.create(file.path(out, "p", "2025"), recursive = TRUE, showWarnings = FALSE)
f <- file.path(out, "ot_2025.rds")
if (!file.exists(f)) {
  s <- readRDS("data-raw/snapshot_25.rds")
  cl <- classify_petitions(s)
  want <- cl$dkt[cl$type == "paid" & !cl$outcome %in% c("granted", "denied", "gvr", "dismissed")]
  new <- fetch_cases(want)
  new <- new[lengths(new$events) > 0, ]
  cat("pending in the snapshot:", length(want), " refetched:", nrow(new), "\n")
  saveRDS(bind_rows(new, filter(s, !dkt %in% new$dkt)), f)
}
s <- readRDS(f)
t <- s |> filter(str_detect(dkt, "^25-\\d+$"), as.integer(str_remove(dkt, "25-")) < 5000,
                 str_detect(lower, "Court of Appeals for the .* Circuit"))
g <- file.path(out, "p", "2025", "petitions_2025.json")
res <- if (file.exists(g)) read_json(g) else list()
todo <- which(!t$dkt %in% names(res) & !is.na(t$petition_url) & nzchar(t$petition_url))
cat(nrow(t), "paid circuit petitions;", length(todo), "to read\n"); failed <- 0L; streak <- 0L
for (i in todo) {
  txt <- fetch_petition_text(t$petition_url[i])
  if (is.na(txt)) { failed <- failed + 1L; streak <- streak + 1L
    if (streak %% 5L == 0L) Sys.sleep(120); if (streak >= 20L) break; next }
  streak <- 0L; res[[t$dkt[i]]] <- excerpts(txt)
  if (length(res) %% 100 == 0) write_json(res, g, auto_unbox = TRUE)
}
write_json(res, g, auto_unbox = TRUE)
cat(length(res), "read,", failed, "failed\n")
