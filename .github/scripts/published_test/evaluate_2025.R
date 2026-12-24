# The second test in docs/published-below-test.md: trained on OT2017-24, does
# "known to be unpublished" improve the OT2025 forecast? Run from the repo root.
# Env: CORPUS_DIR (corpus and panel caches), OUT_DIR (ot_2025.rds and gh-pages
# cue caches), SHUFFLE=1 (dry run: OT2025 outcomes AND statuses dealt at random).
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
source("R/cert_funnel.R"); source("R/petition_signals.R"); source("R/cert_model.R")
dir <- "data-raw/published_test"; cdir <- Sys.getenv("CORPUS_DIR"); out <- Sys.getenv("OUT_DIR")
shuffle <- Sys.getenv("SHUFFLE") == "1"; DONE <- c("granted", "denied", "gvr", "dismissed")
old <- readRDS(file.path(cdir, "cert_corpus.rds")); panel <- readRDS(file.path(cdir, "cert_panel.rds"))

# ---- OT2025, with the cues the site has read since the signals file was built ----
newer <- load_petition_signals(file.path(out, "conferences_petition_signals_cache.json"))
sig <- load_petition_signals() |> filter(str_starts(dkt, "25-"))
sig <- bind_rows(sig, filter(newer, str_starts(dkt, "25-"), !dkt %in% sig$dkt))
# The site's counts for OT2025, after enrich_word_counts.R retried the missing ones.
wc <- load_word_counts(file.path(out, "word_counts_2025.json")) |> filter(!is.na(words))
finish <- function(d) d |> left_join(sig, by = "dkt") |> left_join(wc, by = "dkt") |>
  mutate(cues_read = !is.na(sig_v),
         across(c(dissent_below, dissent_argued, enbanc_dissent, split_argued, dissent_below2, split_argued2), ~ coalesce(.x, FALSE)),
         gvr_ask_measured = !is.na(gvr_ask), gvr_ask = coalesce(gvr_ask, FALSE), term_year = 2025L)
f25 <- file.path(out, "ot_2025.rds")
new <- finish(assemble_term(f25) |> filter(type == "paid")) |> set_target("grant")
cat("OT2025 paid petitions:", nrow(new), " still pending:", sum(is.na(new$label)),
    " petition cues read:", sum(new$cues_read), " word count known:", sum(!is.na(new$words)), "\n")
pan25 <- assemble_at_risk_term(f25)

ix <- build_counsel_index(bind_rows(old, new))
tier <- function(d) { d$counsel_tier <- counsel_tier(d$counsel_key, d$date, ix); d }

# ---- status ------------------------------------------------------------------------
p1 <- read_json(file.path(dir, "petition_status.json")); c1 <- read_json(file.path(dir, "cl_status.json"))
s2 <- read_json(file.path(dir, "status_2025.json"))
circ <- read_csv("data-raw/dissent_test/targets.csv", col_types = cols(.default = "c")) |>
  filter(str_detect(lower, "Court of Appeals for the .* Circuit")) |> pull(dkt)
circ25 <- readRDS(f25) |> filter(str_detect(coalesce(lower, ""), "Court of Appeals for the .* Circuit")) |> pull(dkt)
pick <- function(p, c) if (p != "unclear") p else if (c %in% c("published", "unpublished")) c else "unclear"
st <- c(setNames(map_chr(circ, ~ pick(p1[[.x]] %||% "unclear", if (length(c1[[.x]])) str_to_lower(c1[[.x]][[3]]) else "unclear")), circ),
        setNames(map_chr(circ25, ~ if (is.null(s2[[.x]])) "unclear" else pick(s2[[.x]]$pet, s2[[.x]]$cl)), circ25))
if (shuffle) { set.seed(7); i <- names(st) %in% circ25; st[i] <- sample(st[i])
  ok <- !is.na(new$label); new$label[ok] <- sample(new$label[ok]) }
mark <- function(d) d |> mutate(status = unname(st[dkt]), circuit = !is.na(status), unpub = coalesce(status == "unpublished", FALSE))
old <- mark(tier(old)); new <- mark(tier(new))

# ---- the test ------------------------------------------------------------------------
predict_new <- function(train, test, features) {
  tr <- model_frame(train, features); te <- model_frame(test, features)
  pl <- fit_platt(tr$label, suppressWarnings(loto_predict(tr, features)))
  te$p <- apply_platt(pl, suppressWarnings(predict(suppressWarnings(fit_logit(tr, features)), newdata = te, type = "response")))
  te
}
ll <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -(y * log(p) + (1 - y) * log(1 - p)) }
compare <- function(train, test, features, what) {
  a <- predict_new(train, test, features); b <- predict_new(train, test, c(features, "unpub"))
  stopifnot(identical(a$dkt, b$dkt))
  r <- tibble(dkt = a$dkt, y = a$label, p0 = a$p, p1 = b$p) |> left_join(distinct(test, dkt, status, circuit, unpub), by = "dkt") |>
    mutate(d = ll(y, p1) - ll(y, p0))
  rows <- split(seq_len(nrow(r)), r$dkt); set.seed(20261224)
  bs <- replicate(2000, { i <- unlist(rows[sample(length(rows), replace = TRUE)], use.names = FALSE)
    c(ll = mean(r$d[i]), ap = average_precision(r$y[i], r$p1[i]) - average_precision(r$y[i], r$p0[i]),
      auc = auc_roc(r$y[i], r$p1[i]) - auc_roc(r$y[i], r$p0[i])) })
  cat("\n=== ", what, ": ", nrow(r), " rows, ", sum(r$y), " granted ===\n", sep = "")
  print(tibble(measure = c("log loss", "AP", "AUC"),
    current = c(mean(ll(r$y, r$p0)), average_precision(r$y, r$p0), auc_roc(r$y, r$p0)),
    with_status = c(mean(ll(r$y, r$p1)), average_precision(r$y, r$p1), auc_roc(r$y, r$p1))) |>
    mutate(change = with_status - current, lo95 = apply(bs, 1, quantile, .025), hi95 = apply(bs, 1, quantile, .975)) |>
    mutate(across(where(is.double), ~ sprintf("%.5f", .x))))
  print(r |> group_by(court = if_else(circuit, status, "not a circuit")) |>
    summarise(n = n(), granted = sum(y), expected_now = round(sum(p0), 1), expected_with = round(sum(p1), 1),
              rate = round(mean(y), 4), forecast_now = round(mean(p0), 4), forecast_with = round(mean(p1), 4)))
  r
}
r <- compare(old, new, BASELINE_FEATURES, "baseline (decides)")
m <- summary(glm(y ~ offset(qlogis(p0)) + unpub, binomial, r, subset = circuit))$coefficients
cat("\ncoefficient beside the current forecast, circuit petitions:\n"); print(round(m, 4))
p <- pnorm(m["unpubTRUE", 3]); d <- mean(r$d)
cat(sprintf("\n(1) coefficient %.3f, one-sided p = %.4f; (2) log loss change %.5f\nVERDICT: %s\n", m["unpubTRUE", 1], p, d,
            if (d >= 0) "FAIL" else if (p < .05) "PASS" else "INCONCLUSIVE"))
if (!shuffle) {
  write_csv(r |> mutate(across(c(p0, p1, d), ~ round(.x, 5))), file.path(dir, "results_2025.csv"))
  pn <- finish(select(pan25, -any_of(c(names(sig)[-1], "words", "term_year", "gvr_ask_measured"))))
  if (!"label" %in% names(pn)) pn <- set_target(pn, "grant")
  invisible(compare(mark(tier(panel)), mark(tier(pn)), ATRISK_FEATURES, "at-risk (reported only)"))
}
