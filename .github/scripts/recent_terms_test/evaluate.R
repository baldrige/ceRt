# Does training on fresher Terms improve the forecast? The plan and rule:
# docs/recent-terms-test.md. Run from the repo root. Env:
#   CORPUS_DIR  cert_corpus.rds and cert_panel.rds (OT2017-24, as shipped)
#   IN_DIR      cases-25.rds, cases-26.rds (conference run's dockets), and
#               signals.json, word_counts.json (the site's caches, merged)
#   CHECK=1     report input coverage only: no outcome is printed
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
source("R/cert_funnel.R"); source("R/petition_signals.R"); source("R/cert_model.R")
cdir <- Sys.getenv("CORPUS_DIR"); ind <- Sys.getenv("IN_DIR"); out <- "data-raw/recent_terms_test"
old <- readRDS(file.path(cdir, "cert_corpus.rds")); oldp <- readRDS(file.path(cdir, "cert_panel.rds"))

sig <- load_petition_signals(file.path(ind, "signals.json")); wc <- load_word_counts(file.path(ind, "word_counts.json"))
finish <- function(d) d |> left_join(sig, by = "dkt") |> left_join(wc, by = "dkt") |>
  mutate(cues_read = !is.na(sig_v),
         across(c(dissent_below, dissent_argued, enbanc_dissent, split_argued, dissent_below2, split_argued2), ~ coalesce(.x, FALSE)),
         gvr_ask_measured = !is.na(gvr_ask), gvr_ask = coalesce(gvr_ask, FALSE),
         term_year = 2000L + as.integer(term), granted = outcome == "granted") |> set_target("grant")
corp <- function(p) finish(assemble_term(p)) |> filter(type == "paid") |> distinct(dkt, .keep_all = TRUE)
pan  <- function(p) finish(assemble_at_risk_term(p))
f <- c(ref = "data-raw/snapshot_refresh.rds", t25 = file.path(ind, "cases-25.rds"), t26 = file.path(ind, "cases-26.rds"))
C <- map(f, corp); P <- map(f, pan)
iwalk(C, function(d, n) cat(sprintf("%s: %d paid, %d pending, cues read %.0f%%, word count %.0f%%\n", n, nrow(d),
  sum(is.na(d$label)), 100 * mean(d$cues_read[!is.na(d$label)]), 100 * mean(!is.na(d$words[!is.na(d$label)])))))
cat(sprintf("shipped corpus: cues read %.0f%%, word count %.0f%%\n", 100 * mean(!is.na(old$sig_v[old$type == "paid"])), 100 * mean(!is.na(old$words[old$type == "paid"]))))

# Late outcomes replace the archive's rows for dockets it held as pending.
ref  <- C$ref |> filter(!is.na(label)); refp <- P$ref |> filter(dkt %in% ref$dkt)
refC <- bind_rows(filter(old, !dkt %in% ref$dkt), ref);  refP <- bind_rows(filter(oldp, !dkt %in% refp$dkt), refp)
allC <- bind_rows(refC, C$t25); allP <- bind_rows(refP, P$t25)
cat("late outcomes filled in:", nrow(ref), "\n")
if (Sys.getenv("CHECK") == "1") quit(status = 0)

# Counsel records are read as of each petition's date, so one index serves
# training and test; but a version may only know the outcomes it was given.
with_tier <- function(d, src) { ix <- build_counsel_index(src); d$counsel_tier <- counsel_tier(d$counsel_key, d$date, ix); d }
fit_predict <- function(train, test, features) {
  tr <- model_frame(train, features); te <- model_frame(test, features)
  pl <- fit_platt(tr$label, suppressWarnings(loto_predict(tr, features)))
  te |> transmute(dkt, term_year, y = label, i = row_number(),
    p = unname(apply_platt(pl, suppressWarnings(predict(suppressWarnings(fit_logit(tr, features)), newdata = te, type = "response")))))
}
ll <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -(y * log(p) + (1 - y) * log(1 - p)) }
boot <- function(d, dkt, B = 2000) { g <- split(d, dkt); s <- map_dbl(g, sum); n <- lengths(g); set.seed(20261224)
  quantile(replicate(B, { i <- sample(length(s), replace = TRUE); sum(s[i]) / sum(n[i]) }), c(.025, .975)) }

run <- function(what, features, cur, refd, full, t26) {
  # 1. OT2026
  src <- list(current = old, refreshed = refC, `refreshed + OT2025` = allC)
  tr  <- list(current = cur, refreshed = refd, `refreshed + OT2025` = full)
  R <- imap(tr, function(d, n) { s <- src[[n]]
    # The live index knows the outcomes a version was trained on, no others.
    fit_predict(with_tier(d, s), with_tier(t26, s), features) })
  y <- R[[1]]$y; dk <- R[[1]]$dkt
  one <- imap_dfr(R, function(r, n) { stopifnot(identical(r$dkt, dk)); d <- ll(y, r$p) - ll(y, R[[1]]$p); q <- boot(d, dk)
    tibble(version = n, n = length(y), granted = sum(y), expected = round(sum(r$p), 1), logloss = mean(ll(y, r$p)),
           change = mean(d), lo95 = q[1], hi95 = q[2], ap = average_precision(y, r$p), auc = auc_roc(y, r$p)) })
  cat("\n=== ", what, ", test 1: OT2026 ===\n", sep = ""); print(as.data.frame(one |> mutate(across(where(is.double), ~ round(.x, 5)))), width = 200)
  # 2. Backtest, on the filled-in outcomes
  d <- with_tier(full, allC)
  b <- map_dfr(2020:2025, function(t) { te <- filter(d, term_year == t)
    a <- fit_predict(filter(d, term_year < t - 1), te, features); z <- fit_predict(filter(d, term_year < t), te, features)
    tibble(dkt = z$dkt, term = t, y = z$y, p_short = a$p, p_long = z$p) }) |> mutate(d = ll(y, p_long) - ll(y, p_short))
  cat("\n=== ", what, ", test 2: does the latest Term help? ===\n", sep = "")
  print(as.data.frame(b |> group_by(term) |> summarise(n = n(), granted = sum(y), expected_without = round(sum(p_short), 1),
    expected_with = round(sum(p_long), 1), change = round(mean(d), 5))))
  q <- boot(b$d, b$dkt); cat(sprintf("pooled log loss change %.5f [%.5f, %.5f]\n", mean(b$d), q[1], q[2]))
  v <- if (one$change[3] < 0 && mean(b$d) < 0) "refreshed + OT2025" else if (one$change[2] < 0) "refreshed alone" else "no change"
  cat("RULE, ", what, ": ", v, "\n", sep = "")
  mutate(one, model = what, backtest = mean(b$d), rule = v, .before = 1)
}
res <- bind_rows(run("baseline", BASELINE_FEATURES, old, refC, allC, C$t26),
                 run("at-risk", ATRISK_FEATURES, oldp, refP, allP, P$t26))
write_csv(res, file.path(out, "results.csv"))
