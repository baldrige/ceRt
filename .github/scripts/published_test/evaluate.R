# Does knowing the decision below was unpublished improve the forecast? The
# question, the rules and what counts as success: docs/published-below-test.md.
# Run from the repo root. Env: CORPUS_DIR (corpus and panel caches), B (bootstrap
# draws), SHUFFLE=1 (dry run: statuses dealt at random among circuit petitions).
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
source("R/cert_funnel.R"); source("R/petition_signals.R"); source("R/cert_model.R")
dir <- "data-raw/published_test"; B <- as.integer(Sys.getenv("B", "2000"))
cdir <- Sys.getenv("CORPUS_DIR", "data-raw"); shuffle <- Sys.getenv("SHUFFLE") == "1"
corpus <- readRDS(file.path(cdir, "cert_corpus.rds")); panel <- readRDS(file.path(cdir, "cert_panel.rds"))
ix <- build_counsel_index(corpus)
corpus$counsel_tier <- counsel_tier(corpus$counsel_key, corpus$date, ix)
panel$counsel_tier  <- counsel_tier(panel$counsel_key, panel$date, ix)

# ---- status of each decision below ---------------------------------------------
pet <- read_json(file.path(dir, "petition_status.json"))
cl  <- read_json(file.path(dir, "cl_status.json"))
t <- read_csv("data-raw/dissent_test/targets.csv", col_types = cols(.default = "c")) |>
  filter(str_detect(lower, "Court of Appeals for the .* Circuit")) |>
  mutate(pet = map_chr(dkt, ~ pet[[.x]] %||% "unclear"),
         cls = map_chr(dkt, ~ if (length(cl[[.x]])) str_to_lower(cl[[.x]][[3]]) else "unclear"),
         cls = if_else(cls %in% c("published", "unpublished"), cls, "unclear"),
         cl_match = cls != "unclear")
if (shuffle) { set.seed(7); i <- sample(nrow(t)); t[c("pet", "cls", "cl_match")] <- t[i, c("pet", "cls", "cl_match")] }
t <- t |> mutate(both = if_else(pet == "unclear", cls, pet),
                 u_pet = pet == "unpublished", u_cl = cls == "unpublished", u_both = both == "unpublished")
KEEP <- c("pet", "cls", "both", "cl_match", "u_pet", "u_cl", "u_both")
add <- function(d) d |> left_join(select(t, dkt, all_of(KEEP)), by = "dkt") |>
  mutate(circuit = !is.na(pet), across(c(cl_match, u_pet, u_cl, u_both), ~ coalesce(.x, FALSE)))
corpus <- add(corpus); panel <- add(panel)
VERSIONS <- c(petition = "u_pet", courtlistener = "u_cl", combined = "u_both")

cat("\n=== grant rate by status, circuit petitions ===\n")
paid <- corpus |> filter(type == "paid", !is.na(label), circuit)
print(map_dfr(c(petition = "pet", courtlistener = "cls", combined = "both"), function(v)
  paid |> group_by(status = .data[[v]]) |> summarise(n = n(), grants = sum(label), rate = round(mean(label), 4)), .id = "source"), n = 99)
print(paid |> group_by(term_year) |> summarise(n = n(), petition_read = mean(pet != "unclear"),
  cl_read = mean(cls != "unclear"), either = mean(both != "unclear"), unpublished = mean(u_both)))

# ---- models ----------------------------------------------------------------------
preds <- function(mf, features, min_train = 2L) {
  loto <- loto_platt(mf$label, suppressWarnings(loto_predict(mf, features)), mf$term_year)
  ro <- rep(NA_real_, nrow(mf))              # as rolling_origin_eval(), keeping the predictions
  for (o in sort(unique(mf$term_year))[-seq_len(min_train)]) {
    tr <- mf[mf$term_year < o, ]; te <- which(mf$term_year == o)
    m <- suppressWarnings(fit_logit(tr, features))
    pl <- fit_platt(tr$label, suppressWarnings(loto_predict(tr, features)))
    ro[te] <- apply_platt(pl, suppressWarnings(predict(m, newdata = mf[te, ], type = "response")))
  }
  list(loto = loto, ro = ro)
}
logloss <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
score <- function(d, features, what) {
  runs <- map(c(current = NA, VERSIONS), function(v) {
    f <- if (is.na(v)) features else c(features, v)
    mf <- model_frame(d, f); c(list(mf = mf), preds(mf, f)) })
  mf <- runs$current$mf
  stopifnot(all(map_lgl(runs, ~ identical(.x$mf$dkt, mf$dkt))))
  map_dfr(c("loto", "ro"), function(s) {
    on <- which(!is.na(runs$current[[s]])); y <- mf$label[on]; P <- map(runs, ~ .x[[s]][on])
    rows <- split(seq_along(on), mf$dkt[on]); set.seed(20261224)
    M <- list(ap = average_precision, auc = auc_roc, ll = logloss)
    draws <- replicate(B, { i <- unlist(rows[sample(length(rows), replace = TRUE)], use.names = FALSE)
      sapply(M, function(m) { v <- map_dbl(P, ~ m(y[i], .x[i])); v - v[1] }) })   # version x metric x draw
    q <- function(k, p) apply(draws[, k, ], 1, quantile, p)
    tibble(model = what, scheme = s, version = names(P), n = length(on), pos = sum(y),
           ap = map_dbl(P, ~ average_precision(y, .x)), auc = map_dbl(P, ~ auc_roc(y, .x)), ll = map_dbl(P, ~ logloss(y, .x))) |>
      mutate(d_ap = ap - ap[1], ap_lo = q("ap", .05 / 6), ap_hi = q("ap", 1 - .05 / 6), ap_lo95 = q("ap", .025), ap_hi95 = q("ap", .975),
             d_auc = auc - auc[1], auc_lo95 = q("auc", .025), auc_hi95 = q("auc", .975),
             d_ll = ll - ll[1], ll_lo95 = q("ll", .025), ll_hi95 = q("ll", .975))
  })
}
res <- bind_rows(score(corpus, BASELINE_FEATURES, "baseline"), score(panel, ATRISK_FEATURES, "at-risk"))
cat("\n=== versions against the current model (ap_lo/hi: 98.3%; the rest 95%) ===\n")
print(as.data.frame(res |> mutate(across(where(is.double), ~ round(.x, 5)))), width = 230)
if (!shuffle) write_csv(res, file.path(dir, "results.csv"))

# ---- beside the forecast, circuit petitions only -----------------------------------
cat("\n=== coefficients beside the current forecast ===\n")
mf <- model_frame(corpus, BASELINE_FEATURES)
off <- qlogis(pmin(pmax(loto_platt(mf$label, suppressWarnings(loto_predict(mf, BASELINE_FEATURES)), mf$term_year), 1e-6), 1 - 1e-6))
mf <- mf |> mutate(off = off, fc = plogis(off)) |> left_join(distinct(corpus, dkt, circuit, across(all_of(KEEP))), by = "dkt") |> filter(circuit)
show <- function(f) print(round(summary(glm(f, binomial, mf))$coefficients, 3))
show(label ~ offset(off) + u_pet); show(label ~ offset(off) + u_cl + cl_match); show(label ~ offset(off) + u_both)
cat("\n=== what the current forecast already says, by status ===\n")
print(mf |> group_by(both) |> summarise(n = n(), forecast = round(mean(fc), 4), granted = round(mean(label), 4)))
