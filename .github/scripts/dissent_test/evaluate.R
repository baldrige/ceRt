# Does a fuller "dissent below" improve the forecast? Compares the current cue
# with ones that also read separate appendices, CourtListener, or both. The
# question, the rules and what counts as success: docs/dissent-below-test.md.
# Run from the repo root, needs the local corpus and panel caches.
# Env: DISSENT_DIR (data), B (bootstrap draws).
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
source("R/cert_funnel.R"); source("R/petition_signals.R"); source("R/cert_model.R")
dir <- Sys.getenv("DISSENT_DIR", "data-raw/dissent_test"); B <- as.integer(Sys.getenv("B", "1000"))

corpus <- readRDS("data-raw/cert_corpus.rds"); panel <- readRDS("data-raw/cert_panel.rds")
ix <- build_counsel_index(corpus)
corpus$counsel_tier <- counsel_tier(corpus$counsel_key, corpus$date, ix)
panel$counsel_tier  <- counsel_tier(panel$counsel_key, panel$date, ix)

# ---- the new cues -------------------------------------------------------------
t <- read_csv(file.path(dir, "targets.csv"), col_types = cols(.default = "c")) |>
  mutate(docketed = as.Date(docketed),
         circuit = coalesce(str_detect(lower, "Court of Appeals for the (\\w+|District of Columbia) Circuit"), FALSE))
cl <- read_json(file.path(dir, "cl.json"))
ap <- Sys.glob(file.path(dir, "appendix_*.json")) |> map(read_json) |> list_flatten()
known_dissent <- function(e, docketed) any(map_lgl(e$d, function(x)
  isTRUE(x[[5]]) && isTRUE(as.Date(x[[2]]) < docketed)))
t <- t |> mutate(
  cl_done  = dkt %in% names(cl),
  cl_match = map_lgl(dkt, ~ isTRUE(cl[[.x]]$n > 0)),
  cl_dis   = map2_lgl(dkt, docketed, ~ !is.null(cl[[.x]]) && known_dissent(cl[[.x]], .y)),
  ap_read  = map_lgl(dkt, ~ isTRUE(ap[[.x]]$chars > 500)),
  ap_dis   = map_lgl(dkt, ~ isTRUE(ap[[.x]]$byline) || isTRUE(ap[[.x]]$toc)))
cat("\n=== coverage ===\n")
print(t |> group_by(term_year) |> summarise(
  petitions = n(), circuit_n = sum(circuit), cl_looked_up = sum(cl_done & circuit), cl_found = sum(cl_match),
  separate_appx = sum(!is.na(appx)), appx_read = sum(ap_read)))

add <- function(d) d |> left_join(select(t, dkt, circuit, cl_match, cl_dis, ap_dis), by = "dkt") |>
  mutate(across(c(circuit, cl_match, cl_dis, ap_dis), ~ coalesce(.x, FALSE)), cur = dissent_below2)
corpus <- add(corpus); panel <- add(panel)
VARIANTS <- list(current = \(d) d$cur, appendix = \(d) d$cur | d$ap_dis,
                 courtlistener = \(d) d$cur | d$cl_dis, both = \(d) d$cur | d$ap_dis | d$cl_dis)

cat("\n=== petitions flagged ===\n")
paid <- corpus |> filter(type == "paid", !is.na(label))
print(imap_dfr(VARIANTS, function(f, nm) { x <- f(paid); new <- x & !paid$cur
  tibble(version = nm, grants = sum(x & paid$label == 1), denials = sum(x & paid$label == 0),
         grant_rate = mean(paid$label[x]), new_grants = sum(new & paid$label == 1),
         new_denials = sum(new & paid$label == 0), rate_unflagged = mean(paid$label[!x])) }))

# ---- models -------------------------------------------------------------------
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
score <- function(d, features, what, drop = character()) {
  # Every Term, as train_cert_model.R fits and reports.
  runs <- map(VARIANTS, function(f) { x <- d; x$dissent_below2 <- f(d)
    mf <- model_frame(x, features); c(list(mf = mf), preds(mf, features)) })
  mf <- runs$current$mf
  stopifnot(all(map_lgl(runs, ~ identical(.x$mf$dkt, mf$dkt))))
  map_dfr(c("loto", "ro"), function(s) {
    on <- which(!is.na(runs$current[[s]]) & !mf$dkt %in% drop); y <- mf$label[on]
    P <- map(runs, ~ .x[[s]][on])
    rows <- split(seq_along(on), mf$dkt[on]); set.seed(20261222)
    boot <- replicate(B, { i <- unlist(rows[sample(length(rows), replace = TRUE)], use.names = FALSE)
      map_dbl(P, ~ average_precision(y[i], .x[i])) - average_precision(y[i], P$current[i]) })
    bauc <- { set.seed(20261222); replicate(B, {
      i <- unlist(rows[sample(length(rows), replace = TRUE)], use.names = FALSE)
      map_dbl(P, ~ auc_roc(y[i], .x[i])) - auc_roc(y[i], P$current[i]) }) }
    tibble(model = what, scheme = s, version = names(P), n = length(on), pos = sum(y),
           auc = map_dbl(P, ~ auc_roc(y, .x)), ap = map_dbl(P, ~ average_precision(y, .x))) |>
      mutate(d_auc = auc - auc[1], auc_lo = apply(bauc, 1, quantile, .025), auc_hi = apply(bauc, 1, quantile, .975),
             d_ap = ap - ap[1], ap_lo = apply(boot, 1, quantile, .025), ap_hi = apply(boot, 1, quantile, .975))
  })
}
sample <- read_lines(file.path(dir, "sample_dockets.txt"))
res <- bind_rows(score(corpus, BASELINE_FEATURES, "baseline"),
                 score(corpus, BASELINE_FEATURES, "baseline, without the sample", sample),
                 score(panel, ATRISK_FEATURES, "at-risk"))
cat("\n=== versions against the current cue (d_ = change, 95% interval) ===\n")
print(res |> mutate(across(where(is.double), ~ round(.x, 4))), n = 99, width = 200)
write_csv(res, file.path(dir, "results.csv"))

# ---- is it the dissent, or only having a match? --------------------------------
cat("\n=== coefficients beside the baseline features ===\n")
d <- corpus |> filter(type == "paid", !is.na(label))
mf <- model_frame(d, BASELINE_FEATURES) |>
  left_join(distinct(d, dkt, circuit, cl_match, cl_dis, ap_dis), by = "dkt")
off <- qlogis(pmin(pmax(loto_platt(mf$label, suppressWarnings(loto_predict(mf, BASELINE_FEATURES)), mf$term_year), 1e-6), 1 - 1e-6))
mf$off <- off; mf <- filter(mf, circuit)   # CourtListener was asked only about these
mf$cl_new <- mf$cl_dis & !mf$dissent_below2; mf$ap_new <- mf$ap_dis & !mf$dissent_below2
show <- function(f) print(round(summary(glm(f, binomial, mf))$coefficients, 3))
show(label ~ offset(off) + cl_match); show(label ~ offset(off) + cl_match + cl_new); show(label ~ offset(off) + ap_new)
