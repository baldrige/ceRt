# Old court labels against new, with and without a retrain. The plan and rule:
# docs/court-labels-test.md. Run from the repo root. Env:
#   DTAB     D.rds: corpus, panel and OT2026 tables with their readings
#   LABELS   newcourt.rds: dkt, new court_bucket() label
#   WC26     OT2026 word counts (dkt, nw)
suppressPackageStartupMessages({library(tidyverse); library(nnet)})
source("R/cert_funnel.R"); source("R/cert_model.R")
E <- Sys.getenv; out <- "data-raw/court_test"; dir.create(out, showWarnings = FALSE, recursive = TRUE)
O <- readRDS(E("DTAB"))$old; L <- readRDS(E("LABELS")); W <- load_word_counts(); w26 <- readRDS(E("WC26"))
wc <- function(d) { if (!"words" %in% names(d)) return(d)
  i <- match(d$dkt, w26$dkt); d$words[!is.na(i)] <- w26$nw[i[!is.na(i)]]
  i <- match(d$dkt, W$dkt); d$words[!is.na(i)] <- W$words[i[!is.na(i)]]; d }
O <- map(O, wc)
relabel <- function(d) { n <- L$new[match(d$dkt, L$dkt)]; stopifnot(!anyNA(n[d$type == "paid"])); n <- coalesce(n, d$court_below)
  d$court_below <- n; d$gap_na <- is.na(d$days_lower_gap) & n != "OTHER"; d }
D <- list(old = O, new = map(O, relabel))
for (k in names(O)) { a <- D$old[[k]]; b <- D$new[[k]]; i <- a$type == "paid" & a$court_below != b$court_below
  cat(k, "paid rows", sum(a$type == "paid"), "relabelled", sum(i), "\n"); print(table(old = a$court_below[i], new = b$court_below[i])) }
if (E("CHECK") == "1") quit(status = 0)

# ---- tests ----
ll <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -(y * log(p) + (1 - y) * log(1 - p)) }
boot <- function(d, dkt, n = 2000) { g <- split(d, dkt); s <- map_dbl(g, sum); m <- lengths(g); set.seed(20261226)
  quantile(replicate(n, { i <- sample(length(s), replace = TRUE); sum(s[i]) / sum(m[i]) }), c(.025, .975)) }
fitp <- function(tr, features) list(m = suppressWarnings(fit_logit(tr, features)), cal = fit_platt(tr$label, suppressWarnings(loto_predict(tr, features))))
prd <- function(f, te) unname(apply_platt(f$cal, suppressWarnings(predict(f$m, newdata = te, type = "response"))))
report <- function(what, y, dkt, term, A, Bx, C) {
  row <- function(v, p) { d <- ll(y, p) - ll(y, A); q <- boot(d, dkt)
    tibble(model = what, version = v, n = length(y), granted = sum(y), expected = round(sum(p), 1), logloss = mean(ll(y, p)), change = mean(d), lo95 = q[[1]], hi95 = q[[2]], ap = average_precision(y, p), auc = auc_roc(y, p)) }
  r <- bind_rows(row("current", A), row("fixed only", Bx), row("fixed + retrained", C))
  cat("\n===", what, "===\n"); print(as.data.frame(mutate(r, across(where(is.double), ~ round(.x, 5)))), width = 220)
  if (n_distinct(term) > 1) print(as.data.frame(tibble(term, d = ll(y, C) - ll(y, A), f = ll(y, Bx) - ll(y, A)) |> group_by(term) |> summarise(retrained = round(mean(d), 5), fixed_only = round(mean(f), 5))))
  r }
two <- function(what, features, key, test, target = "grant") {
  fr <- function(d) model_frame(set_target(d, target), features)
  o <- fr(D$old[[key]]); n <- fr(D$new[[key]]); stopifnot(identical(o$dkt, n$dkt), identical(o$label, n$label))
  res <- list()
  if (!is.null(test)) { to <- fr(D$old[[test]]); tn <- fr(D$new[[test]]); stopifnot(identical(to$dkt, tn$dkt))
    fo <- fitp(o, features); fn <- fitp(n, features)
    if (what == "baseline") { m <- readRDS("data/cert_model_baseline.rds"); mm <- model.matrix(delete.response(terms(m$glm)), to, xlev = m$xlevels, contrasts.arg = m$glm$contrasts)
      b <- coef(m$glm); sp <- unname(apply_platt(m$calibrator, plogis(drop(mm[, names(b)] %*% b)))); cat("shipped weights, old labels, OT2026 log loss", round(mean(ll(to$label, sp)), 5), "\n") }
    res[[1]] <- report(paste(what, "OT2026"), to$label, to$dkt, to$term_year, prd(fo, to), prd(fo, tn), prd(fn, tn)) }
  A <- Bx <- C <- rep(NA_real_, nrow(o))
  for (t in sort(unique(o$term_year))[-(1:2)]) { i <- which(o$term_year == t); j <- o$term_year < t
    fo <- fitp(o[j, ], features); fn <- fitp(n[j, ], features)
    A[i] <- prd(fo, o[i, ]); Bx[i] <- prd(fo, n[i, ]); C[i] <- prd(fn, n[i, ]) }
  k <- !is.na(A); res[[2]] <- report(paste(what, "out-of-time"), o$label[k], o$dkt[k], o$term_year[k], A[k], Bx[k], C[k]); bind_rows(res) }
R <- bind_rows(two("baseline", BASELINE_FEATURES, "b", "b26"), two("at-risk", ATRISK_FEATURES, "p", "p26"), two("GVR", GVR_FEATURES, "p", NULL, "gvr"))
o <- conf_model_frame(D$old$p); n <- conf_model_frame(D$new$p); stopifnot(identical(o$dkt, n$dkt), identical(o$y, n$y)); pr <- function(f, d) predict(f, newdata = d, type = "probs")
A <- Bx <- C <- matrix(NA_real_, nrow(o), 4, dimnames = list(NULL, CONF_LEVELS))
for (t in sort(unique(o$term_year))[-(1:2)]) { i <- which(o$term_year == t); j <- o$term_year < t
  fo <- fit_conference_multinom(o[j, ]); fn <- fit_conference_multinom(n[j, ]); A[i, ] <- pr(fo, o[i, ]); Bx[i, ] <- pr(fo, n[i, ]); C[i, ] <- pr(fn, n[i, ]) }
k <- !is.na(A[, 1]); for (l in c("granted", "gvr")) R <- bind_rows(R, report(paste("per-conference", l), as.integer(o$y[k] == l), o$dkt[k], o$term_year[k], A[k, l], Bx[k, l], C[k, l]))
write_csv(R, file.path(out, "results.csv"))
b <- filter(R, version == "fixed + retrained")
cat("\nRULE, baseline:", if (all(b$change[grepl("^baseline", b$model)] < 0)) "fixed + retrained" else "no change", "\n")
ot <- filter(b, !grepl("^baseline|OT2026", model)); cat("RULE, others worse out-of-time with an interval clear of zero:", if (any(ot$lo95 > 0)) paste(ot$model[ot$lo95 > 0], collapse = ", ") else "none", "\n")
