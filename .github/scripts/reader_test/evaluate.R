# Old readers against new, with and without a retrain. The plan and rule:
# docs/petition-readers-test.md. Run from the repo root. Env:
#   TABLES  corpus, panel and OT2026 tables as assembled with the old readings
#   TEXTS   texts*.rds from reader-test.yml (and texts-26.rds)
#   SIG26, WC26  the site's OT2026 caches (old readings)
#   OLD_WC  R/word_count.R as on main (the old parser)
#   CHECK=1 coverage and changes only: no outcome is printed
suppressPackageStartupMessages({library(tidyverse); library(jsonlite); library(nnet)})
source("R/cert_funnel.R"); source("R/petition_signals.R"); source("R/word_count.R"); source("R/cert_model.R")
E <- Sys.getenv; tab <- function(x) readRDS(file.path(E("TABLES"), paste0(x, ".rds"))); out <- "data-raw/reader_test"
dir.create(out, showWarnings = FALSE, recursive = TRUE)

# ---- readings ----
tx <- map(Sys.glob(file.path(E("TEXTS"), "*.rds")), readRDS)
texts <- map_dfr(tx, "texts") |> distinct(dkt, kind, .keep_all = TRUE)
cachef <- file.path(E("TABLES"), "new_signals.rds"); md5 <- unname(tools::md5sum("R/petition_signals.R"))
new <- if (file.exists(cachef) && identical(readRDS(cachef)$md5, md5)) readRDS(cachef)$new else {
  cl <- parallel::makeCluster(6); parallel::clusterEvalQ(cl, source("R/petition_signals.R"))
  p <- filter(texts, kind == "pet")
  r <- parallel::parLapplyLB(cl, p$text, function(t) as.list(extract_petition_signals(t)), chunk.size = 50)
  parallel::stopCluster(cl); r <- setNames(r, p$dkt); saveRDS(list(md5 = md5, new = r), cachef); r }
read_j <- function(p) fromJSON(p, simplifyDataFrame = FALSE)
oldS <- read_j("data-raw/petition_signals.json"); s26 <- read_j(E("SIG26")); oldS[setdiff(names(s26), names(oldS))] <- s26[setdiff(names(s26), names(oldS))]
oldW <- read_j("data-raw/word_counts.json"); w26 <- read_j(E("WC26")); oldW[setdiff(names(w26), names(oldW))] <- w26[setdiff(names(w26), names(oldW))]
# Only petitions the old reader also reached: a reading gained by a download that
# used to fail is not what is being tested... except a scan, which was reached.
newS <- oldS; k <- intersect(names(new), names(oldS)); newS[k] <- new[k]
ce <- filter(texts, kind == "cert"); newW <- oldW
# Likewise a count: where the old cache has none but the old parser reads the
# fresh copy, the gain is the download's, not the reader's, and is left out.
OLD <- new.env(); sys.source(E("OLD_WC"), OLD); skipped <- 0L
for (i in seq_len(nrow(ce))) { d <- ce$dkt[i]
  if (is.na(word_count_of(oldW[[d]])) && !is.na(OLD$parse_word_count(ce$text[i]))) { skipped <- skipped + 1L; next }
  newW[[d]] <- list(words = parse_word_count(ce$text[i]), v = 2L) }
cat("counts gained only by a fresh download, left out:", skipped, "\n")
f <- function(x, n) { p <- file.path(tempdir(), n); write_json(x, p, auto_unbox = TRUE, na = "null"); p }
RD <- list(old = list(sig = load_petition_signals(f(oldS, "os.json")), wc = load_word_counts(f(oldW, "ow.json"))),
           new = list(sig = load_petition_signals(f(newS, "ns.json")), wc = load_word_counts(f(newW, "nw.json"))))
cues <- setdiff(union(names(RD$old$sig), names(RD$old$wc)), "dkt")
put <- function(d, r) d |> select(-any_of(c(cues, "gvr_ask_measured", "term_year", "granted", "label"))) |>
  left_join(RD[[r]]$sig, by = "dkt") |> left_join(RD[[r]]$wc, by = "dkt") |>
  mutate(across(any_of(c("dissent_below", "dissent_argued", "enbanc_dissent", "split_argued", "dissent_below2", "split_argued2")), ~ coalesce(.x, FALSE)),
         gvr_ask_measured = !is.na(gvr_ask), gvr_ask = coalesce(gvr_ask, FALSE),
         term_year = 2000L + as.integer(term), granted = outcome == "granted") |> set_target("grant")
B <- tab("bcorpus"); P <- tab("panel"); T26 <- tab("t26") |> filter(type == "paid") |> distinct(dkt, .keep_all = TRUE); P26 <- tab("p26")
# Counsel tiers use the outcomes in the training corpus only, as live.
ix <- build_counsel_index(B); tier <- function(d) { d$counsel_tier <- counsel_tier(d$counsel_key, d$date, ix); d }
D <- map(c(old = "old", new = "new"), function(r) list(b = tier(put(B, r)), p = put(P, r), b26 = tier(put(T26, r)), p26 = put(P26, r)))
paid <- filter(D$old$b, type == "paid", !is.na(label))$dkt
cat("paid decided:", length(paid), "| read again:", sum(paid %in% names(new)), "| had an entry, text not fetched:", sum(paid %in% setdiff(names(oldS), names(new))), "\n")
chg <- function(a, b, v) { x <- a[[v]]; y <- b[[v]]; sprintf("%-15s on in old %5d, new %5d, gained %4d, lost %4d", v, sum(x), sum(y), sum(y & !x), sum(x & !y)) }
for (w in c("b", "b26")) { a <- filter(D$old[[w]], type == "paid"); b <- filter(D$new[[w]], type == "paid"); stopifnot(identical(a$dkt, b$dkt)); cat("\n", w, nrow(a), "\n")
  for (v in c("split_argued2", "dissent_below2", "gvr_ask")) cat(chg(a, b, v), "\n")
  cat("cite bucket changed", sum(cite_bucket(a$n_dissent_cite) != cite_bucket(b$n_dissent_cite)), "| word band changed", sum(word_band(a$words) != word_band(b$words)), "\n") }
saveRDS(D, file.path(E("TABLES"), "D.rds"))
if (E("CHECK") == "1") quit(status = 0)

# ---- tests ----
ll <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -(y * log(p) + (1 - y) * log(1 - p)) }
boot <- function(d, dkt, n = 2000) { g <- split(d, dkt); s <- map_dbl(g, sum); m <- lengths(g); set.seed(20261224)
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
