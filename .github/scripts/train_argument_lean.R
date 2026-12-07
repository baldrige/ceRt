# Fit the post-argument lean models (v2 + Option A zero-API fallback + legacy v1)
# and write data/argument_lean.json.
#
# Reads:
#   * data-raw/transcript_backtest.rds   (written by transcript_backtest.R)
#   * data-raw/transcript_turns.rds      (written by transcript_parse.R)
#   * data-raw/transcript_party_records.rds (cached side resolutions)
#   * data-raw/arg_refresh.rds & ot_*.rds (captions for U.S./SG party detection)
#   * data-raw/argument_lean_jev.json    (or arguments/lean_scores.json from gh-pages)
#
# Stores plain coefficients + strict leave-one-Term-out (LOTO) figures in
# data/argument_lean.json so the reader page never quotes an unmeasured number.
#
#   Rscript .github/scripts/train_argument_lean.R [jev_scores_json]
#
# See R/argument_lean.R and docs/argument-transcripts.md.
suppressPackageStartupMessages({ library(tidyverse); library(jsonlite) })

source("R/argument_transcript.R")
source("R/argument_sides.R")
source("R/argument_lean.R")

bt <- readRDS("data-raw/transcript_backtest.rds")
tx <- readRDS("data-raw/transcript_turns.rds")
pr <- if (file.exists("data-raw/transcript_party_records.rds")) {
  readRDS("data-raw/transcript_party_records.rds")
} else list()

tx <- tx[!map_lgl(tx$parsed, is.null), ]
for (i in seq_len(nrow(tx))) {
  sg <- tx$parsed[[i]]$segments
  if (!nrow(sg)) next
  explicit <- vapply(sg$header, tx_header_side, "")
  recs <- if (any(is.na(explicit) & !sg$amicus)) pr[[tx$dkt[i]]] %||% list() else list()
  new <- resolve_argument_sides(sg, recs)
  if (!isTRUE(attr(new, "complete"))) new[] <- NA_character_
  tx$parsed[[i]]$segments$side <- as.vector(new)
}

# Captions from docket snapshots for U.S./SG party detection.
snap_files <- c(
  list.files("data-raw", pattern = "^arg_refresh\\.rds$", full.names = TRUE),
  list.files("data-raw", pattern = "^ot_\\d+\\.rds$", full.names = TRUE)
)
caps_map <- if (length(snap_files)) {
  dks <- snap_files |> map(readRDS) |> bind_rows() |> distinct(dkt, .keep_all = TRUE)
  setNames(as.character(dks$caption), dks$dkt)
} else character()

# Jev per-Justice scores (local data-raw/argument_lean_jev.json, CLI arg, or gh-pages).
jev_path <- commandArgs(TRUE)[1]
if (is.na(jev_path) || !nzchar(jev_path)) jev_path <- "data-raw/argument_lean_jev.json"
if (!file.exists(jev_path)) {
  tmp_j <- tempfile(fileext = ".json")
  ok <- tryCatch(system2("git", c("show", "origin/gh-pages:arguments/lean_scores.json"),
                         stdout = tmp_j, stderr = FALSE) == 0, error = function(e) FALSE)
  if (ok && file.info(tmp_j)$size > 10) jev_path <- tmp_j
}
jev_raw <- if (file.exists(jev_path)) {
  x <- fromJSON(jev_path, simplifyVector = FALSE)
  x[["_meta"]] <- NULL
  x
} else list()

jev_df <- if (length(jev_raw)) {
  bind_rows(imap(jev_raw, function(entry, key) {
    if (!is.list(entry) || !is.list(entry$justices)) return(NULL)
    kd <- strsplit(key, "/", fixed = TRUE)[[1]]
    if (length(kd) != 2L) return(NULL)
    bind_rows(imap(entry$justices, function(rec, j) {
      sc <- if (is.list(rec)) rec$score else NULL
      if (is.null(sc) || !is.finite(as.numeric(sc))) return(NULL)
      tibble(term = as.integer(kd[1]), dkt = kd[2], justice = j, b1_score = as.numeric(sc))
    }))
  })) |> distinct(term, dkt, justice, .keep_all = TRUE)
} else tibble(term = integer(), dkt = character(), justice = character(), b1_score = numeric())

cat("Jev B1 scores loaded:", nrow(jev_df), "rows across",
    n_distinct(paste(jev_df$term, jev_df$dkt)), "arguments\n")

# Extract transcript cues & SG alignment via the EXACT same functions R/argument_lean.R serves.
per_case <- map_dfr(seq_len(nrow(tx)), function(i) {
  p <- tx$parsed[[i]]; dkt <- tx$dkt[i]
  cues <- argument_turn_cues(p)
  cap <- if (dkt %in% names(caps_map)) unname(caps_map[[dkt]]) else ""
  tibble(
    term = tx$term[i], dkt = dkt,
    lw_cons = cues$lw_cons, lw_lib = cues$lw_lib,
    sg_net = argument_sg_net(p, caption = cap)
  )
}) |> distinct(term, dkt, .keep_all = TRUE)

per_j <- map_dfr(seq_len(nrow(tx)), function(i) {
  cues <- argument_turn_cues(tx$parsed[[i]])
  if (!nrow(cues$per_j)) return(NULL)
  cues$per_j |> transmute(term = tx$term[i], dkt = tx$dkt[i], justice = name, j_lcut, j_lsk)
}) |> distinct(term, dkt, justice, .keep_all = TRUE)

d <- bt$cases
jd <- bt$justice_votes |>
  left_join(d |> select(dkt, term, pw, lw_case = lw), by = c("dkt", "term")) |>
  left_join(per_case, by = c("dkt", "term")) |>
  left_join(per_j, by = c("dkt", "term", "justice")) |>
  left_join(jev_df, by = c("dkt", "term", "justice")) |>
  mutate(
    lw_own = if_else(silent, 0, lw),
    j_lcut = coalesce(j_lcut, 0),
    j_lsk  = coalesce(j_lsk, 0),
    b1_has = !is.na(b1_score),
    b1_score = coalesce(b1_score, 0),
    j_bloc = if_else(justice %in% LEAN_CONS_BLOC, "cons",
                     if_else(justice %in% LEAN_LIB_BLOC, "lib", "other")),
    lw_own_bloc = if_else(j_bloc == "cons", lw_cons,
                          if_else(j_bloc == "lib", lw_lib, lw_case)),
    lw_opp_bloc = if_else(j_bloc == "cons", lw_lib,
                          if_else(j_bloc == "lib", lw_cons, lw_case))
  ) |>
  group_by(term, dkt) |>
  mutate(
    b1_cons = { v <- b1_score[j_bloc == "cons" & b1_has]; if (length(v)) mean(v) else 0 },
    b1_lib  = { v <- b1_score[j_bloc == "lib"  & b1_has]; if (length(v)) mean(v) else 0 },
    b1_own_peers = map_dbl(seq_along(justice), function(idx) {
      bl <- j_bloc[idx]
      v <- b1_score[j_bloc == bl & b1_has & seq_along(justice) != idx]
      if (length(v)) mean(v) else 0
    }),
    b1_opp_bloc = if_else(j_bloc == "cons", b1_lib,
                          if_else(j_bloc == "lib", b1_cons, 0))
  ) |>
  ungroup() |>
  filter(!is.na(lw_case), !is.na(lw_cons), !is.na(lw_lib))

# ---- Leave-One-Term-Out evaluation ------------------------------------------
terms <- sort(unique(jd$term))
acc <- function(p, y) mean((p >= 0.5) == (y == 1))
brier <- function(p, y) mean((p - y)^2)
auc_roc <- function(p, y) {
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

run_loto_panel <- function(df, fml) {
  jp_known <- rep(NA_real_, nrow(df))
  jp_all   <- numeric(nrow(df))
  jp0      <- rep(NA_real_, nrow(df))
  for (t in terms) {
    tr <- df[df$term != t, ]; te_i <- which(df$term == t)
    m  <- suppressWarnings(glm(fml, data = tr, family = binomial))
    m0 <- suppressWarnings(glm(voted_pet ~ justice, data = tr, family = binomial))
    known <- df$justice[te_i] %in% tr$justice
    if (any(known)) {
      pk <- predict(m, newdata = df[te_i[known], ], type = "response")
      jp_known[te_i[known]] <- pk
      jp_all[te_i[known]]   <- pk
      jp0[te_i[known]]      <- predict(m0, newdata = df[te_i[known], ], type = "response")
    }
    if (any(!known)) {
      te_u <- df[te_i[!known], ]; te_u$justice <- "Alito"
      jp_all[te_i[!known]] <- predict(m, newdata = te_u, type = "response")
    }
  }
  agg <- df |> mutate(pj = jp_all) |> group_by(term, dkt, pw) |>
    summarise(p_maj = pbinom_majority(pj), .groups = "drop") |>
    mutate(logit_pb = qlogis(pmin(pmax(p_maj, 1e-4), 1 - 1e-4)))
  cp_cal <- numeric(nrow(agg)); cp0 <- numeric(nrow(agg))
  for (t in terms) {
    mc <- suppressWarnings(glm(pw ~ logit_pb, data = agg[agg$term != t, ], family = binomial))
    cp_cal[agg$term == t] <- predict(mc, newdata = agg[agg$term == t, ], type = "response")
    cp0[agg$term == t]    <- mean(agg$pw[agg$term != t])
  }
  # Fit final Platt calibrator on all LOTO panel probabilities (out-of-fold, no leakage)
  m_cal <- glm(pw ~ logit_pb, data = agg, family = binomial)
  ok <- !is.na(jp_known)
  list(
    cal = list(intercept = unname(coef(m_cal)[1]), logit_pb = unname(coef(m_cal)["logit_pb"])),
    metrics = list(
      case_n = nrow(agg),
      case_base_acc = round(mean(agg$pw == 1), 3),
      case_model_acc = round(acc(cp_cal, agg$pw), 3),
      case_base_brier = round(brier(cp0, agg$pw), 4),
      case_model_brier = round(brier(cp_cal, agg$pw), 4),
      case_model_auc = round(auc_roc(agg$p_maj, agg$pw), 3),
      justice_n = sum(ok),
      justice_base_acc = round(acc(jp0[ok], df$voted_pet[ok]), 3),
      justice_model_acc = round(acc(jp_known[ok], df$voted_pet[ok]), 3),
      justice_base_brier = round(brier(jp0[ok], df$voted_pet[ok]), 4),
      justice_model_brier = round(brier(jp_known[ok], df$voted_pet[ok]), 4),
      justice_model_auc = round(auc_roc(jp_known[ok], df$voted_pet[ok]), 3)
    )
  )
}

fml_fallback <- voted_pet ~ justice + lw_own_bloc + lw_opp_bloc + sg_net + j_lcut + j_lsk
fml_v2       <- voted_pet ~ justice + b1_score + b1_own_peers + b1_opp_bloc + sg_net + j_lcut + lw_own_bloc + lw_opp_bloc

loto_fb <- run_loto_panel(jd, fml_fallback)
has_jev <- sum(jd$b1_has) >= 500L
loto_v2 <- if (has_jev) run_loto_panel(jd, fml_v2) else NULL

cat("\n=== LOTO: Option A zero-API fallback ===\n")
print(loto_fb$metrics |> as_tibble() |> pivot_longer(everything(), values_transform = as.character), n = 20)
if (!is.null(loto_v2)) {
  cat("\n=== LOTO: v2 (Jev B1 + SG + interrupts + bloc word ratios) ===\n")
  print(loto_v2$metrics |> as_tibble() |> pivot_longer(everything(), values_transform = as.character), n = 20)
}

# ---- Served fits (every Term) -----------------------------------------------
mc    <- glm(pw ~ lq + lw, data = d, family = binomial)
mj_v1 <- glm(voted_pet ~ justice + lw_own + lw_case, data = jd, family = binomial)
mj0   <- glm(voted_pet ~ justice, data = jd, family = binomial)
mj_fb <- glm(fml_fallback, data = jd, family = binomial)
mj_v2 <- if (has_jev) glm(fml_v2, data = jd, family = binomial) else NULL

# Refuse to write any aliased coefficient (the cert model's lesson, CLAUDE.md).
models_to_check <- Filter(Negate(is.null), list(mc, mj_v1, mj0, mj_fb, mj_v2))
for (m in models_to_check) {
  if (anyNA(coef(m))) stop("aliased coefficient: ", paste(names(which(is.na(coef(m)))), collapse = ", "))
}

offsets <- function(m) {
  cf <- coef(m); nm <- names(cf)[startsWith(names(cf), "justice")]
  ref <- setdiff(sort(unique(jd$justice)), sub("^justice", "", nm))
  as.list(c(setNames(rep(0, length(ref)), ref), setNames(unname(cf[nm]), sub("^justice", "", nm))))
}

primary_bt <- if (!is.null(loto_v2)) loto_v2$metrics else loto_fb$metrics
backtest <- c(
  list(terms = sprintf("OT%d\u2013OT%d", min(terms), max(terms))),
  primary_bt,
  list(fallback_case_acc = loto_fb$metrics$case_model_acc,
       fallback_case_brier = loto_fb$metrics$case_model_brier,
       fallback_justice_acc = loto_fb$metrics$justice_model_acc,
       fallback_justice_brier = loto_fb$metrics$justice_model_brier)
)

out <- list(
  version = "v2",
  fitted = format(Sys.Date()),
  base_rate = round(mean(d$pw), 4),
  # Legacy v1 coefficients kept for backward compatibility
  case = list(intercept = unname(coef(mc)[1]), lq = unname(coef(mc)["lq"]), lw = unname(coef(mc)["lw"])),
  justice = list(intercept = unname(coef(mj_v1)[1]), offset = offsets(mj_v1),
                 lw_own = unname(coef(mj_v1)["lw_own"]), lw_case = unname(coef(mj_v1)["lw_case"])),
  justice0 = list(intercept = unname(coef(mj0)[1]), offset = offsets(mj0)),
  # Zero-API Option A fallback (bloc word ratios + SG + interruptions + skepticism)
  justice_fallback = list(
    intercept   = unname(coef(mj_fb)[1]),
    offset      = offsets(mj_fb),
    lw_own_bloc = unname(coef(mj_fb)["lw_own_bloc"]),
    lw_opp_bloc = unname(coef(mj_fb)["lw_opp_bloc"]),
    sg_net      = unname(coef(mj_fb)["sg_net"]),
    j_lcut      = unname(coef(mj_fb)["j_lcut"]),
    j_lsk       = unname(coef(mj_fb)["j_lsk"])
  ),
  panel_fallback = loto_fb$cal,
  backtest = backtest
)

if (!is.null(mj_v2)) {
  out$justice_v2 <- list(
    intercept    = unname(coef(mj_v2)[1]),
    offset       = offsets(mj_v2),
    b1_score     = unname(coef(mj_v2)["b1_score"]),
    b1_own_peers = unname(coef(mj_v2)["b1_own_peers"]),
    b1_opp_bloc  = unname(coef(mj_v2)["b1_opp_bloc"]),
    sg_net       = unname(coef(mj_v2)["sg_net"]),
    j_lcut       = unname(coef(mj_v2)["j_lcut"]),
    lw_own_bloc  = unname(coef(mj_v2)["lw_own_bloc"]),
    lw_opp_bloc  = unname(coef(mj_v2)["lw_opp_bloc"])
  )
  out$panel_v2 <- loto_v2$cal
}

write_json(out, "data/argument_lean.json", auto_unbox = TRUE, pretty = TRUE, digits = 6)
cat("Wrote data/argument_lean.json (v2): case n =", primary_bt$case_n, "| Justice votes n =", primary_bt$justice_n, "\n")
