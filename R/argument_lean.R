# R/argument_lean.R -- the post-argument lean: who the bench's questioning favours.
#
# v3 (2026-12): fitted by .github/scripts/train_argument_lean.R on every decided
# argument since OT2017 and stored as plain coefficients in
# data/argument_lean.json (small, diffable, no model object to deserialise):
#
#   justice_v2       P(Justice votes pet) ~ Justice + shrunk per-Justice Jev
#                    questioning stance slope + own-bloc peers + opposing bloc +
#                    SG/U.S. alignment + mid-sentence interruptions + skepticism
#                    cues + own/opposing bloc word ratios + argument length +
#                    cross-bench Jev stance dispersion (b1_sd)
#   justice_fallback Zero-API Option A fallback when arguments/lean_scores.json
#                    has not scored an argument yet (bloc word ratios + SG +
#                    interruptions + skepticism cues + argument length)
#   panel_v2 /       Exact deterministic correlated-probit P(>= majority) via
#   panel_fallback   15-node Gauss-Hermite quadrature over a latent case +
#                    ideological-bloc factor structure matching the observed
#                    within-bloc and cross-bloc residual covariance
#   justice0         Justice intercept alone (each Justice's usual petitioner rate)
#   case / justice   Legacy v1 coefficients retained for backward compatibility.
#
# A Justice the model has not seen (a new appointment) takes the baseline
# intercept: no offset, rather than an error.

suppressPackageStartupMessages({ library(stringr); library(dplyr); library(tibble); library(jsonlite) })
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

ARGUMENT_LEAN_FILE <- "data/argument_lean.json"
LEAN_SCORES_FILE   <- "lean_scores.json"

LEAN_CONS_BLOC <- c("Thomas", "Alito", "Roberts", "Gorsuch", "Kavanaugh", "Barrett", "Kennedy")
LEAN_LIB_BLOC  <- c("Sotomayor", "Kagan", "Jackson", "Breyer", "Ginsburg")

.LEAN_SG_HDR_RX <- regex(
  "\\b(UNITED STATES|SOLICITOR GENERAL|DEPARTMENT OF JUSTICE|FEDERAL RESPONDENT|FEDERAL PETITIONER)\\b",
  ignore_case = TRUE
)
.LEAN_CAP_US_PET_RX <- regex(
  "^(United States|Biden|Trump|Garland|Barr|Sessions|Becerra|Mayorkas|Yellen|Blinken|Austin|SEC|FCC|FTC|EPA|NLRB|FDA|HHS|IRS|CFPB)\\b.*\\bv\\.",
  ignore_case = TRUE
)
.LEAN_CAP_US_RESP_RX <- regex(
  "\\bv\\.\\s*(United States|Biden|Trump|Garland|Barr|Sessions|Becerra|Mayorkas|Yellen|Blinken|Austin|SEC|FCC|FTC|EPA|NLRB|FDA|HHS|IRS|CFPB)\\b",
  ignore_case = TRUE
)
.LEAN_SKEP_RX <- regex(paste0(
  "\\b(problem with|trouble with|struggl\\w*|difficult\\w* to see|hard to see|",
  "why wouldn't|why doesn't|doesn't that|isn't that|how can you|how could you|",
  "where in the|do you concede|you concede|extreme|absurd|inconsistent|",
  "contradict|fatal|no basis|makes no sense|not sure i follow|skeptical|",
  "don't understand why|why isn't|what's your best|wait a second|hold on)\\b"
), ignore_case = TRUE)

load_argument_lean <- function(path = ARGUMENT_LEAN_FILE) {
  if (!file.exists(path)) { message("load_argument_lean(): ", path, " missing -- no leans"); return(NULL) }
  fromJSON(path, simplifyVector = FALSE)
}

#' Load cached per-Justice Jev stance scores from arguments/lean_scores.json.
load_lean_scores <- function(site_dir) {
  p <- file.path(site_dir, "arguments", LEAN_SCORES_FILE)
  if (!file.exists(p)) return(list())
  s <- tryCatch(fromJSON(p, simplifyVector = FALSE), error = function(e) list())
  if (!is.list(s)) return(list())
  s[["_meta"]] <- NULL
  s
}

#' Incrementally refresh arguments/lean_scores.json via the Jev Python scorer.
#' Never fatal: without TYPESAFE_API_KEY or Python, logs a note and returns FALSE
#' so pages render using cached scores or the Option A statistical fallback.
refresh_lean_scores <- function(site_dir, max_new = 40L, timeout = 300) {
  script <- file.path(".github", "scripts", "argument_lean", "score_site.py")
  if (!file.exists(script)) return(invisible(FALSE))
  if (!nzchar(Sys.getenv("TYPESAFE_API_KEY"))) {
    message("argument_lean: no TYPESAFE_API_KEY; using cached arguments/lean_scores.json (or Option A fallback)")
    return(invisible(FALSE))
  }
  py <- Sys.getenv("SUBJECT_PYTHON", unset = Sys.which("python3"))
  if (!nzchar(py)) py <- Sys.which("python")
  if (!nzchar(py)) { message("argument_lean: no python on PATH"); return(invisible(FALSE)) }
  env <- character()
  if (.Platform$OS.type == "unix") {
    lib <- file.path(dirname(dirname(py)), "lib")
    if (dir.exists(lib))
      env <- paste0("LD_LIBRARY_PATH=", shQuote(lib), "${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}")
  }
  out <- withCallingHandlers(
    tryCatch(
      system2(py, c(shQuote(normalizePath(script)), "--site", shQuote(normalizePath(site_dir)),
                    "--max-new", as.integer(max_new)),
              stdout = TRUE, stderr = TRUE, env = env, timeout = timeout),
      error = function(e) structure(conditionMessage(e), status = 1L)),
    warning = function(w) invokeRestart("muffleWarning"))
  st <- attr(out, "status") %||% 0L
  if (length(out)) message(paste(out, collapse = "\n"))
  invisible(identical(as.integer(st), 0L))
}

#' The judgment line on a docket: the first entry that reverses, affirms,
#' vacates or dismisses. "Judgment issued." (the mandate) is not a judgment.
#
# Only an entry that IS a judgment, in either case. Two ways the first version
# went wrong, both found on the Term chart:
#   * it took any entry mentioning the words, so 25-1083's "Motion to dismiss
#     the writ of certiorari as improvidently granted filed by respondents" read
#     as a DIG, months before the Court reversed;
#   * it looked for capitals, so "Judgment is affirmed and case remanded"
#     (23-1187, 23-365) was no judgment at all.
# An argued application ends in "Application(s) ... granted / denied by the
# Court" (24A884, 25A312), which is its judgment.
#
# Matched at the start of any SENTENCE, not only of the entry: 22-506's reads
# "Application (22A444) DENIED AS MOOT. Judgment REVERSED and case REMANDED."
JUDGMENT_ENTRY_RX <- regex(paste0(
  "(^|[.;]\\s+)((The )?Judgments?\\b(?!\\s+issued)|Adjudged|Affirmed|Reversed|Vacated",
  "|Writs? of certiorari[^.]{0,40}DISMISSED",
  "|(The )?(petition|writ|appeal|case)s?\\b[^.]{0,80}\\bdismissed)"),
  ignore_case = TRUE)
# A dismissal as to some parties only is not the case's judgment: 23-191's
# "Writ of certiorari dismissed under Rule 46 as to petitioner Cynthia Hawkins
# only." came months before "Judgment REVERSED", and 24-813's "... dismissed
# under Rule 46 only as to petitioner Burlington ..." before "Judgment
# VACATED"; the first read left both cases without a judgment.
#
# The gaps may cross a period followed by a digit -- the decimal of a rule
# number -- but no other: 25-238's "Case dismissed under Rule 46.2 only as to
# petitioner Cutberto Viramontes" stopped at "46." and was read as the whole
# case's judgment, so its argument page called the case Dismissed before it
# was argued. A sentence end is still a stop, so this never reaches past the
# entry's own sentence into a later one.
PARTIAL_DISMISSAL_RX <- regex(paste0(
  "dismissed\\b(?:[^.]|\\.(?=\\d)){0,120}?",
  "(\\bonly as to\\b|\\bas to\\b(?:[^.]|\\.(?=\\d)){0,80}\\bonly\\b)"),
  ignore_case = TRUE)
# An argued application's disposition. Only on an application's own docket: a
# petition docket can carry an earlier stay ruling in these words (19-715's
# "Application (19A545) granted by the Court"), which is not its judgment.
#   Two forms: "Application (25A312) denied by the Court." and, in the OT2021
#   vaccine-mandate cases, "The applications for stay presented to JUSTICE
#   KAVANAUGH ... and by them referred to the Court are granted."
APPLICATION_JUDGMENT_RX <- regex(paste0(
  "^(The )?Applications?\\b[^.]{0,240}\\b(",
  "(granted|denied)\\b[^.]{0,20}\\bby the Court",
  "|referred to the Court (is|are) (granted|denied))"), ignore_case = TRUE)
# Bump when the rules above change: the reader index caches each argument's
# judgment, and a cached line read under older rules is read again.
JUDGMENT_RULES <- "j3"

judgment_of <- function(events, application = FALSE) {
  if (!is.data.frame(events) || !"Proceedings and Orders" %in% names(events)) return(NA_character_)
  txt <- str_squish(str_remove_all(coalesce(events[["Proceedings and Orders"]], ""), "<[^>]+>"))
  if (isTRUE(application)) {
    app <- txt[str_detect(txt, APPLICATION_JUDGMENT_RX)]
    if (length(app)) return(app[length(app)])   # the last: the one after argument
  }
  hit <- txt[str_detect(txt, JUDGMENT_ENTRY_RX) & !str_detect(txt, PARTIAL_DISMISSAL_RX)]
  if (length(hit)) hit[1] else NA_character_
}

is_application_docket <- function(dkt) str_detect(dkt %||% "", "^\\d{2}A\\d+$")

#' "pet" (the petitioner -- or applicant -- prevailed), "resp", "dismissed"
#' (disposed of with no winner: a DIG, a dismissal as moot), or NA (no judgment).
argument_disposition <- function(j) {
  case_when(is.na(j) ~ NA_character_,
            # Only the full "... granted/denied by the Court" form: 22-506's
            # judgment entry opens "Application (22A444) DENIED AS MOOT." and is
            # a merits reversal.
            str_detect(j, APPLICATION_JUDGMENT_RX) &
              str_detect(j, regex("\\bgranted\\b", ignore_case = TRUE)) ~ "pet",
            str_detect(j, APPLICATION_JUDGMENT_RX) ~ "resp",
            str_detect(j, regex("dismissed|improvidently", ignore_case = TRUE)) &
              !str_detect(j, regex("judgments?[^.]{0,40}(revers|vacat|affirm)", ignore_case = TRUE)) ~ "dismissed",
            str_detect(j, regex("revers|vacat", ignore_case = TRUE)) ~ "pet",
            str_detect(j, regex("affirm", ignore_case = TRUE)) ~ "resp",
            TRUE ~ NA_character_)
}

#' The judgment of one docket, read straight from its JSON -- for an argument
#' whose docket the run did not fetch (an OT2017 case docketed in 2015, a
#' decision since the last range fetch). One paced request; NA on any failure.
#' The reader index caches what this finds, so a decided case is asked once.
fetch_judgment <- function(dkt, pace = 0.6) {
  Sys.sleep(pace)
  j <- tryCatch({
    resp <- httr2::request(paste0("https://www.supremecourt.gov/RSS/Cases/JSON/", dkt, ".json")) |>
      httr2::req_user_agent("Mozilla/5.0 (ceRt SCOTUS research; +https://supremecourt.report)") |>
      httr2::req_timeout(30) |> httr2::req_perform()
    po <- httr2::resp_body_json(resp)$ProceedingsandOrder
    txt <- vapply(po, function(e) e$Text %||% "", "")
    judgment_of(data.frame(`Proceedings and Orders` = txt, check.names = FALSE),
                application = is_application_docket(dkt))
  }, error = function(e) NA_character_)
  j
}

#' 1 = petitioner won (reversed or vacated, in whole or in part), 0 = affirmed,
#' NA = dismissed or no judgment yet.
petitioner_won <- function(j) {
  d <- argument_disposition(j)
  case_when(d %in% "pet" ~ 1, d %in% "resp" ~ 0, TRUE ~ NA_real_)
}

#' Exact Poisson-binomial P(sum(votes) >= majority) for a panel of Justice
#' probabilities `probs`.
pbinom_majority <- function(probs) {
  probs <- as.numeric(probs)
  probs <- probs[is.finite(probs)]
  if (!length(probs)) return(NA_real_)
  probs <- pmin(pmax(probs, 0), 1)
  dp <- 1
  for (p in probs) dp <- c(dp * (1 - p), 0) + c(0, dp * p)
  k <- as.integer(ceiling((length(probs) + 1L) / 2L))
  sum(dp[(k + 1L):length(dp)])
}

.pbinom_dist <- function(probs) {
  dp <- 1
  for (p in probs) dp <- c(dp * (1 - p), 0) + c(0, dp * p)
  dp
}

# 15-node Gauss-Hermite quadrature for standard normal N(0, 1) via Golub-Welsch.
.LEAN_GH15 <- local({
  n <- 15L; i <- seq_len(n - 1L); J <- matrix(0, n, n)
  J[cbind(i, i + 1L)] <- sqrt(i); J[cbind(i + 1L, i)] <- sqrt(i)
  eg <- eigen(J, symmetric = TRUE); ord <- order(eg$values)
  list(x = eg$values[ord], w = eg$vectors[1, ord]^2)
})

#' Exact deterministic P(sum(votes) >= majority) under a hierarchical
#' correlated-probit latent-factor model:
#'   Z_j = qnorm(p_j) + sqrt(rho_cross)*U_0 + sqrt(rho_b - rho_cross)*U_b + sqrt(1 - rho_b)*eps_j
#' Marginals satisfy P(Z_j > 0) == p_j exactly, while reproducing within-bloc
#' (rho_cons, rho_lib) and cross-bloc (rho_cross) vote residual correlations.
correlated_majority <- function(probs, blocs, rho_cons = 0.72, rho_lib = 0.86, rho_cross = 0.40) {
  probs <- as.numeric(probs)
  blocs <- as.character(blocs)
  ok <- is.finite(probs) & !is.na(probs)
  probs <- pmin(pmax(probs[ok], 1e-5), 1 - 1e-5)
  blocs <- blocs[ok]
  n <- length(probs)
  if (!n) return(NA_real_)
  need <- as.integer(ceiling((n + 1L) / 2L))
  thr <- stats::qnorm(probs)

  # Enforce valid PSD factor hierarchy: 0 <= rho_cross <= min(rho_cons, rho_lib) < 0.99
  rc0  <- max(0, min(as.numeric(rho_cross), as.numeric(rho_cons) - 1e-4, as.numeric(rho_lib) - 1e-4))
  rc_c <- max(rc0 + 1e-4, min(as.numeric(rho_cons), 0.98))
  rc_l <- max(rc0 + 1e-4, min(as.numeric(rho_lib),  0.98))

  sc0  <- sqrt(rc0)
  sc_c <- sqrt(rc_c - rc0); sd_c <- sqrt(1 - rc_c)
  sc_l <- sqrt(rc_l - rc0); sd_l <- sqrt(1 - rc_l)
  sd_o <- sqrt(1 - rc0)

  idx_c <- which(blocs == "cons")
  idx_l <- which(blocs == "lib")
  idx_o <- which(!(blocs %in% c("cons", "lib")))

  x <- .LEAN_GH15$x; w <- .LEAN_GH15$w; m <- length(x)
  tot <- 0
  for (i0 in seq_len(m)) {
    u0 <- x[i0]
    if (length(idx_c)) {
      dc <- numeric(length(idx_c) + 1L)
      base_c <- thr[idx_c] + sc0 * u0
      for (ic in seq_len(m)) dc <- dc + w[ic] * .pbinom_dist(stats::pnorm((base_c + sc_c * x[ic]) / sd_c))
    } else dc <- 1

    if (length(idx_l)) {
      dl <- numeric(length(idx_l) + 1L)
      base_l <- thr[idx_l] + sc0 * u0
      for (il in seq_len(m)) dl <- dl + w[il] * .pbinom_dist(stats::pnorm((base_l + sc_l * x[il]) / sd_l))
    } else dl <- 1

    do <- if (length(idx_o)) .pbinom_dist(stats::pnorm((thr[idx_o] + sc0 * u0) / sd_o)) else 1

    d_all <- stats::convolve(dc, rev(dl), type = "open")
    if (length(do) > 1L) d_all <- stats::convolve(d_all, rev(do), type = "open")
    tot <- tot + w[i0] * sum(d_all[(need + 1L):length(d_all)])
  }
  min(max(tot, 1e-6), 1 - 1e-6)
}

#' U.S. / Solicitor General alignment from transcript segment headers (party or
#' amicus) and optional case caption: +1 supporting petitioner, -1 supporting
#' respondent, 0 neither/both.
argument_sg_net <- function(p, caption = NULL) {
  segs <- if (!is.null(p) && is.data.frame(p$segments)) p$segments else NULL
  hdr_pet <- FALSE; hdr_resp <- FALSE
  if (!is.null(segs) && nrow(segs) && "header" %in% names(segs) && "side" %in% names(segs)) {
    is_sg <- str_detect(toupper(coalesce(as.character(segs$header), "")), .LEAN_SG_HDR_RX)
    hdr_pet  <- any(segs$side == "pet"  & is_sg, na.rm = TRUE)
    hdr_resp <- any(segs$side == "resp" & is_sg, na.rm = TRUE)
  }
  cap <- as.character(caption %||% "")[1]
  if (is.na(cap)) cap <- ""
  cap_pet  <- nzchar(cap) && str_detect(cap, .LEAN_CAP_US_PET_RX)
  cap_resp <- nzchar(cap) && str_detect(cap, .LEAN_CAP_US_RESP_RX)
  as.numeric(hdr_pet || cap_pet) - as.numeric(hdr_resp || cap_resp)
}

#' Extract per-Justice interruption/skepticism cues and ideological-bloc word
#' ratios from a parsed transcript (party segments only).
argument_turn_cues <- function(p) {
  empty_j <- tibble(name = character(), j_lcut = numeric(), j_lsk = numeric())
  if (is.null(p) || !is.data.frame(p$turns) || !nrow(p$turns) ||
      !is.data.frame(p$segments) || !nrow(p$segments)) {
    return(list(lw_cons = 0, lw_lib = 0, per_j = empty_j))
  }
  tp <- p$turns |>
    left_join(p$segments |> select(segment, side, amicus), by = "segment") |>
    mutate(
      prev_role = lag(role),
      prev_text = lag(text, default = ""),
      cut_adv = role == "justice" & prev_role == "advocate" &
        str_detect(str_trim(prev_text), "(--|\u2014)$"),
      n_skep  = str_count(coalesce(text, ""), .LEAN_SKEP_RX),
      bloc    = if_else(speaker %in% LEAN_CONS_BLOC, "cons",
                        if_else(speaker %in% LEAN_LIB_BLOC, "lib", "other"))
    ) |>
    filter(!is.na(side), !amicus, role == "justice")
  if (!nrow(tp)) return(list(lw_cons = 0, lw_lib = 0, per_j = empty_j))

  lrat <- function(r, pr) log((r + 1) / (pr + 1))
  lw_cons <- lrat(sum(tp$words[tp$bloc == "cons" & tp$side == "resp"]),
                  sum(tp$words[tp$bloc == "cons" & tp$side == "pet"]))
  lw_lib  <- lrat(sum(tp$words[tp$bloc == "lib"  & tp$side == "resp"]),
                  sum(tp$words[tp$bloc == "lib"  & tp$side == "pet"]))

  pj <- tp |>
    group_by(speaker, side) |>
    summarise(cuts = sum(cut_adv, na.rm = TRUE), sk = sum(n_skep, na.rm = TRUE), .groups = "drop") |>
    tidyr::pivot_wider(id_cols = speaker, names_from = side, values_from = c(cuts, sk), values_fill = 0)
  for (col in c("cuts_pet", "cuts_resp", "sk_pet", "sk_resp")) {
    if (!col %in% names(pj)) pj[[col]] <- 0
  }
  per_j <- pj |>
    transmute(name = speaker,
              j_lcut = lrat(cuts_resp, cuts_pet),
              j_lsk  = lrat(sk_resp, sk_pet))
  list(lw_cons = lw_cons, lw_lib = lw_lib, per_j = per_j)
}

#' The case-level inputs from a parsed transcript: Justice turns and words to
#' each side (party segments only) and their log ratios. NULL when a side drew
#' nothing -- a transcript the parser could not split.
argument_sides <- function(p) {
  b <- tx_bench(p, parties_only = TRUE)
  if (is.null(b) || !nrow(b)) return(NULL)
  g <- function(col, sd) sum(b[[col]][b$side == sd])
  s <- list(q_pet = g("turns", "pet"), q_resp = g("turns", "resp"),
            w_pet = g("words", "pet"), w_resp = g("words", "resp"))
  if (s$q_pet == 0 || s$q_resp == 0) return(NULL)
  s$lq <- log((s$q_resp + 1) / (s$q_pet + 1))
  s$lw <- log((s$w_resp + 1) / (s$w_pet + 1))
  s
}

case_lean <- function(model, sides, jl = NULL) {
  if (is.null(model) || is.null(sides)) return(NA_real_)
  if (!is.null(jl) && is.data.frame(jl) && nrow(jl) >= 5L && "p" %in% names(jl)) {
    src <- attr(jl, "lean_source") %||% ""
    cal <- if (identical(src, "v2_jev") && !is.null(model$panel_v2)) model$panel_v2
           else if (identical(src, "v2_stats") && !is.null(model$panel_fallback)) model$panel_fallback
           else NULL
    if (!is.null(cal)) {
      if (identical(cal$mode, "correlated_probit") && "name" %in% names(jl)) {
        blocs <- if_else(jl$name %in% LEAN_CONS_BLOC, "cons",
                         if_else(jl$name %in% LEAN_LIB_BLOC, "lib", "other"))
        pc <- correlated_majority(jl$p, blocs,
                                  rho_cons = cal$rho_cons %||% 0.72,
                                  rho_lib = cal$rho_lib %||% 0.86,
                                  rho_cross = cal$rho_cross %||% 0.40)
        if (!is.na(pc)) {
          if (!is.null(cal$intercept) && !is.null(cal$logit_pb)) {
            lp <- qlogis(min(max(pc, 1e-4), 1 - 1e-4))
            return(plogis(cal$intercept + cal$logit_pb * lp))
          }
          return(pc)
        }
      }
      pb <- pbinom_majority(jl$p)
      if (!is.na(pb) && !is.null(cal$intercept) && !is.null(cal$logit_pb)) {
        lp <- qlogis(min(max(pb, 1e-4), 1 - 1e-4))
        return(plogis(cal$intercept + cal$logit_pb * lp))
      }
    }
  }
  m <- model$case
  plogis(m$intercept + m$lq * sides$lq + m$lw * sides$lw)
}

#' One row per Justice who sat: their words and turns to each side and their
#' lean (`p`) beside their usual petitioner rate (`p0`). Uses v2 (Jev stance +
#' bloc + SG + interruptions) when `jev_scores` is supplied, else Option A
#' (`justice_fallback`), else legacy v1 (`justice`).
justice_leans <- function(model, p, sides, caption = NULL, jev_scores = NULL, panel = NULL) {
  b <- tx_bench(p, parties_only = TRUE)
  if (is.null(model) || is.null(b) || is.null(sides)) return(NULL)
  spoke <- unique(p$turns$speaker[p$turns$role == "justice"])
  if (is.data.frame(panel) && "name" %in% names(panel)) panel <- panel$name
  panel <- if (!is.null(panel)) as.character(panel) else NULL
  who <- if (!is.null(panel) && length(panel)) unique(c(panel, spoke)) else spoke
  rows <- lapply(who, function(j) {
    g <- function(col, sd) sum(b[[col]][b$speaker == j & b$side == sd])
    tibble(name = j, words_pet = g("words", "pet"), words_resp = g("words", "resp"),
           turns_pet = g("turns", "pet"), turns_resp = g("turns", "resp"))
  })
  out <- bind_rows(rows)
  m0 <- model$justice0
  off <- function(o, j) as.numeric(o[[j]] %||% 0)
  out <- out |> mutate(
    silent = turns_pet + turns_resp == 0,
    lw_own = if_else(silent, 0, log((words_resp + 1) / (words_pet + 1))),
    p0 = plogis(m0$intercept + vapply(name, function(j) off(m0$offset, j), numeric(1)))
  )

  # Extract transcript/structural features
  cues <- argument_turn_cues(p)
  sg_net <- argument_sg_net(p, caption = caption)
  tot_words <- if (is.data.frame(p$turns) && "words" %in% names(p$turns)) {
    sum(p$turns$words, na.rm = TRUE)
  } else NA_real_
  out <- out |>
    left_join(cues$per_j, by = "name") |>
    mutate(
      j_lcut = coalesce(j_lcut, 0),
      j_lsk  = coalesce(j_lsk, 0),
      .bloc  = if_else(name %in% LEAN_CONS_BLOC, "cons",
                       if_else(name %in% LEAN_LIB_BLOC, "lib", "other")),
      lw_own_bloc = if_else(.bloc == "cons", cues$lw_cons,
                            if_else(.bloc == "lib", cues$lw_lib, sides$lw)),
      lw_opp_bloc = if_else(.bloc == "cons", cues$lw_lib,
                            if_else(.bloc == "lib", cues$lw_cons, sides$lw))
    )

  j_map <- if (is.list(jev_scores) && is.list(jev_scores$justices)) jev_scores$justices else NULL
  has_jev <- !is.null(j_map) && length(j_map) > 0L && !is.null(model$justice_v2)

  if (has_jev) {
    m <- model$justice_v2
    log_words_c <- if (is.finite(tot_words) && tot_words > 0 && !is.null(m$log_words_c)) {
      log(max(tot_words, 100)) - as.numeric(m$log_words_ref %||% 9.4202)
    } else 0
    b1_raw <- vapply(out$name, function(j) {
      rec <- j_map[[j]]
      if (is.list(rec) && !is.null(rec$score) && is.finite(as.numeric(rec$score))) as.numeric(rec$score)
      else NA_real_
    }, numeric(1))
    b1_has <- !is.na(b1_raw)
    b1_val <- ifelse(b1_has, b1_raw, 0)
    b1_cons <- if (any(out$.bloc == "cons" & b1_has)) mean(b1_val[out$.bloc == "cons" & b1_has]) else 0
    b1_lib  <- if (any(out$.bloc == "lib"  & b1_has)) mean(b1_val[out$.bloc == "lib"  & b1_has]) else 0
    b1_own_peers <- vapply(seq_len(nrow(out)), function(idx) {
      bl <- out$.bloc[idx]
      v <- b1_val[out$.bloc == bl & b1_has & seq_len(nrow(out)) != idx]
      if (length(v)) mean(v) else 0
    }, numeric(1))
    b1_opp_bloc <- ifelse(out$.bloc == "cons", b1_lib,
                          ifelse(out$.bloc == "lib", b1_cons, 0))
    b1_sd <- if (sum(b1_has) >= 2L) stats::sd(b1_val[b1_has]) else 0
    slope_j <- as.numeric(m$b1_score) +
      if (is.list(m$b1_slope_offset)) vapply(out$name, function(j) off(m$b1_slope_offset, j), numeric(1)) else 0
    out <- out |> mutate(
      b1_score = b1_val,
      p = plogis(
        m$intercept + vapply(name, function(j) off(m$offset, j), numeric(1)) +
          slope_j                     * b1_val +
          m$b1_own_peers              * b1_own_peers +
          m$b1_opp_bloc               * b1_opp_bloc +
          m$sg_net                    * sg_net +
          m$j_lcut                    * j_lcut +
          as.numeric(m$j_lsk %||% 0)  * j_lsk +
          m$lw_own_bloc               * lw_own_bloc +
          m$lw_opp_bloc               * lw_opp_bloc +
          as.numeric(m$log_words_c %||% 0) * log_words_c +
          as.numeric(m$b1_sd %||% 0)  * b1_sd
      )
    )
    out <- out |> select(-.bloc)
    attr(out, "lean_source") <- "v2_jev"
    return(out)
  }

  if (!is.null(model$justice_fallback)) {
    m <- model$justice_fallback
    log_words_c <- if (is.finite(tot_words) && tot_words > 0 && !is.null(m$log_words_c)) {
      log(max(tot_words, 100)) - as.numeric(m$log_words_ref %||% 9.4202)
    } else 0
    out <- out |> mutate(
      p = plogis(
        m$intercept + vapply(name, function(j) off(m$offset, j), numeric(1)) +
          m$lw_own_bloc * lw_own_bloc +
          m$lw_opp_bloc * lw_opp_bloc +
          m$sg_net      * sg_net +
          m$j_lcut      * j_lcut +
          m$j_lsk       * j_lsk +
          as.numeric(m$log_words_c %||% 0) * log_words_c
      )
    )
    out <- out |> select(-.bloc)
    attr(out, "lean_source") <- "v2_stats"
    return(out)
  }

  m <- model$justice
  out <- out |> mutate(
    p = plogis(m$intercept + vapply(name, function(j) off(m$offset, j), numeric(1)) +
                 m$lw_own * lw_own + m$lw_case * sides$lw)
  ) |> select(-.bloc)
  attr(out, "lean_source") <- "v1"
  out
}
