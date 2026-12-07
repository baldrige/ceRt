source_repo("R/argument_transcript.R")
source_repo("R/argument_lean.R")

mk_tx <- function() {
  segs <- tibble::tibble(
    segment = 1:3,
    header = c(
      "ORAL ARGUMENT OF ALICE SMITH ON BEHALF OF THE PETITIONER",
      "ORAL ARGUMENT OF ELIZABETH PRELOGAR FOR THE UNITED STATES, AS AMICUS CURIAE, SUPPORTING THE PETITIONER",
      "ORAL ARGUMENT OF BOB JONES ON BEHALF OF THE RESPONDENT"
    ),
    advocate = c("Alice Smith", "Elizabeth Prelogar", "Bob Jones"),
    side = c("pet", "pet", "resp"),
    rebuttal = c(FALSE, FALSE, FALSE),
    amicus = c(FALSE, TRUE, FALSE)
  )
  turns <- tibble::tibble(
    seq = 1:10,
    segment = c(1, 1, 1, 1, 3, 3, 3, 3, 3, 3),
    role = c("advocate", "justice", "advocate", "justice",
             "advocate", "justice", "advocate", "justice", "advocate", "justice"),
    speaker = c("MS. SMITH", "Kagan", "MS. SMITH", "Roberts",
                "MR. JONES", "Roberts", "MR. JONES", "Alito", "MR. JONES", "Gorsuch"),
    words = c(40L, 25L, 30L, 20L,
              35L, 80L, 25L, 90L, 20L, 75L),
    text = c(
      "Our reading follows the plain text.",
      "Counsel, just to clarify your scope.",
      "Yes, Your Honor.",
      "Thank you, counsel.",
      "Respondent argues that section 4 controls--",
      "Wait a second, I have a real problem with your reading of section 4.",
      "Well, if you look at the history--",
      "How can you reconcile that? That makes no sense under our precedent.",
      "Under the 1998 amendment--",
      "Why wouldn't that lead to an absurd result in every circuit?"
    )
  )
  list(turns = turns, segments = segs)
}

test_that("pbinom_majority computes exact majority probabilities", {
  expect_equal(pbinom_majority(rep(0.5, 9)), 0.5, tolerance = 1e-12)
  expect_equal(pbinom_majority(rep(1.0, 9)), 1.0, tolerance = 1e-12)
  expect_equal(pbinom_majority(rep(0.0, 9)), 0.0, tolerance = 1e-12)
  # 5 certain petitioner votes out of 9 guarantees petitioner wins
  expect_equal(pbinom_majority(c(rep(1, 5), rep(0, 4))), 1.0, tolerance = 1e-12)
  expect_equal(pbinom_majority(c(rep(1, 4), rep(0, 5))), 0.0, tolerance = 1e-12)
})

test_that("argument_sg_net and argument_turn_cues extract SG alignment, interruptions, and skepticism", {
  p <- mk_tx()
  expect_equal(argument_sg_net(p, caption = "Alpha v. Beta"), 1)
  expect_equal(argument_sg_net(list(segments = tibble::tibble()), caption = "Alpha v. United States"), -1)
  expect_equal(argument_sg_net(list(segments = tibble::tibble()), caption = "Alpha v. Beta"), 0)

  cues <- argument_turn_cues(p)
  expect_true(cues$lw_cons > 0) # conservative bloc spoke much more to respondent
  expect_true(cues$lw_lib < 0)  # Kagan spoke only to petitioner
  # Roberts, Alito, Gorsuch each cut off respondent mid-sentence (`--`)
  rob <- cues$per_j[cues$per_j$name == "Roberts", ]
  expect_true(rob$j_lcut > 0)
  expect_true(rob$j_lsk > 0)
})

test_that("correlated_majority is symmetric, matches pbinom as rho -> 0, and tempers extremity under positive correlation", {
  blocs9 <- c(rep("cons", 6), rep("lib", 3))
  # Symmetry at 0.5
  expect_equal(correlated_majority(rep(0.5, 9), blocs9, 0.72, 0.86, 0.40), 0.5, tolerance = 1e-4)
  # Near-zero correlation reproduces independent Poisson-binomial
  p_mix <- c(0.75, 0.70, 0.80, 0.65, 0.72, 0.68, 0.35, 0.40, 0.30)
  expect_equal(
    correlated_majority(p_mix, blocs9, rho_cons = 0.002, rho_lib = 0.002, rho_cross = 0.001),
    pbinom_majority(p_mix),
    tolerance = 1e-3
  )
  # Positive correlation tempers overconfident independent P(>=5) toward 0.5
  p_hi <- rep(0.70, 9)
  expect_lt(correlated_majority(p_hi, blocs9, 0.72, 0.86, 0.40), pbinom_majority(p_hi))
  expect_gt(correlated_majority(p_hi, blocs9, 0.72, 0.86, 0.40), 0.65)
})

test_that("committed data/argument_lean.json v3 loads and scores both Jev and Option A fallback paths", {
  model <- load_argument_lean(file.path(REPO_ROOT, "data/argument_lean.json"))
  expect_false(is.null(model))
  expect_equal(model$version, "v3")
  expect_false(is.null(model$justice_v2))
  expect_false(is.null(model$justice_v2$b1_slope_offset))
  expect_false(is.null(model$panel_v2))
  expect_equal(model$panel_v2$mode, "correlated_probit")
  expect_false(is.null(model$justice_fallback))
  expect_false(is.null(model$panel_fallback))
  expect_equal(model$panel_fallback$mode, "correlated_probit")
  # Empirical-Bayes shrunk slopes: Jackson > Roberts
  expect_gt(model$justice_v2$b1_slope_offset$Jackson, model$justice_v2$b1_slope_offset$Roberts)

  p <- mk_tx()
  sides <- argument_sides(p)
  panel9 <- c("Roberts", "Thomas", "Alito", "Sotomayor", "Kagan", "Gorsuch", "Kavanaugh", "Barrett", "Jackson")

  # Option A zero-API fallback path (no jev_scores)
  jl_fb <- justice_leans(model, p, sides, caption = "Alpha v. Beta", jev_scores = NULL, panel = panel9)
  expect_equal(attr(jl_fb, "lean_source"), "v2_stats")
  expect_equal(nrow(jl_fb), 9L)
  expect_true(all(is.finite(jl_fb$p) & jl_fb$p > 0 & jl_fb$p < 1))
  p_fb <- case_lean(model, sides, jl = jl_fb)
  expect_true(is.finite(p_fb) && p_fb > 0.5 && p_fb < 1)

  # Primary v3 Jev path
  jev_mock <- list(justices = list(
    Roberts = list(score = 1.6),
    Alito   = list(score = 1.8),
    Gorsuch = list(score = 1.7),
    Kagan   = list(score = -0.8)
  ))
  jl_v2 <- justice_leans(model, p, sides, caption = "Alpha v. Beta", jev_scores = jev_mock, panel = panel9)
  expect_equal(attr(jl_v2, "lean_source"), "v2_jev")
  expect_equal(nrow(jl_v2), 9L)
  p_v2 <- case_lean(model, sides, jl = jl_v2)
  expect_true(is.finite(p_v2) && p_v2 > 0.5 && p_v2 < 1)

  # Legacy v1 case_lean(model, sides) without jl still works cleanly
  p_v1 <- case_lean(model, sides)
  expect_true(is.finite(p_v1) && p_v1 > 0 && p_v1 < 1)

  # Passing a term_court()-shaped tibble (with Date columns) must work cleanly
  # and match passing panel$name (regression for charToDate error in render_argument_readers).
  tc25 <- tibble::tibble(
    name  = panel9,
    cj    = panel9 == "Roberts",
    from  = as.Date("2005-09-29"),
    to    = as.Date(NA),
    label = ifelse(panel9 == "Roberts", "Roberts, C.J.", panel9)
  )
  jl_df <- justice_leans(model, p, sides, caption = "Alpha v. Beta", jev_scores = jev_mock, panel = tc25)
  expect_equal(nrow(jl_df), nrow(tc25))
  expect_equal(jl_df$p, jl_v2$p, tolerance = 1e-12)
})
