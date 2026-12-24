source_repo("R/cert_model.R")
source_repo("R/forecast_log.R")

test_that("petitioner_counsel() reads both live JSON and archive schemas identically", {
  # Live JSON schema (build_party_side)
  live <- tibble::tibble(
    type = c("Petitioner", "Petitioner", "Respondent"),
    names = list("Alpha Corp.", "Alpha Corp.", "United States"),
    attys = list("Second Lawyer", "Paul D. Clement", "Solicitor General"),
    counsel_of_record = c(FALSE, TRUE, TRUE)
  )
  # Archive schema (data-raw/ot_*.rds)
  arch <- tibble::tibble(
    party = c("Petitioner", "Respondent"),
    names = list("Alpha Corp.", "United States"),
    attys = list("Paul D. Clement    Counsel of Record, Second Lawyer",
                 "Solicitor General    Counsel of Record")
  )
  expect_equal(petitioner_counsel(live), "Paul D. Clement")
  expect_equal(petitioner_counsel(arch), "Paul D. Clement")
  expect_false(petitioner_pro_se(live))
  expect_false(petitioner_pro_se(arch))

  pro_se_arch <- tibble::tibble(
    party = "Petitioner",
    names = list("Jane Q. Doe"),
    attys = list("Jane Q. Doe    Counsel of Record")
  )
  expect_true(petitioner_pro_se(pro_se_arch))
})

test_that("counsel_key() normalizes middle names and strips generational suffixes", {
  expect_equal(counsel_key("Neal K. Katyal"), "neal katyal")
  expect_equal(counsel_key("Neal Kumar Katyal"), "neal katyal")
  expect_equal(counsel_key("Robert L. Sirianni Jr."), "robert sirianni")
  expect_equal(counsel_key("John A. Smith III, Esq."), "john smith")
  # Initial-only first name with suffix falls back to surname, never "<name> jr"
  expect_equal(counsel_key("R. Carney Jr."), "carney")
  expect_equal(counsel_key(""), "")
})

test_that("append_forecasts() is future-only, append-only on first forecast, and respects cutoff", {
  tmp <- tempfile("flog-")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # Stub score_conference() in the environment where append_forecasts() resolves it
  call_n <- 0L
  fake_score <- function(models, caption, lower, parties, dt, ld, rel, events,
                         as_of, conf_idx, granted_dockets, signals) {
    call_n <<- call_n + 1L
    list(
      p_grant_now = if (call_n == 1L) 0.11 else 0.44,
      p_gvr_now = 0.02,
      p_grant_ever = if (call_n == 1L) 0.22 else 0.55,
      conf_idx = 1L,
      n_relists = 0L,
      held = FALSE
    )
  }
  old_sc <- if (exists("score_conference", envir = globalenv(), inherits = FALSE))
    get("score_conference", envir = globalenv()) else NULL
  assign("score_conference", fake_score, envir = globalenv())
  on.exit({
    if (is.null(old_sc)) rm("score_conference", envir = globalenv())
    else assign("score_conference", old_sc, envir = globalenv())
  }, add = TRUE)

  dist <- tibble::tibble(
    dkt = c("26-10", "26-20"),
    type = c("paid", "paid"),
    conf_date = as.Date(c("2026-11-01", "2026-11-20")),
    caption = c("Past v. Case", "Future v. Case"),
    lower = c("CA9", "CA9"),
    distribution_no = c(1L, 1L),
    events = list(NULL, NULL)
  )
  models <- list(conference = list(dummy = TRUE))

  # Run 1 on 2026-11-10: skips 2026-11-01 (past), logs 2026-11-20 (future)
  res1 <- append_forecasts(
    tmp, dist, models,
    as_of = as.Date("2026-11-10"),
    now = as.POSIXct("2026-11-10 07:00:00", tz = "UTC"),
    signals_map = list()
  )
  expect_equal(res1$added, 1L)
  expect_equal(res1$skipped_past, 1L)

  log1 <- read_forecast_log(tmp)
  expect_equal(names(log1), "26-20@2026-11-20")
  expect_equal(log1[["26-20@2026-11-20"]]$p_grant_now, 0.11)
  expect_equal(log1[["26-20@2026-11-20"]]$final$p_grant_now, 0.11)

  # Run 2 on 2026-11-15: must NOT overwrite first forecast, MUST update `final`
  append_forecasts(
    tmp, dist, models,
    as_of = as.Date("2026-11-15"),
    now = as.POSIXct("2026-11-15 07:00:00", tz = "UTC"),
    signals_map = list()
  )
  log2 <- read_forecast_log(tmp)
  expect_equal(log2[["26-20@2026-11-20"]]$p_grant_now, 0.11)
  expect_equal(log2[["26-20@2026-11-20"]]$scored_on, "2026-11-10")
  expect_equal(log2[["26-20@2026-11-20"]]$final$p_grant_now, 0.44)
  expect_equal(log2[["26-20@2026-11-20"]]$final$scored_on, "2026-11-15")

  # Run 3 on conference day AFTER 12:00 UTC cutoff: frozen, nothing changes
  res3 <- append_forecasts(
    tmp, dist, models,
    as_of = as.Date("2026-11-20"),
    now = as.POSIXct("2026-11-20 13:00:00", tz = "UTC"),
    signals_map = list()
  )
  expect_equal(res3$added, 0L)
  log3 <- read_forecast_log(tmp)
  expect_equal(log3[["26-20@2026-11-20"]]$final$scored_on, "2026-11-15")
})

test_that("extend_corpus() takes a newer outcome only for a petition still pending", {
  mk <- function(dkt, outcome) tibble::tibble(dkt = dkt, outcome = outcome, type = "paid")
  old <- mk(c("24-1", "24-2", "24-3"), c("denied", "pending", "pending"))
  e <- new.env(parent = globalenv())
  f <- extend_corpus; environment(f) <- e
  # Two files; the later one has the last word on 24-2.
  e$assemble_corpus <- function(paths) dplyr::bind_rows(mk(c("24-1", "24-2"), c("granted", "denied")),
                                                        mk(c("24-2", "25-9"), c("granted", "denied")))
  p <- c(tempfile(), tempfile()); file.create(p); on.exit(unlink(p))
  x <- f(old, p)
  expect_equal(sort(x$dkt), c("24-1", "24-2", "24-3", "25-9"))
  expect_equal(x$outcome[match(c("24-1", "24-2", "24-3", "25-9"), x$dkt)],
               c("denied", "granted", "pending", "denied"))
  expect_identical(f(old, character()), old)
  expect_error(f(old, "no/such/file.rds"), "no such file")
})
