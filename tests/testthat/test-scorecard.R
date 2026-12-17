source_repo("R/palette.R")
source_repo("R/site_nav.R")
source_repo("R/site_meta.R")
source_repo("R/page_style.R")
source_repo("R/forecast_log.R")
source_repo("R/scorecard.R")

test_that("scorecard_filing_reference reads baseline rolling-origin metrics from model_facts.json", {
  ref <- scorecard_filing_reference(file.path(REPO_ROOT, "data"))
  expect_true(grepl("^Rolling origin, OT\\d+", ref$scheme))
  expect_gt(ref$rows, 1000L)
  expect_gt(ref$events, 50L)
  expect_gt(ref$auc, 0.7)
  expect_lt(ref$auc, 1.0)
  expect_gt(ref$brier_skill, 0)
  expect_gt(ref$top10_obs, 0.1)
  expect_gt(ref$top10_pred, 0.1)
})

test_that("build_scorecard includes prospective pre-distribution at-filing rows and enriches conference cases", {
  old_wd <- setwd(REPO_ROOT)
  on.exit(setwd(old_wd), add = TRUE)
  tmp <- tempfile("scorecard_filing_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  dir.create(file.path(tmp, "cases"), recursive = TRUE)
  dir.create(file.path(tmp, "orders", "data"), recursive = TRUE)
  dir.create(file.path(tmp, "conferences"), recursive = TRUE)

  # Conference forecast ledger (one decided conference)
  jsonlite::write_json(list(
    `26-304@2026-12-11` = list(
      docket = "26-304", conf_date = "2026-12-11", scored_on = "2026-11-18",
      model_id = "abc123", p_grant_now = 0.76, p_gvr_now = 0.01, p_grant_ever = 0.80,
      conf_idx = 2L, n_relists = 1L, held = FALSE
    ),
    `26-316@2026-12-11` = list(
      docket = "26-316", conf_date = "2026-12-11", scored_on = "2026-11-18",
      model_id = "abc123", p_grant_now = 0.02, p_gvr_now = 0.01, p_grant_ever = 0.03,
      conf_idx = 1L, n_relists = 0L, held = FALSE
    )
  ), file.path(tmp, "cases", "forecasts.json"), auto_unbox = TRUE)

  # Pre-distribution headline shadow log
  jsonlite::write_json(list(
    # Two pre_dist entries for 26-304: earliest (2026-10-20) must win
    `26-304@2026-10-20` = list(dkt = "26-304", as_of = "2026-10-20", stage = "pre_dist", age_b = "31-60", head = 0.855, src = "base", day = 0.785, dm = "2026-10-20"),
    `26-304@2026-11-03` = list(dkt = "26-304", as_of = "2026-11-03", stage = "pre_dist", age_b = "31-60", head = 0.810, src = "base", day = 0.790, dm = "2026-10-20"),
    # Denied petition logged before distribution
    `26-316@2026-10-20` = list(dkt = "26-316", as_of = "2026-10-20", stage = "pre_dist", age_b = "0-30", head = 0.015, src = "base", day = 0.012, dm = "2026-10-20"),
    # Still-pending petition logged before distribution
    `26-500@2026-11-10` = list(dkt = "26-500", as_of = "2026-11-10", stage = "pre_dist", age_b = "0-30", head = 0.320, src = "base", day = 0.300, dm = "2026-10-20"),
    # Non-base / distributed entry must be ignored
    `26-999@2026-11-01` = list(dkt = "26-999", as_of = "2026-11-01", stage = "dist", age_b = "31-60", head = 0.450, src = "ever", day = 0.410, dm = "2026-10-20"),
    # Habeas petition must be excluded
    `26-888@2026-10-20` = list(dkt = "26-888", as_of = "2026-10-20", stage = "pre_dist", age_b = "0-30", head = 0.005, src = "base", day = 0.005, dm = "2026-10-20"),
    # Order on same day as as_of must NOT count as a post-logging outcome
    `26-777@2026-12-14` = list(dkt = "26-777", as_of = "2026-12-14", stage = "pre_dist", age_b = "0-30", head = 0.020, src = "base", day = 0.020, dm = "2026-10-20")
  ), file.path(tmp, "cases", "headline_shadow.json"), auto_unbox = TRUE)

  jsonlite::write_json(list(
    `26-304` = "United States v. Jackson",
    `26-316` = "Apple Inc. v. ITC",
    `26-500` = "Alpha v. Beta",
    `26-777` = "Same Day v. Test"
  ), file.path(tmp, "cases", "search.json"), auto_unbox = TRUE)

  jsonlite::write_json(list(
    `121126zr`  = list(date = "2026-12-11", kind = "misc"),
    `121426zor` = list(date = "2026-12-14", kind = "list")
  ), file.path(tmp, "orders", "orders.json"), auto_unbox = TRUE)

  jsonlite::write_json(list(
    list(dkt = "26-304", section = "granted", text = "Petition GRANTED.")
  ), file.path(tmp, "orders", "data", "121126zr.json"), auto_unbox = TRUE)

  jsonlite::write_json(list(
    list(dkt = "26-316", section = "denied", text = "Petition DENIED."),
    list(dkt = "26-888", section = "habeas", text = "Petition for a writ of habeas corpus is denied."),
    list(dkt = "26-777", section = "denied", text = "Petition DENIED.")
  ), file.path(tmp, "orders", "data", "121426zor.json"), auto_unbox = TRUE)

  sc <- build_scorecard(tmp, as_of = as.Date("2026-12-17"))
  expect_false(is.null(sc$reference_filing))
  expect_equal(length(sc$filing), 4L)

  by_dkt <- setNames(sc$filing, vapply(sc$filing, `[[`, "", "dkt"))
  expect_setequal(names(by_dkt), c("26-304", "26-316", "26-500", "26-777"))
  expect_false("26-999" %in% names(by_dkt))
  expect_false("26-888" %in% names(by_dkt))

  # Earliest pre_dist entry wins for 26-304
  expect_equal(by_dkt[["26-304"]]$p, 0.855)
  expect_equal(by_dkt[["26-304"]]$scored_on, "2026-10-20")
  expect_equal(by_dkt[["26-304"]]$outcome, "granted")
  expect_equal(by_dkt[["26-304"]]$decided, "2026-12-11")

  expect_equal(by_dkt[["26-316"]]$outcome, "denied")
  expect_equal(by_dkt[["26-316"]]$decided, "2026-12-14")
  expect_equal(by_dkt[["26-500"]]$outcome, "pending")
  expect_true(is.na(by_dkt[["26-500"]]$decided))
  # Same-day order is ignored (strictly > scored_on)
  expect_equal(by_dkt[["26-777"]]$outcome, "pending")

  # Conference rows carry p_filing / filing_on enrichment
  c_by_dkt <- setNames(sc$cases, vapply(sc$cases, `[[`, "", "dkt"))
  expect_equal(c_by_dkt[["26-304"]]$p_filing, 0.855)
  expect_equal(c_by_dkt[["26-304"]]$filing_on, "2026-10-20")
  expect_equal(c_by_dkt[["26-316"]]$p_filing, 0.015)

  # Rendered page + JS are written and carry no unresolved tokens
  render_scorecard_page(tmp)
  html <- paste(readLines(file.path(tmp, "scorecard", "index.html"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(tmp, "scorecard", "scorecard.js"), warn = FALSE), collapse = "\n")
  expect_false(grepl("@[a-z-]+@", html))
  expect_true(grepl("headline_shadow.json", html, fixed = TRUE))
  expect_true(grepl("BASIS === \"filing\"", js, fixed = TRUE))
})
