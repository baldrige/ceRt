source_repo("R/cert_funnel.R")

make_events <- function(...) {
  rows <- list(...)
  tibble::tibble(
    Date = vapply(rows, `[[`, character(1), 1L),
    `Proceedings and Orders` = vapply(rows, `[[`, character(1), 2L)
  )
}

test_that("funnel_case_type() classifies paid, IFP, app, orig, and motion dockets", {
  expect_equal(funnel_case_type("25-170"), "paid")
  expect_equal(funnel_case_type("25-5001"), "ifp")
  expect_equal(funnel_case_type("25A312"), "app")
  expect_equal(funnel_case_type("22O141"), "orig")
  expect_equal(funnel_case_type("26M23"), "motion")
  expect_equal(PETITION_TYPES, c("paid", "ifp"))
})

test_that("classify_petition_events() counts true relists and drops duplicates", {
  ev <- make_events(
    c("Sep 10, 2025", "DISTRIBUTED for Conference of 9/29/2025."),
    c("Sep 10, 2025", "DISTRIBUTED for Conference of 9/29/2025."),  # exact duplicate
    c("Sep 30, 2025", "DISTRIBUTED for Conference of 10/10/2025."),
    c("Oct 14, 2025", "Petition GRANTED.")
  )
  cls <- classify_petition_events(ev)
  expect_equal(cls$n_dist, 2L)
  expect_equal(cls$n_relists, 1L)
  expect_equal(cls$outcome, "granted")
  expect_equal(cls$outcome_date, as.Date("2025-10-14"))
})

test_that("classify_petition_events() excludes Rescheduled, CFR, and CVSG redistributions", {
  ev_resched <- make_events(
    c("Sep 10, 2025", "DISTRIBUTED for Conference of 9/29/2025."),
    c("Sep 25, 2025", "Rescheduled."),
    c("Oct 01, 2025", "DISTRIBUTED for Conference of 10/10/2025."),
    c("Oct 14, 2025", "Petition DENIED.")
  )
  expect_equal(classify_petition_events(ev_resched)$n_relists, 0L)
  expect_equal(classify_petition_events(ev_resched)$outcome, "denied")

  ev_cfr <- make_events(
    c("Sep 10, 2025", "DISTRIBUTED for Conference of 9/29/2025."),
    c("Sep 22, 2025", "Response Requested. (Due October 22, 2025)"),
    c("Nov 05, 2025", "DISTRIBUTED for Conference of 11/21/2025.")
  )
  cls_cfr <- classify_petition_events(ev_cfr)
  expect_equal(cls_cfr$n_relists, 0L)
  expect_true(cls_cfr$has_cfr)
  expect_equal(cls_cfr$outcome, "pending")

  ev_cvsg <- make_events(
    c("Sep 10, 2025", "DISTRIBUTED for Conference of 9/29/2025."),
    c("Oct 06, 2025", "The Solicitor General is invited to file a brief in this case expressing the views of the United States."),
    c("May 15, 2026", "DISTRIBUTED for Conference of 6/4/2026.")
  )
  expect_equal(classify_petition_events(ev_cvsg)$n_relists, 0L)
})

test_that("classify_petition_events() ignores same-conference re-entry and pre-conference moves", {
  # Same conference re-entered (25-7499 pattern)
  ev_same <- make_events(
    c("Sep 01, 2025", "DISTRIBUTED for Conference of 9/29/2025."),
    c("Sep 12, 2025", "DISTRIBUTED for Conference of 9/29/2025.")
  )
  expect_equal(classify_petition_events(ev_same)$n_relists, 0L)

  # Moved to later conference BEFORE the earlier one met (25-1413 pattern)
  ev_early <- make_events(
    c("Sep 01, 2025", "DISTRIBUTED for Conference of 9/29/2025."),
    c("Sep 20, 2025", "DISTRIBUTED for Conference of 10/10/2025.")
  )
  expect_equal(classify_petition_events(ev_early)$n_relists, 0L)
})

test_that("classify_petition_events() distinguishes GVR from plenary grant", {
  ev_gvr <- make_events(
    c("Sep 10, 2025", "DISTRIBUTED for Conference of 9/29/2025."),
    c("Oct 06, 2025", "Petition GRANTED. Judgment VACATED and case REMANDED for further consideration.")
  )
  expect_equal(classify_petition_events(ev_gvr)$outcome, "gvr")
})
