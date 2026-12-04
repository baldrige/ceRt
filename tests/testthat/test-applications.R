source_repo("R/applications.R")

app_events <- function(...) {
  rows <- list(...)
  tibble::tibble(
    Date = vapply(rows, `[[`, character(1), 1L),
    `Proceedings and Orders` = vapply(rows, `[[`, character(1), 2L)
  )
}

test_that("application_profile() classifies referred full-Court stay rulings and admin stays", {
  ev <- app_events(
    c("Jul 10, 2025", "Application (25A10) for a stay presented to Justice Barrett."),
    c("Jul 11, 2025", "Response to application from respondent due July 15, 2025."),
    c("Jul 12, 2025", "UPON CONSIDERATION of the application, IT IS ORDERED that the order below is hereby stayed pending further order."),
    c("Jul 16, 2025", "Application (25A10) referred to the Court."),
    c("Jul 18, 2025", "Application (25A10) granted by the Court. Justice Sotomayor and Justice Kagan would deny the application.")
  )
  prof <- application_profile(ev, "25A10")
  expect_equal(prof$kind, "stay")
  expect_true(prof$referred)
  expect_equal(prof$admin_stay, as.Date("2025-07-12"))
  expect_equal(prof$outcome, "granted")
  expect_equal(prof$decided_by, "court")
  expect_true(prof$noted_dissent)
})

test_that("application_profile() resolves same-day refiling tie (17A1375 rule)", {
  # Same date: denial listed before refiling to the same Justice -> decided, not pending
  ev <- app_events(
    c("Jun 20, 2018", "Application (17A1375) for a stay presented to Justice Thomas."),
    c("Jun 21, 2018", "Application (17A1375) denied by Justice Thomas."),
    c("Jun 22, 2018", "Application (17A1375) denied by Justice Alito."),
    c("Jun 22, 2018", "Application (17A1375) refiled and submitted to Justice Alito.")
  )
  prof <- application_profile(ev, "17A1375")
  expect_equal(prof$outcome, "denied")
  expect_equal(prof$decided_by, "justice")
  expect_equal(prof$refiled, 1L)
})

test_that("application_profile() keeps granted extension over a later denial (22A209 rule)", {
  ev <- app_events(
    c("Aug 30, 2022", "Application (22A209) to extend the time to file a petition for a writ of certiorari presented to Justice Thomas."),
    c("Sep 02, 2022", "Application (22A209) granted by Justice Thomas extending the time to file until October 12, 2022."),
    c("Oct 05, 2022", "Application (22A209) denied by Justice Thomas.")
  )
  prof <- application_profile(ev, "22A209")
  expect_equal(prof$outcome, "granted")
  expect_equal(prof$outcome_date, as.Date("2022-09-02"))
})

test_that("application_applicant() reads only up to Applicant/v.", {
  expect_equal(
    application_applicant("Donald J. Trump, President of the United States, et al., Applicants v. Lisa Cook"),
    "Donald J. Trump, President of the United States, et al."
  )
  expect_equal(application_applicant("Alpha Corp. v. Beta LLC"), "Alpha Corp.")
})
