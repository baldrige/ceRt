source_repo("R/palette.R")
source_repo("R/grant_pace.R")

extract_gp_json <- function(html) {
  m <- regexec("var GRANT_PACE=(\\{.*?\\});</script>", html, perl = TRUE)
  hit <- regmatches(html, m)[[1]]
  testthat::expect_true(length(hit) >= 2L)
  jsonlite::fromJSON(hit[2], simplifyVector = FALSE)
}

sample_grants <- function() {
  data.frame(
    dkt = c(
      "18-1", "18-2", "18-3",
      "25-1", "25-2", "25-3", "25-4",
      "25-900", "26-1", "26-2", "26-3", "26-future"
    ),
    date = as.Date(c(
      "2018-09-27", "2018-11-02", "2019-01-11",
      "2025-09-29", "2025-10-10", "2025-12-05", "2026-02-20",
      "2026-03-10", "2026-09-30", "2026-10-16", "2026-11-13", "2026-12-20"
    )),
    stringsAsFactors = FALSE
  )
}

sample_gn <- function() {
  data.frame(
    term = c(
      18L, 18L,
      25L, 25L, 25L,
      26L, 26L, 26L, 26L, 26L, 26L, 26L, 26L
    ),
    dkt = c(
      "18-1", "18-2",
      "25-1", "25-2", "25-3",
      "25-10",   # carryover before Jan 1, 2026 -> clamped to day 0
      "25-900",  # missing granted date, filled from sample_grants (2026-03-10)
      "26-1",    # consolidated pair (group G1) -> earliest grant date 2026-09-30
      "26-2",    # consolidated pair (group G1) -> deduplicated
      "26-3",    # normal case (2026-11-13)
      "26-r46",  # pre-argument Rule 46 dismissal -> excluded
      "25A100",  # emergency stay application with no grant date -> excluded
      "26-future" # granted after as_of -> excluded
    ),
    group = c(
      "18-1", "18-2",
      "25-1", "25-2", "25-3",
      "25-10",
      NA_character_,
      "G1",
      "G1",
      "",
      "26-r46",
      "25A100",
      "26-future"
    ),
    granted = c(
      "2018-04-16", "2018-09-27",
      "2025-03-10", "2025-09-29", "2025-12-05",
      "2025-12-15",
      "",
      "2026-09-30",
      "2026-10-16",
      "2026-11-13",
      "2026-06-15",
      NA_character_,
      "2026-12-20"
    ),
    argued = c(
      "2018-10-01", "2019-01-14",
      "2025-10-06", "2026-01-12", "2026-03-23",
      "2026-10-05",
      "2026-11-02",
      "2027-01-11",
      "2027-01-11",
      NA_character_,
      NA_character_,
      "2026-11-04",
      NA_character_
    ),
    decided = c(
      "2019-02-20", "2019-05-20",
      "2026-02-24", "2026-05-18", "2026-06-25",
      NA_character_,
      NA_character_,
      NA_character_,
      NA_character_,
      NA_character_,
      "2026-10-01",
      NA_character_,
      NA_character_
    ),
    result = c(
      "Reversed", "Affirmed",
      "Reversed", "Affirmed", "Vacated",
      NA_character_,
      NA_character_,
      NA_character_,
      NA_character_,
      NA_character_,
      "Dismissed under Rule 46",
      NA_character_,
      NA_character_
    ),
    stringsAsFactors = FALSE
  )
}

test_that("grant_pace_panel degrades cleanly when gn is NULL", {
  html <- grant_pace_panel(sample_grants(), term = 2026L, as_of = as.Date("2026-12-17"))
  expect_true(nzchar(html))
  expect_false(grepl("id='gp-mode'", html, fixed = TRUE))
  expect_false(grepl("Switch to", html, fixed = TRUE))
  expect_false(grepl("@[a-z0-9_:-]+@", html, perl = TRUE))

  gp <- extract_gp_json(html)
  expect_identical(gp$active, "window")
  expect_true("window" %in% names(gp$views))
  expect_false("argued" %in% names(gp$views))
  expect_false(isTRUE(gp$views$window$done))
  expect_equal(gp$views$window$nMonths, 12L)
  expect_equal(gp$views$window$startMonth, 7L)
  # 26-future (2026-12-20) must be excluded as_of 2026-12-17 -> 3 grants in OT2026 window
  expect_equal(length(gp$views$window$terms[["2026"]]), 3L)
})

test_that("grant_pace_panel builds both views and toggle when gn is supplied", {
  html <- grant_pace_panel(sample_grants(), term = 2026L, as_of = as.Date("2026-12-17"), gn = sample_gn())
  expect_true(grepl("id='gp-mode'", html, fixed = TRUE))
  expect_true(grepl("Granted in OT2026", html, fixed = TRUE))
  expect_true(grepl("Argued in OT2026", html, fixed = TRUE))
  expect_false(grepl("@[a-z0-9_:-]+@", html, perl = TRUE))

  gp <- extract_gp_json(html)
  expect_identical(gp$active, "window")
  expect_true(all(c("window", "argued") %in% names(gp$views)))

  va <- gp$views$argued
  expect_identical(va$mode, "argued")
  expect_false(isTRUE(va$done))
  expect_equal(va$nMonths, 15L)
  expect_equal(va$startMonth, 0L)
  expect_identical(va$start, "2026-01-01")

  # OT2026 argued cases:
  # 25-10 (carryover 2025-12-15 -> day 0),
  # 25-900 (filled from grants: 2026-03-10 -> day 68),
  # G1 (26-1 + 26-2 consolidated -> earliest 2026-09-30 -> day 272),
  # 26-3 (2026-11-13 -> day 316).
  # Excluded: 26-r46 (pre-arg Rule 46), 25A100 (stay with NA granted), 26-future (after as_of).
  days_26 <- unlist(va$terms[["2026"]])
  expect_equal(days_26, c(0L, 68L, 272L, 316L))
  expect_true(grepl("granted 4 cases so far for argument in OT2026", va$summary, fixed = TRUE))
})

test_that("finished Term sets done = TRUE for both views", {
  html <- grant_pace_panel(sample_grants(), term = 2025L, as_of = as.Date("2026-12-17"), gn = sample_gn())
  gp <- extract_gp_json(html)
  expect_true(isTRUE(gp$views$window$done))
  expect_true(isTRUE(gp$views$argued$done))
  expect_false(grepl("projected", gp$views$argued$summary, ignore.case = TRUE))
  expect_true(grepl("granted 3 cases for argument in OT2025", gp$views$argued$summary, fixed = TRUE))
})

test_that("April-July date marks argued view done while grant window remains open", {
  html <- grant_pace_panel(sample_grants(), term = 2025L, as_of = as.Date("2026-05-15"), gn = sample_gn())
  gp <- extract_gp_json(html)
  expect_false(isTRUE(gp$views$window$done))
  expect_true(isTRUE(gp$views$argued$done))
})

test_that("Jan-Mar as_of includes year in argued-view asOf label to avoid ambiguity", {
  html <- grant_pace_panel(sample_grants(), term = 2026L, as_of = as.Date("2027-01-15"), gn = sample_gn())
  gp <- extract_gp_json(html)
  expect_identical(gp$views$argued$asOf, "January 15, 2027")
  expect_identical(gp$views$window$asOf, "January 15")
})

test_that("GRANT_PACE_CSS contains no raw hex color literals", {
  expect_false(grepl("#[0-9a-fA-F]{3,8}\\b", GRANT_PACE_CSS, perl = TRUE))
})
