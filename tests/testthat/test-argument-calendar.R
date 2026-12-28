# parse_argument_calendar() on the layouts pdftools gives for the Court's own
# calendars, and the live panel built from them. The bracketed ("consolidated")
# cases were lost until 2026-12-28.
source_repo("R/argument_calendar.R")

# December 2026, as revised 1 December 2026.
dec <- "
                 SUPREME COURT OF THE UNITED STATES
                         OCTOBER TERM 2026
                 For the Session Beginning November 30, 2026
             Tuesday, December 1                               Tuesday, December 8
                    (3)                                               (2)
  25-246      JOUPPI V. ALASKA                      25-1017     REPUBLICAN NATIONAL
                                                                COMMITTEE V. MI FAMILIA
                                                                VOTA
            Wednesday, December 2                             Wednesday, December 9
                    (4)                                                (3)
  25-238)     KHAYA V. COOK COUNTY                  26-426      DEPT. OF HOMELAND
  25-566)     GRANT V. HIGGINS                                  SECURITY V. D. V. D.
              (Consolidated \u2013 1 hr. for argument)
                                                                      (4)
                                                    25-965      GRAND V. CITY OF
                                                                UNIVERSITY HEIGHTS
Court convenes at 10 a.m.                                            Revised \u2013 December 1, 2026
"

test_that("bracketed cases are rows of their own, on their own day and in one slot", {
  r <- parse_argument_calendar(dec)
  expect_equal(r$dkt, c("25-246", "25-238", "25-566", "25-1017", "26-426", "25-965"))
  expect_equal(format(r$date), c("2026-12-01", "2026-12-02", "2026-12-02", "2026-12-08", "2026-12-09", "2026-12-09"))
  expect_equal(r$slot, c(3L, 4L, 4L, 2L, 3L, 4L))
  expect_equal(r$caption[1:3], c("JOUPPI V. ALASKA", "KHAYA V. COOK COUNTY", "GRANT V. HIGGINS"))
})

test_that("the bracket is read when spaced from the docket or carried onto a wrapped line", {
  r <- parse_argument_calendar("
                         OCTOBER TERM 2024
                  For the Session Beginning February 24, 2025
              Monday, February 24                     Monday, March 3
                     (1)                                      (1)
   23-7809     GUTIERREZ V. SAENZ         23-1201)   CC/DEVAS LTD. V. ANTRIX
                                                 )   CORP. LTD.
                                          24-17 )    DEVAS MULTIMEDIA PRIVATE
                                                     LTD. V. ANTRIX CORP. LTD.
                                                     (Consolidated - 1 hr. for argument)
")
  expect_equal(r$dkt, c("23-7809", "23-1201", "24-17"))
  expect_equal(r$caption[2:3], c("CC/DEVAS LTD. V. ANTRIX CORP. LTD.", "DEVAS MULTIMEDIA PRIVATE LTD. V. ANTRIX CORP. LTD."))
  expect_equal(r$slot, c(1L, 1L, 1L))
})

test_that("the live panel gives a consolidated pair one ordinal and lists its counsel once", {
  source_repo("R/page_style.R")
  site <- withr::local_tempdir(); dir.create(file.path(site, "arguments"))
  cal <- data.frame(session = "2026-11-30", date = "2026-12-02", slot = c(4L, 4L, 5L),
                    dkt = c("25-238", "25-566", "25-1"), caption = c("KHAYA V. COOK COUNTY", "GRANT V. HIGGINS", "A V. B"))
  jsonlite::write_json(cal, file.path(site, "arguments", "calendar.json"))
  dc <- data.frame(date = as.Date("2026-12-02"), dkt = c("25-238", "25-566"),
                   name = c("Peter A. Patterson", "Elizabeth B. Prelogar"), side = c("petitioner", "respondent"))
  h <- as.character(live_argument_panel(site, as_of = as.Date("2026-12-01"), daycalls = dc))
  n <- function(x) lengths(regmatches(h, gregexpr(x, h, fixed = TRUE)))
  expect_equal(c(n("First"), n("Second"), n("Third")), c(2L, 1L, 0L))
  expect_equal(n("Peter A. Patterson (pet.) \u00b7 Elizabeth B. Prelogar (resp.)"), 1L)
  expect_equal(n("Prelogar"), 1L)
})
