source_repo("R/court_calendar.R")
source_repo("R/site_calendar.R")

test_that("parse_court_today isolates #ctl00_MainEditable_RadEditToday and ignores calendar legend", {
  html_with_opinions <- paste(
    '<div id="ctl00_MainEditable_RadEditToday">',
    '  <ul>',
    '    <li>The Court will convene for a public session in the Courtroom at 10 a.m. The Justices will hear two&nbsp;<a href="#">oral arguments</a>.</li>',
    '    <li><span>The</span><span> Court may announce <a href="/opinions/slipopinion">opinions</a>, which are posted on the homepage after announcement from the Bench.</span></li>',
    '  </ul>',
    '</div>',
    '<div id="legend">The session may begin with the announcement of opinions.</div>',
    sep = "\n"
  )
  txt <- parse_court_today(html_with_opinions)
  expect_true(grepl("may announce opinions", txt, ignore.case = TRUE))
  expect_true(court_today_has_opinions(txt))

  # Argument day WITHOUT an opinion notice must return FALSE even though the
  # static legend below mentions "announcement of opinions".
  html_no_opinions <- paste(
    '<div id="ctl00_MainEditable_RadEditToday">',
    '  <ul>',
    '    <li>The Court will convene for a public session in the Courtroom at 10 a.m. The Justices will hear one oral argument.</li>',
    '  </ul>',
    '</div>',
    '<div id="legend">The session begins with the announcement of opinions.</div>',
    sep = "\n"
  )
  txt_no <- parse_court_today(html_no_opinions)
  expect_false(court_today_has_opinions(txt_no))

  # Conference day mentioning an order list only -> FALSE
  expect_false(court_today_has_opinions(
    "The Justices will meet in a private conference. The Court will release an order list at 9:30 a.m."
  ))
})

test_that("expected_opinion_days catches standalone opinion/non-argument days but ignores Conference/Non-argument slots", {
  cal <- data.frame(
    date  = as.Date(c("2026-12-08", "2026-12-09", "2026-12-11", "2027-01-08", "2027-05-18", "2027-06-17", "2027-06-21")),
    label = c("Argument Day", "Argument Day", "Conference Day",
              "Conference/Non-argument Day", "Non-argument Day",
              "Conference/Opinion Issuance Day", "Opinion Issuance Day"),
    kind  = c("argument", "argument", "conference", "conference", "nonargument", "conference", "opinion"),
    stringsAsFactors = FALSE
  )
  op <- expected_opinion_days(cal, as_of = as.Date("2026-12-08"))
  expect_equal(op$date, as.Date(c("2027-05-18", "2027-06-17", "2027-06-21")))
  expect_true(all(op$source == "calendar"))
})

test_that("upcoming_opinions merges cleanly with argument days on the same date (opinions before arguments)", {
  td <- tempfile("cal_test_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  op_df <- upcoming_opinions(data.frame(
    date   = as.Date(c("2026-12-07", "2026-12-09")),
    detail = c("Past day", "May be announced at 10 a.m."),
    source = c("today_notice", "today_notice"),
    stringsAsFactors = FALSE
  ), as_of = as.Date("2026-12-08"))
  expect_equal(nrow(op_df), 1L)
  expect_equal(op_df$kind, "opinion")
  expect_equal(op_df$label, "Opinions")
  expect_equal(op_df$href, "opinions/")

  p_op  <- file.path(td, "upcoming_opinions.json")
  p_arg <- file.path(td, "upcoming_args.json")
  write_upcoming(op_df, p_op)
  write_upcoming(.cal_df(
    as.Date("2026-12-09"), "argument", "2 arguments",
    "Grand v. City of University Heights · DHS v. D.V.D.", "arguments/arg_2026.html"
  ), p_arg)

  merged <- read_upcoming(c(p_arg, p_op), as_of = as.Date("2026-12-08"))
  expect_equal(nrow(merged), 2L)
  expect_equal(merged$date, as.Date(c("2026-12-09", "2026-12-09")))
  expect_equal(merged$kind, c("opinion", "argument"))
  expect_equal(merged$detail[1], "May be announced at 10 a.m.")
})
