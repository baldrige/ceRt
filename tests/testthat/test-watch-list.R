source_repo("R/palette.R")
source_repo("R/site_nav.R")
source_repo("R/site_meta.R")
source_repo("R/page_style.R")
source_repo("R/cert_funnel.R")
source_repo("R/argument_nav.R")
source_repo("R/original_dockets.R")
source_repo("R/applications.R")
source_repo("R/watch_list.R")

mk_case <- function(dkt, caption, events, type = "paid", filed = "2026-09-01") {
  tibble::tibble(
    dkt = dkt,
    caption = caption,
    type = type,
    date = as.Date(filed),
    lower = "U.S. Court of Appeals for the Fifth Circuit",
    lower_date = as.Date("2026-05-01"),
    related = "",
    events = list(tibble::tibble(
      Date = events$Date,
      `Proceedings and Orders` = events$Text
    )),
    parties = list(tibble::tibble())
  )
}

test_that("summarize_watch_case classifies pending, relisted, decided, and application dockets", {
  today <- as.Date("2026-12-04")

  # Relisted petition with upcoming conference
  c_rel <- mk_case("25-123", "Alpha Corp., Petitioner v. Beta LLC, Respondent", list(
    Date = c("Sep 10, 2026", "Nov 12, 2026", "Nov 30, 2026"),
    Text = c("Petition for a writ of certiorari filed.",
             "DISTRIBUTED for Conference of 11/20/2026.",
             "DISTRIBUTED for Conference of 12/11/2026.")
  ))
  s_rel <- summarize_watch_case(c_rel, today = today)
  expect_equal(s_rel$c, "Alpha Corp. v. Beta LLC")
  expect_equal(s_rel$s, "Relisted")
  expect_equal(s_rel$k, "active")
  expect_equal(s_rel$rl, 1L)
  expect_equal(s_rel$nd, "2026-12-11")
  expect_equal(s_rel$nl, "Conference")
  expect_equal(s_rel$ld, "2026-11-30")

  # Denied petition has no upcoming date and kind == "decided"
  c_den <- mk_case("25-456", "Gamma v. Delta", list(
    Date = c("Sep 15, 2026", "Nov 02, 2026"),
    Text = c("DISTRIBUTED for Conference of 10/30/2026.", "Petition DENIED.")
  ))
  s_den <- summarize_watch_case(c_den, today = today)
  expect_equal(s_den$s, "Denied")
  expect_equal(s_den$k, "decided")
  expect_null(s_den$nd)
  expect_equal(s_den$ld, "2026-11-02")

  # Pending application
  c_app <- mk_case("25A312", "Applicant v. Respondent", list(
    Date = c("Dec 01, 2026"),
    Text = c("Application (25A312) for a stay, submitted to Justice Alito.")
  ), type = "app")
  s_app <- summarize_watch_case(c_app, today = today)
  expect_equal(s_app$s, "Application")
  expect_equal(s_app$k, "active")
  expect_equal(s_app$ld, "2026-12-01")
})

test_that("update_watch_status merges incrementally, stays byte-stable, and prunes old closed cases", {
  tmp <- tempfile("watch_site_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  today <- as.Date("2026-12-04")

  batch <- dplyr::bind_rows(
    mk_case("25-123", "Alpha v. Beta", list(
      Date = c("Nov 30, 2026"),
      Text = c("DISTRIBUTED for Conference of 12/11/2026.")
    )),
    # Closed case > 540 days ago should not bloat watch_status.json
    mk_case("22-999", "Ancient v. Case", list(
      Date = c("Jan 10, 2024"),
      Text = c("Petition DENIED.")
    ), filed = "2023-09-01")
  )

  n1 <- update_watch_status(batch, tmp, today = today)
  expect_equal(n1, 1L)
  out_p <- file.path(tmp, "cases", WATCH_STATUS_FILE)
  expect_true(file.exists(out_p))
  bytes1 <- readBin(out_p, "raw", file.info(out_p)$size)

  # Identical re-run is byte-stable
  n2 <- update_watch_status(batch, tmp, today = today)
  expect_equal(n2, 1L)
  bytes2 <- readBin(out_p, "raw", file.info(out_p)$size)
  expect_identical(bytes1, bytes2)

  # Passing the conference date clears the stale nd/nl without dropping the docket
  update_watch_status(NULL, tmp, today = as.Date("2026-12-15"))
  parsed <- jsonlite::fromJSON(out_p, simplifyVector = FALSE)
  expect_true("25-123" %in% names(parsed))
  expect_null(parsed[["25-123"]]$nd)
})

test_that("write_saved_page writes valid editorial HTML with active masthead and no straight quotes", {
  tmp <- tempfile("saved_page_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  out <- file.path(tmp, "saved.html")

  write_saved_page(out)
  expect_true(file.exists(out))
  html <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

  expect_true(grepl("class='smast-wm'", html, fixed = TRUE))
  expect_true(grepl("href='/saved.html' aria-current='page'", html, fixed = TRUE))
  expect_true(grepl("src=\"/watch.js\"", html, fixed = TRUE))
  expect_true(grepl("id=\"w-shared\"", html, fixed = TRUE))
  expect_true(grepl("id=\"w-export-ics\"", html, fixed = TRUE))

  # Visible text has no straight quotes (matches audit_site.R typographic quotes check)
  vis <- gsub("(?is)<(script|style|pre|code|textarea)\\b.*?</\\1>", "", html, perl = TRUE)
  vis <- gsub("<[^>]*>", " ", vis, perl = TRUE)
  expect_false(grepl("['\"]|&quot;|&#39;|&apos;", vis, perl = TRUE))
})
