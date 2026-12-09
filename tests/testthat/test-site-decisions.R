source_repo("R/cert_funnel.R")
source_repo("R/original_dockets.R")
source_repo("R/applications.R")
source_repo("R/site_decisions.R")

mk_dec_case <- function(dkt, caption, dates, texts) {
  tibble::tibble(
    dkt = dkt,
    caption = caption,
    events = list(tibble::tibble(
      Date = dates,
      `Proceedings and Orders` = texts
    ))
  )
}

test_that(".merge_slip_listing keeps table decision dates while adding RSS holdings and companions", {
  rss <- .listing_df(
    dkt = c("25-459", "25-460", "26A476"),
    date = as.Date(c("2026-12-09", "2026-12-09", "2026-12-01")),
    url = c(
      "https://www.supremecourt.gov/opinions/26pdf/25-459_2d83.pdf",
      "https://www.supremecourt.gov/opinions/26pdf/25-459_2d83.pdf",
      "https://www.supremecourt.gov/opinions/26pdf/610us1r01_gebh.pdf"
    ),
    holding = c(
      "VPPA consumer holding.",
      "VPPA consumer holding.",
      "Fourth Circuit mandamus stayed."
    ),
    author = c("Gorsuch", "Gorsuch", "Per Curiam")
  )
  tbl <- .listing_df(
    dkt = c("25-459", "26A476"),
    date = as.Date(c("2026-12-09", "2026-10-14")),
    url = c(
      "https://www.supremecourt.gov/opinions/26pdf/25-459_2d83.pdf",
      "https://www.supremecourt.gov/opinions/26pdf/610us1r01_gebh.pdf"
    ),
    author = c("Gorsuch", "Per Curiam")
  )

  m <- .merge_slip_listing(rss, tbl)
  expect_equal(m$dkt, c("25-459", "26A476", "25-460"))
  expect_equal(m$date, as.Date(c("2026-12-09", "2026-10-14", "2026-12-09")))
  expect_equal(m$holding, c("VPPA consumer holding.", "Fourth Circuit mandamus stayed.", "VPPA consumer holding."))
  expect_equal(m$author, c("Gorsuch", "Per Curiam", "Gorsuch"))
  expect_true(all(m$kind == "slipopinion"))
})

test_that("recent_decisions discovers slip opinions ahead of docket JSON without false positives", {
  u_salazar <- "https://www.supremecourt.gov/opinions/26pdf/25-459_2d83.pdf"
  u_dissent <- "https://www.supremecourt.gov/opinions/26pdf/25-999_abcd.pdf"
  u_reprint <- "https://www.supremecourt.gov/opinions/26pdf/610us1r01_gebh.pdf"
  for (u in c(u_salazar, u_dissent, u_reprint)) assign(u, TRUE, envir = .pdf_check_memo)
  on.exit({
    for (u in c(u_salazar, u_dissent, u_reprint)) {
      if (exists(u, envir = .pdf_check_memo, inherits = FALSE)) rm(list = u, envir = .pdf_check_memo)
    }
  }, add = TRUE)

  cases <- dplyr::bind_rows(
    # Argued case whose last docket entry is >45 days old and lacks a judgment entry yet
    mk_dec_case(
      "25-459", "Michael Salazar, Petitioner v. Paramount Global",
      c("Jan 26, 2026", "Oct 13, 2026", "Oct 23, 2026"),
      c("Petition GRANTED.", "Argued. For petitioner: ...", "Record received from the U.S.C.A. 6th Circuit.")
    ),
    # Denied petition with only a dissent from denial on relatingtoorders
    mk_dec_case(
      "25-999", "Smith, Petitioner v. Jones",
      c("Nov 02, 2026", "Dec 07, 2026"),
      c("DISTRIBUTED for Conference of 12/04/2026.", "Petition DENIED. Justice Thomas, dissenting.")
    ),
    # Already-decided old application (>45 days ago) whose RSS pubDate moved on reprint
    mk_dec_case(
      "26A476", "FCC v. Brown",
      c("Oct 05, 2026", "Oct 14, 2026"),
      c("Application (26A476) for stay.", "Application (26A476) granted by the Court. Opinion per curiam.")
    )
  )

  listing <- .listing_df(
    dkt = c("25-459", "25-999", "26A476"),
    date = as.Date(c("2026-12-09", "2026-12-07", "2026-12-01")),
    url = c(u_salazar, u_dissent, u_reprint),
    holding = c("VPPA consumer holding.", NA_character_, "Old holding."),
    author = c("Gorsuch", "Thomas", "Per Curiam"),
    kind = c("slipopinion", "relatingtoorders", "slipopinion")
  )

  dec <- recent_decisions(cases, as_of = as.Date("2026-12-09"), days = 45L, listing = listing)
  expect_equal(nrow(dec), 1L)
  expect_equal(dec$dkt, "25-459")
  expect_equal(dec$date, as.Date("2026-12-09"))
  expect_equal(dec$caption, "Michael Salazar v. Paramount Global")
  expect_equal(dec$kind, "argued")
  expect_equal(dec$author, "Gorsuch")
  expect_true(is.na(dec$disposition))
  expect_equal(dec$opinion_url, u_salazar)
  expect_equal(dec$holding, "VPPA consumer holding.")
  expect_equal(dec$argued, as.Date("2026-10-13"))

  # Passing an empty listing forbids lookup and produces 0 rows
  empty <- recent_decisions(cases, as_of = as.Date("2026-12-09"), days = 45L, listing = .listing_df())
  expect_equal(nrow(empty), 0L)
})

test_that("docket judgment entry takes precedence over slip-opinion listing without duplicating", {
  u_salazar <- "https://www.supremecourt.gov/opinions/26pdf/25-459_2d83.pdf"
  assign(u_salazar, TRUE, envir = .pdf_check_memo)
  on.exit({
    if (exists(u_salazar, envir = .pdf_check_memo, inherits = FALSE)) rm(list = u_salazar, envir = .pdf_check_memo)
  }, add = TRUE)

  cases <- mk_dec_case(
    "25-459", "Michael Salazar, Petitioner v. Paramount Global",
    c("Jan 26, 2026", "Oct 13, 2026", "Dec 09, 2026"),
    c("Petition GRANTED.", "Argued.",
      paste0("Judgment REVERSED and case REMANDED. Gorsuch, J., delivered the opinion of the Court. ",
             "<a href='", u_salazar, "'>Slip Opinion</a>"))
  )
  listing <- .listing_df(
    dkt = "25-459",
    date = as.Date("2026-12-09"),
    url = u_salazar,
    holding = "VPPA consumer holding.",
    author = "Gorsuch",
    kind = "slipopinion"
  )

  dec <- recent_decisions(cases, as_of = as.Date("2026-12-09"), days = 45L, listing = listing)
  expect_equal(nrow(dec), 1L)
  expect_equal(dec$dkt, "25-459")
  expect_equal(dec$disposition, "Reversed and remanded")
  expect_equal(dec$author, "Gorsuch")
  expect_equal(dec$holding, "VPPA consumer holding.")
})
