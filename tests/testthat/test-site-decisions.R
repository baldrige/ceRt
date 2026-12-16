source_repo("R/cert_funnel.R")
source_repo("R/original_dockets.R")
source_repo("R/applications.R")
# argument_nav.R loads gt/gtExtras/pdftools, which pr-tests.yml does not install.
# Provide a minimal classify_argument() / argument_term() stub if not already
# loaded so R/site_decisions.R can be sourced in the lightweight CI environment.
if (!exists("classify_argument", envir = globalenv(), inherits = FALSE)) {
  assign("classify_argument", function(events, application = FALSE) {
    empty <- tibble::tibble(
      scheduled_date = as.Date(NA), argued_date = as.Date(NA),
      decided_date = as.Date(NA), dismissed_date = as.Date(NA),
      n_settings = 0L, vided = FALSE, dig = FALSE,
      argued_text = NA_character_, first_argued_date = as.Date(NA),
      first_argued_text = NA_character_, opinion_author = NA_character_,
      opinion_url = NA_character_, status = "granted"
    )
    if (!is.data.frame(events) || !nrow(events)) return(empty)
    txt <- events[["Proceedings and Orders"]]; txt[is.na(txt)] <- ""
    edate <- suppressWarnings(lubridate::mdy(events$Date))
    ord <- order(edate); txt <- txt[ord]; edate <- edate[ord]
    arg_i <- which(stringr::str_detect(txt, stringr::regex("^Argued\\.", ignore_case = TRUE)))
    arg_d <- if (length(arg_i)) tail(edate[arg_i], 1) else as.Date(NA)
    dec_i <- which(stringr::str_detect(txt, stringr::regex(
      "Judgment (AFFIRMED|REVERSED|VACATED)|delivered the opinion of the Court|Opinion per curiam",
      ignore_case = TRUE)))
    if (!is.na(arg_d)) dec_i <- dec_i[edate[dec_i] >= arg_d]
    dec_d <- if (length(dec_i)) edate[dec_i[1]] else as.Date(NA)
    st <- if (!is.na(dec_d)) "Decided" else if (!is.na(arg_d)) "Argued" else "granted"
    empty$argued_date <- arg_d
    empty$decided_date <- dec_d
    empty$status <- st
    empty
  }, envir = globalenv())
}
if (!exists("argument_term", envir = globalenv(), inherits = FALSE)) {
  assign("argument_term", function(d) {
    d <- as.Date(d)
    as.integer(format(d, "%Y")) - as.integer(as.integer(format(d, "%m")) < 10L)
  }, envir = globalenv())
}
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

test_that("application detached writings handle Clerk 'which whom' typo and fallback when unparseable", {
  u_kmk <- "https://www.supremecourt.gov/opinions/26pdf/26a458_4gd5.pdf"
  u_unp <- "https://www.supremecourt.gov/opinions/26pdf/26a999_abcd.pdf"
  u_old <- "https://www.supremecourt.gov/opinions/26pdf/26a998_old1.pdf"
  for (u in c(u_kmk, u_unp, u_old)) assign(u, TRUE, envir = .pdf_check_memo)
  on.exit({
    for (u in c(u_kmk, u_unp, u_old)) {
      if (exists(u, envir = .pdf_check_memo, inherits = FALSE)) rm(list = u, envir = .pdf_check_memo)
    }
  }, add = TRUE)

  cases <- dplyr::bind_rows(
    mk_dec_case(
      "26A458",
      "K.M.K., Applicants v. Washington Interscholastic Activities Association, et al.",
      c("Dec 15, 2026", "Dec 15, 2026"),
      c(
        "Application (26A458) referred to the Court.",
        "Application (26A458) for an injunction pending appeal presented to Justice Kagan and by her referred to the Court is denied.  Justice Alito, which whom Justice Thomas joins, dissenting.  (Detached Opinion)"
      )
    ),
    mk_dec_case(
      "26A999",
      "Doe, Applicant v. Roe",
      c("Dec 15, 2026"),
      c("Application (26A999) presented to Justice Kagan and by her referred to the Court is denied. Statement of Justice Jackson respecting the denial. (Detached Opinion)")
    ),
    mk_dec_case(
      "26A998",
      "Foo, Applicant v. Bar",
      c("Dec 15, 2026"),
      c("Application (26A998) presented to Justice Kagan and by her referred to the Court is denied. Statement of Justice Jackson respecting the denial. (Detached Opinion)")
    )
  )

  listing <- .listing_df(
    dkt = c("26A458", "26A999", "26A998"),
    date = as.Date(c("2026-12-15", "2026-12-15", "2026-11-01")),
    url = c(u_kmk, u_unp, u_old),
    author = c("Alito", "Jackson", "Jackson"),
    kind = c("relatingtoorders", "relatingtoorders", "relatingtoorders")
  )

  dec <- recent_decisions(cases, as_of = as.Date("2026-12-16"), days = 45L, listing = listing)
  expect_equal(nrow(dec), 3L)

  kmk <- dec[dec$dkt == "26A458", ]
  expect_false(kmk$court_opinion)
  expect_equal(kmk$writings, "Alito, joined by Thomas, dissenting")
  expect_equal(kmk$writing_urls, paste("Alito", u_kmk))
  expect_true(is.na(kmk$opinion_url))

  # Unparseable separate writing still falls back to same-day listing URL
  unp <- dec[dec$dkt == "26A999", ]
  expect_false(unp$court_opinion)
  expect_true(is.na(unp$writings))
  expect_equal(unp$opinion_url, u_unp)

  # Different-day listing URL is not borrowed for a separate-writing-only row
  old <- dec[dec$dkt == "26A998", ]
  expect_true(is.na(old$opinion_url))
})
