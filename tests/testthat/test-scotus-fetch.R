source_repo("R/scotus_fetch.R")

test_that("scotus_fetch.R builds cases standalone without gt or pdftools", {
  po <- tibble::tibble(
    Date = c("Jul 01, 2026", "Jul 15, 2026"),
    Text = c("Petition for a writ of certiorari filed.", "DISTRIBUTED for Conference of 9/28/2026."),
    Links = list(
      tibble::tibble(
        Description = c("Petition", "Appendix"),
        DocumentUrl = c("https://www.supremecourt.gov/DocketPDF/26/26-1/pet.pdf",
                        "https://www.supremecourt.gov/DocketPDF/26/26-1/app.pdf")
      ),
      NULL
    )
  )
  j <- list(
    CaseNumber = "26-1",
    PetitionerTitle = "Alpha Corp.",
    RespondentTitle = "Beta LLC",
    DocketedDate = "July 1, 2026",
    LowerCourt = "United States Court of Appeals for the Ninth Circuit",
    LowerCourtCaseNumbers = "(25-1001)",
    LowerCourtDecision = "March 15, 2026",
    sJsonCaseType = "Paid",
    bCapitalCase = FALSE,
    RelatedCaseNumber = c("26-2"),
    Links = "Linked with 26A1",
    AttorneyHeaderPetitioner = "Attorneys for Petitioner",
    AttorneyHeaderRespondent = "Attorneys for Respondent",
    Petitioner = tibble::tibble(
      PartyName = c("Alpha Corp.", "Alpha Corp."),
      Attorney = c("Second Lawyer", "Paul D. Clement"),
      Title = c("Firm", "Clement & Murphy, PLLC"),
      Address = c("123 Main St", "706 Duke St"),
      City = c("Washington", "Alexandria"),
      State = c("DC", "VA"),
      Zip = c("20001", "22314"),
      Email = c("a@example.com", "b@example.com"),
      IsCounselofRecord = c(FALSE, TRUE)
    ),
    Respondent = tibble::tibble(),
    Other = tibble::tibble(
      PartyName = "Amicus Group",
      Attorney = "Jane Amicus",
      Title = "Amicus Firm",
      IsCounselofRecord = TRUE
    ),
    ProceedingsandOrder = po
  )

  rec <- build_case(j, "26-1")
  expect_equal(nrow(rec), 1L)
  expect_equal(rec$caption, "Alpha Corp. v. Beta LLC")
  expect_equal(rec$type, "paid")
  expect_equal(rec$date, as.Date("2026-07-01"))
  expect_equal(rec$lower_dkt, "25-1001")
  expect_equal(rec$petition_url, "https://www.supremecourt.gov/DocketPDF/26/26-1/pet.pdf")
  expect_equal(rec$parties[[1]]$attys[1], "Paul D. Clement")
  expect_equal(rec$amici[[1]]$firm[1], "Amicus Firm")
  expect_equal(rec$events[[1]]$docs_1[1], "Petition")
})

test_that("build_case() handles single-party captions, original dockets, and JS appeals", {
  po_js <- tibble::tibble(
    Date = "Aug 01, 2026",
    Text = "Statement as to jurisdiction filed.",
    Links = list(tibble::tibble(
      Description = "Main Document",
      DocumentUrl = "https://www.supremecourt.gov/DocketPDF/26/26-50/js.pdf"
    ))
  )
  j <- list(
    CaseNumber = "22O164",
    PetitionerTitle = "State of Texas",
    RespondentTitle = "",
    sJsonCaseType = "",
    ProceedingsandOrder = po_js
  )
  rec <- build_case(j, "22O164")
  expect_equal(rec$caption, "State of Texas")
  expect_equal(rec$type, "orig")
  expect_equal(rec$petition_url, "https://www.supremecourt.gov/DocketPDF/26/26-50/js.pdf")
})

test_that("fetch_is_degraded() flags >10% throttling loss", {
  ok_df <- tibble::tibble(dkt = c("26-1", "26-2"))
  attr(ok_df, "n_attempted") <- 10L
  attr(ok_df, "n_failed") <- 1L
  expect_false(fetch_is_degraded(ok_df))

  bad_df <- ok_df
  attr(bad_df, "n_failed") <- 2L
  expect_true(fetch_is_degraded(bad_df))
})
