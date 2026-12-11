# Stub find_opening_doc_url so R/argument_nav.R does not source R/qp_extract.R
# (which loads pdftools, not installed in pr-tests.yml).
if (!exists("find_opening_doc_url", envir = globalenv(), inherits = FALSE)) {
  assign("find_opening_doc_url", function(events) NA_character_, envir = globalenv())
}
source_repo("R/palette.R")
source_repo("R/site_nav.R")
source_repo("R/site_meta.R")
source_repo("R/page_style.R")
source_repo("R/cert_funnel.R")
source_repo("R/argument_nav.R")

test_that("per-side counsel parsers extract petitioner, respondent, and amicus cleanly", {
  # 1. Argued. entry with generational suffix and amicus supporting petitioner
  txt <- paste0(
    "Argued. For petitioner: John G. Roberts, Jr., Washington, D. C. ",
    "For United States, as amicus curiae, supporting petitioner: Sarah M. Harris, Deputy Solicitor General, Washington, D. C. ",
    "For respondent: Paul D. Clement, Alexandria, Va."
  )
  c1 <- .arg_parse_argued_counsel(txt)
  expect_equal(c1$pet, "John G. Roberts, Jr.")
  expect_equal(c1$resp, "Paul D. Clement")
  expect_equal(c1$amicus, "Sarah M. Harris (for pet.)")
  expect_equal(c1$kind, "argued")

  # 2. Day Call rows with str_to_title quirks repaired
  dc <- data.frame(
    name = c("Matthew W.h. Wessler", "Charles L. Mccloud", "Aimee Brown"),
    side = c("petitioner", "respondent", "amicus supporting respondent"),
    stringsAsFactors = FALSE
  )
  c2 <- .arg_parse_daycall_counsel(dc)
  expect_equal(c2$pet, "Matthew W.H. Wessler")
  expect_equal(c2$resp, "Charles L. McCloud")
  expect_equal(c2$amicus, "Aimee Brown (for resp.)")
  expect_equal(c2$kind, "daycall")

  # 3. Parties Counsel of Record (live schema)
  pt <- tibble::tibble(
    type = c("Petitioner", "Petitioner", "Respondent"),
    attys = list("Second Lawyer", "Kannon K. Shanmugam", "D. John Sauer"),
    counsel_of_record = c(FALSE, TRUE, TRUE)
  )
  c3 <- .arg_parse_parties_counsel(pt)
  expect_equal(c3$pet, "Kannon K. Shanmugam")
  expect_equal(c3$resp, "D. John Sauer")
  expect_equal(c3$kind, "cor")
})

test_that("argument_term_page renders editorial sitting-grouped cards with QP, holding, counsel, and links", {
  tmp <- tempfile("arg_nav_test_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  long_qp <- paste(
    "Whether the phrase 'goods or services from a video tape service provider,'",
    "as used in the Video Privacy Protection Act of 1988, 18 U.S.C. 2710(a)(1),",
    "refers to all of a video tape service provider's goods or services or only to",
    "its audiovisual goods or services, and how lower courts should reconcile the",
    "statutory text with the circuit split between the Second and Sixth Circuits."
  )

  tbl <- tibble::tibble(
    dkt = c("25-459", "25-1103"),
    caption = c("Michael Salazar, Petitioner v. Paramount Global", "U.S. DOGE Service v. District Court"),
    term = c(2026L, 2026L),
    grant_date = as.Date(c("2026-01-26", "2026-10-05")),
    argued_date = as.Date(c("2026-10-14", NA)),
    scheduled_date = as.Date(c("2026-10-14", NA)),
    arg_ref = as.Date(c("2026-10-14", NA)),
    sitting_date = as.Date(c("2026-10-01", NA)),
    sitting = c("October 2026", NA_character_),
    status = c("Decided", "Granted"),
    decided_date = as.Date(c("2026-12-09", NA)),
    opinion_author = c("Gorsuch", NA_character_),
    opinion_url = c("https://www.supremecourt.gov/opinions/26pdf/25-459_2d83.pdf", NA_character_),
    opinion_page = c("/opinions/2026/25-459.html", NA_character_),
    holding = c("An individual qualifies as a consumer under the VPPA.", NA_character_),
    gn_writings = c("Barrett concurring", NA_character_),
    reader_href = c("/arguments/2026/25-459.html", NA_character_),
    lean_p = c(0.78, NA_real_),
    transcript_url = c(NA_character_, NA_character_),
    audio_url = c(NA_character_, NA_character_),
    subject = c("Privacy", "Privacy"),
    qp_raw = c(long_qp, "Whether the court of appeals departed from Cheney."),
    qp_short = c(
      "Whether the phrase 'goods or services' refers to all goods or only audiovisual goods.",
      "Whether the court of appeals departed from Cheney."
    ),
    counsel_pet = c("Joshua I. Hammack", "Kannon K. Shanmugam"),
    counsel_resp = c("Paul D. Clement", "D. John Sauer"),
    counsel_amicus = c(NA_character_, NA_character_),
    counsel_kind = c("argued", "cor")
  )

  out <- argument_term_page(tbl, 2026L, tmp)
  expect_true(file.exists(out))
  html <- paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

  # Masthead, PNAV slot, sitting sections, filter controls, open cards
  expect_true(grepl("class='smast-wm'", html, fixed = TRUE))
  expect_true(grepl("<!--PNAV--><!--/PNAV-->", html, fixed = TRUE))
  expect_true(grepl("2 cases argued or scheduled", html, fixed = TRUE))
  expect_true(grepl("<h2>October 2026</h2>", html, fixed = TRUE))
  expect_true(grepl("<h2>Not yet scheduled</h2>", html, fixed = TRUE))
  expect_true(grepl("id='an-subj'", html, fixed = TRUE))
  expect_true(grepl("<details class='an-card' open", html, fixed = TRUE))

  # Salazar card carries QP + Full question + Holding + Opinion links + Argument link + lean + Case CTA
  expect_true(grepl("Full question", html, fixed = TRUE))
  expect_true(grepl("An individual qualifies as a consumer under the VPPA.", html, fixed = TRUE))
  expect_true(grepl("href='../cases/25-459.html'", html, fixed = TRUE))
  expect_true(grepl("View case page", html, fixed = TRUE))
  expect_true(grepl("href='/arguments/2026/25-459.html'", html, fixed = TRUE))
  expect_true(grepl("78% pet.", html, fixed = TRUE))
  expect_true(grepl("href='/opinions/2026/25-459.html'", html, fixed = TRUE))
  expect_true(grepl("Gorsuch", html, fixed = TRUE))
  expect_true(grepl("Barrett concurring", html, fixed = TRUE))
  expect_true(grepl("Joshua I. Hammack", html, fixed = TRUE))
  expect_true(grepl("Paul D. Clement", html, fixed = TRUE))
  expect_true(grepl("(counsel of record)", html, fixed = TRUE))

  # Visible text has zero straight quotes (matching audit_site.R)
  vis <- gsub("(?is)<(script|style|pre|code|textarea)\\b.*?</\\1>", "", html, perl = TRUE)
  vis <- gsub("<[^>]*>", " ", vis, perl = TRUE)
  expect_false(grepl("['\"]|&quot;|&#39;|&apos;", vis, perl = TRUE))
})
