# The case page's counsel panel: each side's lead counsel and whom they represent.
source_repo("R/interactive_theme.R"); source_repo("R/page_style.R"); source_repo("R/docket_page.R")
pt <- function(type, names, attys, firm = NA_character_, cor = TRUE)
  tibble::tibble(type = type, names = names, attys = attys, firm = firm, counsel_of_record = cor)
lab <- c("For petitioner", "For respondent")
txt <- function(h) str_squish(str_replace_all(str_replace_all(h, "<br>|</p>|</summary>", " | "), "<[^>]+>", ""))
n <- function(h, x) str_count(h, fixed(x))
pet <- pt("Petitioner", "Rachel B. Odom", "Lindsay Kistler")

test_that("26-502: both respondents' counsel, each with the party, the caption's first", {
  p <- rbind(pet, pt("Respondent", c("Minor Child E.O.D.", "Oklahoma"), c("Kathryn E. Gardner", "Kimberly A. Jantz"),
                     c("Public Defender's Office", "District Attorney's Office")))
  h <- docket_counsel_sides(p, "Rachel Beth Odom, Petitioner v. Oklahoma", lab)
  expect_equal(txt(h), paste("For petitioner | Lindsay Kistler | For respondents |",
    "Oklahoma | Kimberly A. Jantz | District Attorney's Office |",
    "Minor Child E.O.D. | Kathryn E. Gardner | Public Defender's Office |"))
  # Before the State appeared, the child's lawyer stood alone, unexplained.
  expect_match(txt(docket_counsel_sides(p[1:2, ], "Rachel Beth Odom, Petitioner v. Oklahoma", lab)),
               "For respondent | Minor Child E.O.D. | Kathryn E. Gardner", fixed = TRUE)
})

test_that("a lone counsel's party is named only where the caption leaves it unclear", {
  shown <- function(party, cap, firm = "A Firm")
    n(docket_counsel_sides(rbind(pet, pt("Respondents", party, "A. Lawyer", firm)), paste("Odom, Petitioner v.", cap), lab), "cparty") == 1
  expect_true(shown("Joe Pientka III", "James B. Comey, et al."))
  expect_true(shown("Nicholas Scutari", "Nicholas Scutari, et al."))
  expect_false(shown("Nicholas Scutari, et al.", "Nicholas Scutari, et al."))
  expect_false(shown("Bonta, Att'y Gen. of CA", "Rob Bonta, Attorney General of California"))
  expect_false(shown("S.F.", "S. F."))
  expect_false(shown("Warden", "Warden, Pendleton Correctional Facility"))
  expect_false(shown("SEC", "Securities and Exchange Commission", "Solicitor General"))
})

test_that("one attorney for several parties is listed once; two for one party share its heading", {
  h <- docket_counsel_sides(rbind(pet, pt("Respondents", c("Perry County", "York County", "York County"), c("M. Clay", "M. Clay", "B. Bunt"))),
                            "Odom, Petitioner v. Eakin, et al.", lab)
  expect_equal(n(h, "M. Clay"), 1L)
  h <- docket_counsel_sides(rbind(pet, pt("Respondent", "CNN, Inc.", c("K. Bolger", "T. Boutrous"))), "Odom, Petitioner v. CNN, Inc.", lab)
  expect_match(txt(h), "For respondent | K. Bolger | T. Boutrous |", fixed = TRUE)
})

test_that("a party with no counsel of record is listed and marked, but not a second spelling or a colleague", {
  p <- rbind(pet, pt("Respondents", c("Sidley Austin LLP", "American Psychological Association", "Sidley Austin LLP, et al., et al.", "Someone Else"),
                     c("T. Hentoff", "R. Brater", "J. Second", "C. League"), c("Williams", "Arent Fox", "Other LLP", "Williams"), c(TRUE, FALSE, FALSE, FALSE)))
  t <- txt(docket_counsel_sides(p, "Odom, Petitioner v. David H. Hoffman, et al.", lab))
  expect_match(t, "American Psychological Association | R. Brater | Arent Fox | Not listed as counsel of record", fixed = TRUE)
  expect_false(grepl("J. Second|C. League", t))
})

test_that("a long list folds, a long party name is cut, and markup is escaped", {
  k <- 18L
  p <- rbind(pet, pt("Respondents", c(strrep("Snyder Cty. Board, ", 20), paste("<b>Party", LETTERS[2:k])), paste("Lawyer", LETTERS[1:k])))
  h <- docket_counsel_sides(p, "Odom, Petitioner v. Bette Eakin, et al.", lab)
  expect_equal(n(h, "<summary>14 more</summary>"), 1L)
  expect_equal(n(h, "class='cname'"), k + 1L)
  expect_equal(n(h, "<b>"), 0L)
  expect_match(h, "&hellip;", fixed = TRUE)
})

test_that("missing or empty party lists give an empty panel", {
  expect_equal(docket_counsel_sides(NULL, "A v. B", lab), "")
  expect_equal(docket_counsel_sides(tibble::tibble(), "A v. B", lab), "")
  expect_equal(txt(docket_counsel_sides(pt("Petitioner", "Jane Doe", "Jane Doe", cor = FALSE), "In Re Jane Doe, Petitioner", lab)), "For petitioner | Jane Doe |")
})
