# court_bucket(): which court a petition comes from. Every name here is one the
# docket has used. Two groups were misfiled until 2026-12-26: state courts read
# as "no court below", and Louisiana's numbered circuits read as federal ones.
source_repo("R/cert_model.R")
cb <- function(x, cap = "A, Petitioner v. B") court_bucket(x, rep(cap, length(x)))

test_that("state and D.C. appeals courts are state courts", {
  st <- c("District of Columbia Court of Appeals", "Appeals Court of Massachusetts",
          "Court of Civil Appeals of Alabama", "Court of Civil Appeals of Oklahoma, Second Division",
          "Arizona Court of Appeals", "Circuit Court of Maryland, Baltimore City",
          "Court of Appeal of Louisiana, First Circuit", "Court of Appeal of Louisiana, Fifth Circuit",
          "Supreme Court of Ohio", "Court of Appeal of California, Second Appellate District")
  expect_equal(cb(st), rep("STATE", length(st)))
})
test_that("federal courts and original writs keep their labels", {
  expect_equal(cb(c("United States Court of Appeals for the First Circuit",
                    "United States Court of Appeals for the Fifth Circuit",
                    "United States Court of Appeals for the District of Columbia Circuit",
                    "United States Court of Appeals for the Federal Circuit",
                    "United States Court of Appeals for the Armed Forces")),
               c("CA1", "CA5", "CADC", "CAFED", "CAAF"))
  expect_equal(cb(c("", NA, "United States Foreign Intelligence Surveillance Court of Review",
                    "United States District Court for the District of Columbia")), rep("OTHER", 4))
  expect_equal(cb("United States District Court for the Western District of Texas", "A, Appellants v. B"), "USDC_APPEAL")
})
test_that("the page key's list covers the corrected courts and no federal one", {
  expect_true(all(stringr::str_detect(c("District of Columbia Court of Appeals", "Appeals Court of Massachusetts",
    "Court of Civil Appeals of Alabama", "Court of Appeal of Louisiana, Third Circuit",
    "Circuit Court of Maryland, Baltimore City"), COURT_RELABELLED_RX)))
  expect_false(any(stringr::str_detect(c("United States Court of Appeals for the First Circuit",
    "United States Court of Appeals for the District of Columbia Circuit", "Supreme Court of Louisiana", ""), COURT_RELABELLED_RX)))
})
