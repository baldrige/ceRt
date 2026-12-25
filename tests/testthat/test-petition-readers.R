# R/petition_signals.R and R/word_count.R: what a petition says, read right.
# pr-tests.yml does not install pdftools, so the two files are read without
# their library() line; nothing tested here opens a PDF.
suppressPackageStartupMessages(library(tidyverse))
for (f in c("petition_signals.R", "word_count.R"))
  for (e in as.list(parse(file.path(REPO_ROOT, "R", f), encoding = "UTF-8")))
    if (!identical(e[[1]], quote(suppressPackageStartupMessages))) eval(e, globalenv())

pet <- function(body) paste0("QUESTION PRESENTED\nWhether.\nSTATEMENT OF THE CASE\n", body, "\nCONCLUSION\nGrant.\n")
split <- function(x) extract_petition_signals(pet(x))$split_argued2
dissent <- function(x) extract_petition_signals(pet(x))$dissent_below2

test_that("a damaged thousands separator does not drop the thousands", {
  for (x in c("8,796", "8, 796", "8 ,796", "8.796", "8. 796", "8;796", "8 796", "8796", "8 , 7 9 6"))
    expect_identical(parse_word_count(paste("I certify that the document contains", x, "words, excluding")), 8796L, info = x)
  expect_identical(parse_word_count("the document contains2,635 words"), 2635L)
  expect_identical(parse_word_count("this brief contains 854 words, excluding"), 854L)
})

test_that("the tail of a number the scan mangled is no count", {
  for (x in c("8,g95", "\\2.06", "5*316", "'354", "b,175", "_5 \u2019 34"))
    expect_true(is.na(parse_word_count(paste("typeface, contains", x, "words, excluding"))), info = x)
})

test_that("only a short count from the old parser is fetched again", {
  expect_true(word_count_suspect(list(words = 796L, chars = 900L)))
  expect_false(word_count_suspect(list(words = 796L, chars = 900L, v = 2L)))
  expect_false(word_count_suspect(list(words = 8796L, chars = 900L)))
  expect_false(word_count_suspect(NULL))
})

test_that("a split is read in the words petitions use", {
  expect_true(split("There is a clear split amongst the circuits as to what test should apply."))
  expect_true(split("Courts note a split of authority on this question."))
  expect_true(split("The decision squarely conflicts with a decision of the D.C. Circuit."))
  expect_true(split("State courts have reached conflicting results regarding whether."))
  expect_true(split("Review is needed to resolve the cir-\ncuit split."))
  expect_false(split("There is no split of authority on this question."))
  expect_false(split("The decision conflicts with this Court's precedents."))
  expect_false(split("Reasonable jurists could disagree with the district court."))
})

test_that("a dissent below is read when the petition tells of it", {
  expect_true(dissent("The panel reversed. Judge Reyna dissented. Pet. App. 12a. He opined."))
  expect_true(dissent("A divided Third Circuit panel affirmed."))
  expect_true(dissent("The court denied rehearing en banc over seven dissents."))
  expect_false(dissent("Justice Thomas dissented in Morrison. Pet. App. 12a cites it."))
  expect_false(dissent("In Loper Bright, Judge Walker dissented from that reading."))
  expect_false(dissent("The court denied rehearing without noted dissent. Pet. App. 65a."))
  expect_false(dissent("The obligations of a dissenting employee differ. Pet. App. 13a."))
  expect_false(dissent("In United States v. Bryan, 159 F.4th 1274 (11th Cir. 2025), a divided Eleventh Circuit panel rejected that view."))
  expect_true(dissent("See Dilworth v. LG Chem, 355 So. 3d 201 (Miss. 2022). Judge Jones dissented. She saw the wrong side of a split. Pet. App. 31a."))
  expect_true(dissent("Judge Bumatay filed a dissenting opinion, arguing that 8 U.S.C. 1254a precluded review. Pet. App. 351a."))
  expect_false(dissent("She would have dissented but for precedent. Pet. App. 20a."))
  expect_false(dissent("The judgment was affirmed by an equally divided Court."))
})

test_that("a text layer with no words in it is not taken as read", {
  page <- strrep("The petition presents an important federal question. ", 20)
  expect_true(text_layer_usable(c(page, page)))
  expect_false(text_layer_usable(c("", "")))
  expect_false(text_layer_usable(rep("Filed stamp", 30)))
  expect_false(text_layer_usable(gsub("(\\w)", "\\1 ", page)))
})
