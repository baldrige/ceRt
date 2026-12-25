# R/word_count.R and site_word_counts() in R/cert_model.R. pr-tests.yml does not
# install pdftools, so word_count.R is read without its library() line; nothing
# here opens a PDF.
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
source(file.path(REPO_ROOT, "R", "cert_model.R"))
WC <- new.env(parent = globalenv())
for (e in as.list(parse(file.path(REPO_ROOT, "R", "word_count.R"), encoding = "UTF-8")))
  if (!identical(e[[1]], quote(suppressPackageStartupMessages))) eval(e, WC)
parse_word_count <- WC$parse_word_count; word_count_suspect <- WC$word_count_suspect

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

test_that("brackets, spelled-out numbers and word limits are read for what they are", {
  expect_identical(parse_word_count("writ of certiorari contains [4,796] words, excluding"), 4796L)
  expect_identical(parse_word_count("in this matter contains (8,218) words, according"), 8218L)
  expect_identical(parse_word_count("the document contains 8,555, words, as counted"), 8555L)
  expect_identical(parse_word_count("contains 8,875 (eight thousand eight hundred seventy-five) words, excluding"), 8875L)
  expect_identical(parse_word_count("(A25-0831) contains . 3,710 \u2014 words, including"), 3710L)
  expect_identical(parse_word_count("the petition word count is 1062, the body"), 1062L)
  expect_identical(parse_word_count("under the 9,000 word limit, as it contains 4577 words, excluding"), 4577L)
  expect_identical(parse_word_count("are within the 9,000-word word limit, of 6,419 words (not including"), 6419L)
  expect_identical(parse_word_count("according to the Word 2007 word count tool, the Petition consists of 5,678 words, including"), 5678L)
  expect_true(is.na(parse_word_count("complies with the rule, which limits a petition for review to 9.000 words.")))
  expect_identical(parse_word_count("contains fewer than 9000 words (the maximum allowed by Rule 33.1(g)(i)), that is, no more than 6801 words"), 6801L)
  expect_identical(parse_word_count("in that it contains 4,196 total words which is less than 9,000 words."), 4196L)
  expect_identical(parse_word_count("Although the limit is 9,000 words, the pertinent portions contain just 3,492, as affirmed"), 3492L)
  expect_true(is.na(parse_word_count("In no event may the text of the petition exceed 9000 words.")))
  expect_true(is.na(parse_word_count("prepared on a computer using a Word 2016Word processing system")))
  expect_identical(parse_word_count("using a Word 2016Word processing system. The total number of words in the brief, inclusive of footnotes and exclusive of pages containing the table of contents, is 1785. Dated"), 1785L)
  expect_true(is.na(parse_word_count("the petition falls below the 9,000 word limit")))
  expect_true(is.na(parse_word_count("the document contains 0,452 words, excluding")))
})

test_that("a scan's count needs two passes to agree", {
  oc <- function(a, b, c) parse_word_count(WC$.ocr_count_text(function(d) switch(as.character(d), "300" = a, "200" = b, "400" = c)))
  say <- function(n) paste("the document contains", n, "words, excluding")
  expect_identical(oc(say("5,452"), say("5,452"), stop("not read")), 5452L)
  expect_identical(oc(say("8,549"), say("3,549"), say("3,549")), 3549L)
  expect_true(is.na(oc(say("8,549"), say("3,549"), say("3,540"))))
  expect_true(is.na(oc(say("8,549"), "", "")))
  expect_true(is.na(parse_word_count(say("E833"))))
  expect_identical(parse_word_count("The number of words in the document is 2,635. Respectfully"), 2635L)
})

test_that("only a short count from the old parser is fetched again", {
  expect_true(word_count_suspect(list(words = 796L, chars = 900L)))
  expect_false(word_count_suspect(list(words = 796L, chars = 900L, v = 2L)))
  expect_false(word_count_suspect(list(words = 8796L, chars = 900L)))
  expect_false(word_count_suspect(NULL))
  expect_true(word_count_suspect(list(words = 9000L, chars = 900L, v = 2L)))
  expect_true(word_count_suspect(list(words = 1746L, chars = 900L)))
  expect_false(word_count_suspect(list(words = 9000L, chars = 900L, v = 3L)))
})

test_that("a failed download leaves the cache alone; an unreadable scan is recorded blank", {
  p <- tempfile(fileext = ".json"); on.exit(unlink(p))
  write_json(list("26-1" = list(words = 796L, chars = 900L), "26-3" = list(words = 5000L, chars = 900L)), p, auto_unbox = TRUE)
  WC$fetch_word_count_text <- function(url) switch(url,
    bad = structure("", failed = TRUE), scan = "", good = "contains 8, 796 words")
  r <- WC$resolve_word_counts(c("26-1", "26-2", "26-3", "26-4"), c("bad", "scan", "good", "good"), p, max_new = 9, pace = 0, retry_unparsed = TRUE)
  expect_identical(r$words, c(NA, NA, 5000L, 8796L))
  j <- fromJSON(p, simplifyDataFrame = FALSE)
  expect_identical(j[["26-1"]]$words, 796L)      # kept, still suspect, tried again next run
  expect_null(j[["26-1"]]$v)
  expect_identical(j[["26-4"]]$v, WC$WORD_COUNT_VERSION)
})

test_that("scans that cannot be read do not look like throttling", {
  p <- tempfile(fileext = ".json"); on.exit(unlink(p))
  WC$fetch_word_count_text <- function(url) if (url == "last") "contains 4,000 words" else ""
  d <- paste0("26-", 1:15)
  r <- WC$resolve_word_counts(d, c(rep("scan", 14), "last"), p, max_new = 99, pace = 0)
  expect_identical(r$words[15], 4000L)
})

test_that("a suspect or malformed site count does not override the committed one", {
  p <- tempfile(fileext = ".json"); on.exit(unlink(p))
  writeLines('{"26-1":{"words":764,"chars":9},"26-2":{"words":764,"chars":9,"v":2},"26-3":{"words":{}},"26-4":{"words":null},"26-5":{"words":7000}}', p)
  expect_identical(site_word_counts(p)$words, c(NA, 764L, NA, NA, 7000L))
  m <- attach_word_counts(list("26-1" = list(words = 7764L)), site_word_counts(p))
  expect_identical(m[["26-1"]]$words, 7764L)
  expect_identical(nrow(site_word_counts(tempfile())), 0L)
  # The two copies of the rule agree.
  e <- expand.grid(words = c(764L, 1746L, 2007L, 5000L, 9000L), v = 1:3)
  j <- setNames(lapply(seq_len(nrow(e)), function(i) list(words = e$words[i], v = e$v[i])), paste0("26-", seq_len(nrow(e))))
  write_json(j, p, auto_unbox = TRUE)
  expect_identical(is.na(site_word_counts(p)$words), unname(vapply(j, word_count_suspect, logical(1))))
})
