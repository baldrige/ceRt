source_repo("R/palette.R")
source_repo("R/site_nav.R")

test_that("pal() resolves known tokens and errors loudly on unknown ones", {
  expect_equal(pal("accent"), PALETTE[["accent"]])
  expect_equal(pal("stripe"), PALETTE_UI[["stripe"]])
  expect_error(pal("not-a-real-token"), "no such colour token", ignore.case = TRUE)
})

test_that("fill_palette() substitutes hex and rgb tokens and errors on leftovers", {
  css <- fill_palette("a{color:@accent@;background:rgba(@accent:rgb@,.1)}")
  expect_true(grepl(PALETTE[["accent"]], css, fixed = TRUE))
  expect_false(grepl("@", css, fixed = TRUE))
  expect_error(fill_palette("a{color:@missing@}"))
})

test_that("site_breadcrumb_jsonld() escapes quotes, backslashes, control chars, and <", {
  nasty <- "A \\ \"B\"\n</script><!--\t\r\x01C"
  out <- site_breadcrumb_jsonld(
    nasty,
    list(href = "/cases/", label = "Cases \"&\" \\ <test>")
  )

  # Must never contain an unescaped closing script tag or HTML comment opener
  inner_html <- sub("</script>$", "", out)
  expect_false(grepl("</script>", inner_html, fixed = TRUE))
  expect_false(grepl("<!--", out, fixed = TRUE))

  json_str <- sub('^<script type="application/ld\\+json">', "", inner_html)
  parsed <- jsonlite::fromJSON(json_str, simplifyVector = FALSE)
  expect_equal(parsed$itemListElement[[1]]$name, "Home")
  expect_equal(parsed$itemListElement[[2]]$name, "Cases \"&\" \\ <test>")
  expect_equal(parsed$itemListElement[[3]]$name, nasty)

  # NULL / NA label stays valid JSON
  out_na <- site_breadcrumb_jsonld(NA_character_)
  json_na <- sub('^<script type="application/ld\\+json">', "", sub("</script>$", "", out_na))
  parsed_na <- jsonlite::fromJSON(json_na, simplifyVector = FALSE)
  expect_equal(parsed_na$itemListElement[[2]]$name, "")
})

test_that("site_masthead() marks the active section and supports wordmark_only", {
  full <- site_masthead(active = "/conferences/")
  expect_true(grepl("href='/conferences/' aria-current='page'", full, fixed = TRUE))
  expect_true(grepl("class='smast-wm'", full, fixed = TRUE))

  bare <- site_masthead(wordmark_only = TRUE)
  expect_true(grepl("class='smast-wm'", bare, fixed = TRUE))
  expect_false(grepl("<nav ", bare, fixed = TRUE))
})
