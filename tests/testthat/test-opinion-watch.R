source_repo("R/opinion_watch.R")

# Provide minimal roster/key helpers if justices.R (which loads pdftools) is not loaded.
if (!exists("JUSTICE_ROSTER", envir = globalenv(), inherits = FALSE)) {
  assign("JUSTICE_ROSTER", tibble::tribble(
    ~name,        ~cj,   ~from,        ~to,
    "Roberts",    TRUE,  "2005-09-29", NA,
    "Thomas",     FALSE, "1991-10-23", NA,
    "Alito",      FALSE, "2006-01-31", NA,
    "Sotomayor",  FALSE, "2009-08-08", NA,
    "Kagan",      FALSE, "2010-08-07", NA,
    "Gorsuch",    FALSE, "2017-04-10", NA,
    "Kavanaugh",  FALSE, "2018-10-06", NA,
    "Barrett",    FALSE, "2020-10-27", NA,
    "Jackson",    FALSE, "2022-06-30", NA
  ) |> dplyr::mutate(from = as.Date(from), to = as.Date(to)), envir = globalenv())
}
if (!exists("justice_key", envir = globalenv(), inherits = FALSE)) {
  assign("justice_key", function(x) {
    x <- stringr::str_squish(x %||% "")
    x <- stringr::str_remove(x, ",?\\s*C\\.?\\s*J\\.?$")
    x <- stringr::str_to_title(tolower(x))
    x[!nzchar(x)] <- NA_character_
    x
  }, envir = globalenv())
}

test_that("ow_overlay_decided fills decided date and author ahead of Granted & Noted List", {
  tmp <- tempfile("ow_overlay_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  dir.create(file.path(tmp, "dashboards"), recursive = TRUE)
  dir.create(file.path(tmp, "arguments"), recursive = TRUE)

  gn <- tibble::tibble(
    term = c(25L, 26L, 26L, 26L, 26L),
    dkt = c("24-100", "25-459", "25-501", "25-502", "25-600"),
    group = c(1L, 9L, 12L, 12L, 15L),
    caption = c("OLD V. CASE", "SALAZAR V. PARAMOUNT GLOBAL",
                "CONSOL A V. B", "CONSOL C V. D", "STILL V. PENDING"),
    argued = as.Date(c("2025-10-14", "2026-10-14", "2026-10-15", "2026-10-15", "2026-10-16")),
    decided = as.Date(c("2025-12-10", NA, NA, NA, NA)),
    author = c("Kagan", NA_character_, NA_character_, NA_character_, NA_character_)
  )

  jsonlite::write_json(list(
    # Already decided in gn -> must not overwrite gn's decided date or author
    list(dkt = "24-100", date = "2025-12-15", kind = "argued", author = "Thomas"),
    # Newly decided argued slip opinion
    list(dkt = "25-459", date = "2026-12-09", kind = "argued", author = "Gorsuch"),
    # Lead of consolidated pair -> propagates to sibling 25-502 via shared (term, group)
    list(dkt = "25-501", date = "2026-12-10", kind = "argued", author = "Roberts, C.J."),
    # Non-argued application -> ignored
    list(dkt = "26A560", date = "2026-11-09", kind = "application", author = "Per Curiam")
  ), file.path(tmp, "dashboards", "decided.json"), auto_unbox = TRUE)

  ov <- ow_overlay_decided(gn, tmp)
  # Existing gn values preserved
  expect_equal(ov$decided[ov$dkt == "24-100"], as.Date("2025-12-10"))
  expect_equal(ov$author[ov$dkt == "24-100"], "Kagan")
  # 25-459 filled
  expect_equal(ov$decided[ov$dkt == "25-459"], as.Date("2026-12-09"))
  expect_equal(ov$author[ov$dkt == "25-459"], "Gorsuch")
  # Consolidated sibling 25-502 also filled
  expect_equal(ov$decided[ov$dkt == "25-502"], as.Date("2026-12-10"))
  expect_equal(ov$author[ov$dkt == "25-502"], "Roberts, C.J.")
  # Truly pending case untouched
  expect_true(is.na(ov$decided[ov$dkt == "25-600"]))

  # ow_state drops decided cases from pending and removes Gorsuch & Roberts from candidates
  st <- ow_state(ov, term = 26L, as_of = as.Date("2026-12-10"))
  expect_equal(st$out$dkt, "25-600")
  oct_w <- st$sits$written[[1]]
  expect_equal(unname(oct_w["Gorsuch"]), 1L)
  expect_equal(unname(oct_w["Roberts"]), 1L)
  expect_false("Gorsuch" %in% st$sits$cands[[1]])
  expect_false("Roberts" %in% st$sits$cands[[1]])
  expect_true("Barrett" %in% st$sits$cands[[1]])
})
