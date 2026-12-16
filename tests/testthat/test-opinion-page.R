source_repo("R/palette.R")
source_repo("R/site_nav.R")
source_repo("R/site_meta.R")
source_repo("R/page_style.R")
source_repo("R/opinion_page.R")

test_that("opinion_worklist includes argued decisions from decided.json ahead of justices/lineups.json", {
  tmp <- tempfile("op_worklist_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  dir.create(file.path(tmp, "justices"), recursive = TRUE)
  dir.create(file.path(tmp, "cases"), recursive = TRUE)
  dir.create(file.path(tmp, "dashboards"), recursive = TRUE)
  dir.create(file.path(tmp, "arguments"), recursive = TRUE)

  jsonlite::write_json(list(
    `25-100` = list(
      url = "https://www.supremecourt.gov/opinions/25pdf/25-100_aaaa.pdf",
      decided = "2026-06-15",
      also = list()
    )
  ), file.path(tmp, "justices", "lineups.json"), auto_unbox = TRUE)

  jsonlite::write_json(list(
    `25-100` = "Alpha v. Beta",
    `25-459` = "Michael Salazar v. Paramount Global"
  ), file.path(tmp, "cases", "search.json"), auto_unbox = TRUE)

  jsonlite::write_json(list(
    # Already in lineups.json -> should not duplicate
    list(dkt = "25-100", date = "2026-06-15", kind = "argued",
         caption = "Alpha v. Beta",
         opinion_url = "https://www.supremecourt.gov/opinions/25pdf/25-100_old.pdf"),
    # New argued slip opinion not in lineups.json yet (http normalized to https)
    list(dkt = "25-459", date = "2026-12-09", kind = "argued",
         caption = "Salazar v. Paramount Global",
         opinion_url = "http://www.supremecourt.gov/opinions/26pdf/25-459_2d83.pdf"),
    # Consolidated argued pair sharing one PDF -> grouped into one worklist row
    list(dkt = "25-501", date = "2026-12-10", kind = "argued",
         caption = "Gamma v. Delta",
         opinion_url = "https://www.supremecourt.gov/opinions/26pdf/25-501_bbbb.pdf"),
    list(dkt = "25-502", date = "2026-12-10", kind = "argued",
         caption = "Epsilon v. Zeta",
         opinion_url = "https://www.supremecourt.gov/opinions/26pdf/25-501_bbbb.pdf"),
    # Application / summary rows belong to refresh_orders_cache(), not merits worklist
    list(dkt = "26A560", date = "2026-11-09", kind = "application",
         caption = "Mullin v. Friends",
         opinion_url = "https://www.supremecourt.gov/opinions/26pdf/26a560_onkq.pdf")
  ), file.path(tmp, "dashboards", "decided.json"), auto_unbox = TRUE)

  w <- opinion_worklist(tmp)
  expect_equal(nrow(w), 3L)
  expect_true("25-459" %in% w$dkt)
  expect_false("26A560" %in% w$dkt)

  sal <- w[w$dkt == "25-459", ]
  expect_equal(sal$url, "https://www.supremecourt.gov/opinions/26pdf/25-459_2d83.pdf")
  expect_equal(sal$decided, "2026-12-09")
  expect_equal(sal$term, 2026L)
  expect_equal(sal$caption, "Michael Salazar v. Paramount Global")
  expect_equal(sal$class, "merits")

  # Lineups entry wins for 25-100 (no duplicate, keeps lineups URL)
  a <- w[w$dkt == "25-100", ]
  expect_equal(nrow(a), 1L)
  expect_equal(a$url, "https://www.supremecourt.gov/opinions/25pdf/25-100_aaaa.pdf")

  # Consolidated pair grouped under 25-501 with both dockets in dkts and fallback caption
  g <- w[w$dkt == "25-501", ]
  expect_equal(nrow(g), 1L)
  expect_equal(sort(unlist(g$dkts)), c("25-501", "25-502"))
  expect_equal(g$caption, "Gamma v. Delta")
})

test_that("prioritize_opinion_worklist puts unbuilt new opinions ahead of older reprints", {
  work <- tibble::tibble(
    dkt = c("23-108", "22-1008", "25-459", "16-1189", "26A458"),
    decided = c("2024-06-21", "2024-05-16", "2026-12-09", "2018-06-28", "2026-12-15"),
    class = c("merits", "merits", "merits", "orders", "orders")
  )
  idx <- list(
    `23-108` = list(href = "/opinions/2023/23-108.html"),
    `22-1008` = list(href = "/opinions/2023/22-1008.html"),
    `25-459` = list(href = "/opinions/2026/25-459.html")
  )
  out <- prioritize_opinion_worklist(work, idx)
  expect_equal(out$dkt, c("26A458", "16-1189", "25-459", "23-108", "22-1008"))
})
