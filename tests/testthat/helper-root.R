# Locate the repository root regardless of whether testthat runs with
# cwd = tests/testthat or cwd = repo root.
REPO_ROOT <- {
  d <- normalizePath(".", winslash = "/")
  if (dir.exists(file.path(d, "R"))) d
  else normalizePath(file.path(d, "..", ".."), winslash = "/")
}

source_repo <- function(rel, envir = globalenv()) {
  old <- setwd(REPO_ROOT)
  on.exit(setwd(old), add = TRUE)
  sys.source(rel, envir = envir)
}
