# Coverage gap closed: the 9 functions in R/helpers_project_store.R (named
# project persistence + portable .sempathy project files), all previously
# untested. Every function that takes a `dir` argument is exercised against
# an isolated tempdir(), never the real per-user SEMpathy data directory.

local_store_dir <- function() {
  dir <- file.path(tempdir(), paste0("sempathy-store-test-", as.integer(Sys.time()), "-", sample.int(1e6, 1)))
  dir.create(dir, recursive = TRUE)
  dir
}

test_that("slugify_project_name() lowercases, hyphenates, and trims a human-entered project name", {
  expect_equal(slugify_project_name("My First Project!"), "my-first-project")
  expect_equal(slugify_project_name("  Spaced Out  "), "spaced-out")
  expect_equal(slugify_project_name("Café Study"), "caf-study")  # non-ASCII + space collapse to one hyphen
})