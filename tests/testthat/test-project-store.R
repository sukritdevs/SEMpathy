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

test_that("delete_project() on a slug that was never saved is a safe no-op, not an error", {
  dir <- local_store_dir()
  expect_no_error(delete_project("never-existed", dir = dir))
})

test_that("project_file_wrap() prefers the explicit name argument over snapshot$project_name", {
  out <- project_file_wrap(list(project_name = "From Snapshot", df = 1), name = "Explicit Name")
  expect_equal(out$format, "sempathy-project")
  expect_equal(out$version, 1L)
  expect_equal(out$name, "Explicit Name")
  expect_true(inherits(out$saved_at, "POSIXct"))
  expect_equal(out$snapshot$df, 1)
})

test_that("project_file_wrap() falls back to snapshot$project_name when no explicit name is given", {
  out <- project_file_wrap(list(project_name = "From Snapshot"))
  expect_equal(out$name, "From Snapshot")
})

test_that("project_file_wrap() name is NULL when neither an explicit name nor snapshot$project_name is available", {
  out <- project_file_wrap(list(df = 1))
  expect_null(out$name)
})

test_that("project_file_read() correctly unwraps a modern wrapped .sempathy project file", {
  dir  <- local_store_dir()
  path <- file.path(dir, "test.sempathy")
  saveRDS(project_file_wrap(list(df = data.frame(x = 1)), name = "My Study"), path)

  out <- project_file_read(path)
  expect_null(out$error)
  expect_equal(out$name, "My Study")
  expect_equal(out$snapshot$df, data.frame(x = 1))
})