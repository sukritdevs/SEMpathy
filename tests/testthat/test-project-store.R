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

test_that("slugify_project_name() falls back to 'project' for empty, whitespace-only, or NULL input", {
  expect_equal(slugify_project_name(""), "project")
  expect_equal(slugify_project_name("   "), "project")
  expect_equal(slugify_project_name(NULL), "project")
  expect_equal(slugify_project_name("!!!"), "project")
})

test_that("project_store_dir() returns a directory that exists after being called", {
  dir <- project_store_dir()
  expect_true(dir.exists(dir))
})

test_that("read_project_manifest() returns an empty, correctly-shaped data frame when no manifest exists yet", {
  dir <- local_store_dir()
  out <- read_project_manifest(dir)
  expect_equal(nrow(out), 0)
  expect_setequal(names(out), c("Name", "Slug", "SavedAt", "SizeBytes"))
})

test_that("read_project_manifest() falls back to empty when the manifest file is corrupt or malformed", {
  dir <- local_store_dir()
  saveRDS(list(not = "a data frame"), file.path(dir, "manifest.rds"))
  out <- read_project_manifest(dir)
  expect_equal(nrow(out), 0)

  saveRDS(data.frame(Name = "x"), file.path(dir, "manifest.rds"))  # missing required columns
  out2 <- read_project_manifest(dir)
  expect_equal(nrow(out2), 0)
})

test_that("list_saved_projects() is a pass-through to read_project_manifest() for the given dir", {
  dir <- local_store_dir()
  expect_equal(list_saved_projects(dir), read_project_manifest(dir))
})

test_that("save_project_snapshot() writes the snapshot file and records it in the manifest", {
  dir  <- local_store_dir()
  snap <- list(df = data.frame(x = 1:3), project_name = "Study A")
  res  <- save_project_snapshot(snap, "Study A", dir = dir)

  expect_equal(res$slug, "study-a")
  expect_true(file.exists(res$path))
  manifest <- read_project_manifest(dir)
  expect_equal(manifest$Name, "Study A")
  expect_equal(manifest$Slug, "study-a")
  expect_gt(manifest$SizeBytes, 0)
})

test_that("save_project_snapshot() re-saving under the SAME name overwrites in place (same slug, one manifest row)", {
  dir  <- local_store_dir()
  save_project_snapshot(list(v = 1), "Study A", dir = dir)
  res2 <- save_project_snapshot(list(v = 2), "Study A", dir = dir)

  expect_equal(res2$slug, "study-a")
  manifest <- read_project_manifest(dir)
  expect_equal(nrow(manifest), 1)
  expect_equal(load_project_snapshot("study-a", dir = dir)$v, 2)
})

test_that("save_project_snapshot() disambiguates two DIFFERENT names that slugify to the same slug", {
  dir  <- local_store_dir()
  res1 <- save_project_snapshot(list(v = 1), "Study!!", dir = dir)
  res2 <- save_project_snapshot(list(v = 2), "Study??", dir = dir)  # both slugify to "study"

  expect_equal(res1$slug, "study")
  expect_equal(res2$slug, "study-2")
  manifest <- read_project_manifest(dir)
  expect_equal(nrow(manifest), 2)
})

test_that("load_project_snapshot() returns the exact saved object, and NULL for a slug that doesn't exist", {
  dir  <- local_store_dir()
  snap <- list(df = data.frame(x = 1:3), tag = "abc")
  save_project_snapshot(snap, "Study A", dir = dir)

  expect_equal(load_project_snapshot("study-a", dir = dir), snap)
  expect_null(load_project_snapshot("no-such-slug", dir = dir))
})

test_that("delete_project() removes both the snapshot file and its manifest row", {
  dir <- local_store_dir()
  res <- save_project_snapshot(list(v = 1), "Study A", dir = dir)
  expect_true(file.exists(res$path))

  delete_project("study-a", dir = dir)
  expect_false(file.exists(res$path))
  expect_equal(nrow(read_project_manifest(dir)), 0)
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

test_that("project_file_read() accepts a legacy raw-snapshot .rds (no wrapper) that has recognizable session fields", {
  dir  <- local_store_dir()
  path <- file.path(dir, "legacy.rds")
  saveRDS(list(df = data.frame(x = 1), latent_vars = list(F1 = "x1"), project_name = "Legacy Study"), path)

  out <- project_file_read(path)
  expect_null(out$error)
  expect_equal(out$name, "Legacy Study")
})

test_that("project_file_read() returns an error for an RDS file with unrelated content", {
  dir  <- local_store_dir()
  path <- file.path(dir, "unrelated.rds")
  saveRDS(list(some = "other", data = 123), path)

  out <- project_file_read(path)
  expect_false(is.null(out$error))
})

test_that("project_file_read() returns an error (not a crash) for a file that isn't valid RDS at all", {
  dir  <- local_store_dir()
  path <- file.path(dir, "not_rds.txt")
  writeLines("this is plain text, not an RDS file", path)

  out <- project_file_read(path)
  expect_false(is.null(out$error))
})
