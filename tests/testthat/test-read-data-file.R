# Coverage gap closed: read_data_file() — the first thing that touches any
# user-uploaded file, previously untested. name_repair = "minimal" is
# deliberate (sanitize_sem_data_names() does the de-duplication/validation
# work downstream instead), so this also guards that raw, possibly-duplicate
# column names survive the initial read untouched.

test_that("read_data_file() reads a CSV into a plain data.frame with columns intact", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("a,b,c", "1,2,x", "3,4,y"), path)
  out <- read_data_file(path)
  expect_true(is.data.frame(out))
  expect_false(inherits(out, "tbl_df"))  # as.data.frame() strips the tibble class
  expect_equal(names(out), c("a", "b", "c"))
  expect_equal(out$a, c(1, 3))
  expect_equal(out$c, c("x", "y"))
})

test_that("read_data_file() preserves duplicate/raw column names verbatim (name_repair='minimal')", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("item,item,age", "1,2,30"), path)
  out <- read_data_file(path)
  expect_equal(names(out), c("item", "item", "age"))  # not silently renamed to item...1/item...2
})

test_that("read_data_file() reads a real .xlsx file (readxl's own bundled example) into a data.frame", {
  xlsx_path <- readxl::readxl_example("datasets.xlsx")
  out <- read_data_file(xlsx_path)
  expect_true(is.data.frame(out))
  expect_gt(nrow(out), 0)
  expect_gt(ncol(out), 0)
})

test_that("read_data_file() is case-insensitive on the file extension (.CSV works the same as .csv)", {
  path <- tempfile(fileext = ".CSV")
  writeLines(c("a,b", "1,2"), path)
  out <- read_data_file(path)
  expect_equal(names(out), c("a", "b"))
})

test_that("read_data_file() raises an informative error for an unsupported file type", {
  path <- tempfile(fileext = ".txt")
  writeLines("not tabular data", path)
  expect_error(read_data_file(path), "Unsupported file type")
})
