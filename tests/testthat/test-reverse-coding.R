# Coverage gap closed: check_reverse_coding(), reverse_item(),
# extract_prefix(), and get_prefix_groups() — the auto-scale-detection and
# reverse-coding-flagging logic every dataset passes through on Step 2, all
# previously untested.

test_that("reverse_item() correctly reverses a 1-5 Likert scale", {
  expect_equal(reverse_item(c(1, 2, 3, 4, 5)), c(5, 4, 3, 2, 1))
})

test_that("reverse_item() uses the OBSERVED min/max, not a hardcoded scale range", {
  # A 0-3 scale should reverse around 0+3=3, not around an assumed 1-5 range.
  expect_equal(reverse_item(c(0, 1, 2, 3)), c(3, 2, 1, 0))
})

test_that("reverse_item() ignores NA when determining min/max and preserves NA positions", {
  out <- reverse_item(c(1, NA, 3, 5))
  expect_equal(out[c(1, 3, 4)], c(5, 3, 1))
  expect_true(is.na(out[2]))
})

test_that("extract_prefix() strips a trailing numeric item suffix, with or without a reverse-code 'R'", {
  expect_equal(extract_prefix("anx1"), "anx")
  expect_equal(extract_prefix("anx12"), "anx")
  expect_equal(extract_prefix("anx1R"), "anx")
  expect_equal(extract_prefix("anx_1"), "anx")
  expect_equal(extract_prefix("anx.1"), "anx")
})

test_that("extract_prefix() leaves a name with no trailing digit unchanged", {
  expect_equal(extract_prefix("age"), "age")
})

test_that("get_prefix_groups() clusters columns with a shared prefix into scale_groups and leaves lone columns as singletons", {
  df <- data.frame(anx1 = 1, anx2 = 1, anx3 = 1, dep1 = 1, dep2 = 1, age = 1, check.names = FALSE)
  out <- get_prefix_groups(df)
  expect_setequal(names(out$scale_groups), c("anx", "dep"))
  expect_setequal(out$scale_groups$anx, c("anx1", "anx2", "anx3"))
  expect_setequal(out$scale_groups$dep, c("dep1", "dep2"))
  expect_equal(out$singletons, "age")
})

test_that("check_reverse_coding() flags an item with an R-suffix by name", {
  set.seed(1)
  df <- data.frame(anx1 = rnorm(50), anx2 = rnorm(50), anx3R = rnorm(50))
  out <- check_reverse_coding(df, list(anx = c("anx1", "anx2", "anx3R")))
  expect_true("anx3R" %in% out$Item)
  expect_match(out$Reason[out$Item == "anx3R"], "R-suffix")
})

test_that("check_reverse_coding() flags an item with a negative mean inter-item correlation, even without an R-suffix", {
  set.seed(1)
  n <- 200
  f <- rnorm(n)
  df <- data.frame(
    anx1 = f + rnorm(n, sd = 0.3),
    anx2 = f + rnorm(n, sd = 0.3),
    anx3 = -f + rnorm(n, sd = 0.3)   # negatively related to the other two -> likely mis-keyed
  )
  out <- check_reverse_coding(df, list(anx = c("anx1", "anx2", "anx3")))
  expect_true("anx3" %in% out$Item)
  expect_match(out$Reason[out$Item == "anx3"], "negative inter-item correlation")
})

test_that("check_reverse_coding() returns NULL for a scale with no flagged items", {
  set.seed(1)
  n <- 200
  f <- rnorm(n)
  df <- data.frame(anx1 = f + rnorm(n, sd = 0.2), anx2 = f + rnorm(n, sd = 0.2), anx3 = f + rnorm(n, sd = 0.2))
  out <- check_reverse_coding(df, list(anx = c("anx1", "anx2", "anx3")))
  expect_null(out)
})

test_that("check_reverse_coding() skips a scale with fewer than 2 available items instead of erroring", {
  df <- data.frame(anx1 = rnorm(20))
  expect_no_error(out <- check_reverse_coding(df, list(anx = c("anx1", "missing_item"))))
  expect_null(out)
})

test_that("check_reverse_coding() handles multiple scale groups independently in one call", {
  set.seed(1)
  n <- 200
  f1 <- rnorm(n); f2 <- rnorm(n)
  df <- data.frame(
    anx1 = f1 + rnorm(n, sd = 0.2), anx2 = f1 + rnorm(n, sd = 0.2), anx3R = rnorm(n),
    dep1 = f2 + rnorm(n, sd = 0.2), dep2 = f2 + rnorm(n, sd = 0.2)
  )
  out <- check_reverse_coding(df, list(anx = c("anx1", "anx2", "anx3R"), dep = c("dep1", "dep2")))
  expect_true("anx3R" %in% out$Item[out$Scale == "anx"])
  expect_false(any(out$Scale == "dep"))  # dep scale has no flagged items, contributes no rows
})
