# Coverage gap closed: run_reliability(), interpret_reliability(),
# compute_scale_totals(), get_descriptive_stats(), and get_correlations() —
# the classical-statistics layer (psych-based alpha/omega, scale scoring,
# descriptives, zero-order correlations) that every workflow touches before
# any SEM model is fit, all previously untested.

test_that("interpret_reliability() maps reliability coefficients to the correct verbal band at each boundary", {
  expect_equal(interpret_reliability(0.95), "Excellent (≥.90)")
  expect_equal(interpret_reliability(0.90), "Excellent (≥.90)")
  expect_equal(interpret_reliability(0.85), "Good (.80–.89)")
  expect_equal(interpret_reliability(0.80), "Good (.80–.89)")
  expect_equal(interpret_reliability(0.75), "Acceptable (.70–.79)")
  expect_equal(interpret_reliability(0.70), "Acceptable (.70–.79)")
  expect_equal(interpret_reliability(0.65), "Questionable (.60–.69)")
  expect_equal(interpret_reliability(0.60), "Questionable (.60–.69)")
  expect_equal(interpret_reliability(0.59), "Poor (< .60)")
  expect_equal(interpret_reliability(NA), "—")
})

test_that("run_reliability() flags a factor with fewer than two numeric items instead of computing anything", {
  df  <- data.frame(i1 = rnorm(50), label = letters[1:50], stringsAsFactors = FALSE)
  out <- run_reliability(df, list(F1 = c("i1", "label", "missing_item")), method = "both")
  expect_equal(out$N_Items, 1)  # 'label' isn't numeric, 'missing_item' isn't in df
  expect_match(out$Note, "at least two numeric items")
  expect_true(is.na(out$Alpha))
})

test_that("compute_scale_totals() adds a rowMeans column named '<factor>_mean' for type='mean'", {
  df  <- data.frame(x1 = c(1, 2, 3), x2 = c(3, 4, 5))
  out <- compute_scale_totals(df, list(F1 = c("x1", "x2")), type = "mean")
  expect_true("F1_mean" %in% out$added)
  expect_equal(out$df[["F1_mean"]], rowMeans(df))
  expect_length(out$skipped, 0)
})

test_that("compute_scale_totals() adds both '_mean' and '_sum' columns for type='both'", {
  df  <- data.frame(x1 = c(1, 2, 3), x2 = c(3, 4, 5))
  out <- compute_scale_totals(df, list(F1 = c("x1", "x2")), type = "both")
  expect_setequal(out$added, c("F1_mean", "F1_sum"))
  expect_equal(out$df[["F1_sum"]], rowSums(df))
})

test_that("compute_scale_totals() skips a factor with fewer than two available numeric items", {
  df  <- data.frame(x1 = c(1, 2, 3), label = c("a", "b", "c"), stringsAsFactors = FALSE)
  out <- compute_scale_totals(df, list(F1 = c("x1", "label", "missing")), type = "mean")
  expect_equal(out$skipped, "F1")
  expect_length(out$added, 0)
})

test_that("compute_scale_totals() avoids colliding with an existing column of the same generated name", {
  df  <- data.frame(x1 = c(1, 2), x2 = c(3, 4), F1_mean = c(99, 99))
  out <- compute_scale_totals(df, list(F1 = c("x1", "x2")), type = "mean")
  new_col <- out$added[1]
  expect_false(identical(new_col, "F1_mean"))  # must not silently overwrite the pre-existing column
  expect_equal(out$df[["F1_mean"]], c(99, 99))  # original column untouched
  expect_equal(out$df[[new_col]], rowMeans(df[c("x1", "x2")]))
})

test_that("compute_scale_totals() replaces non-finite row scores (e.g. from all-NA rows) with NA rather than Inf/NaN", {
  df  <- data.frame(x1 = c(1, NA, 3), x2 = c(2, NA, 4))
  out <- compute_scale_totals(df, list(F1 = c("x1", "x2")), type = "mean")
  expect_true(is.na(out$df[["F1_mean"]][2]))
})

test_that("get_descriptive_stats() flags high skewness/kurtosis and returns 'OK' for a roughly normal variable", {
  set.seed(1)
  # A handful of extreme high outliers on top of an otherwise normal variable
  # produces sample skewness comfortably over the >2 "Flag" threshold.
  df <- data.frame(normal = rnorm(500), skewed = c(rnorm(490), rep(25, 10)))
  out <- get_descriptive_stats(df, c("normal", "skewed"))
  expect_equal(out$Skew_flag[out$Variable == "normal"], "OK")
  expect_equal(out$Skew_flag[out$Variable == "skewed"], "Flag")
})

test_that("get_descriptive_stats() returns an NA row (not an error) for a variable with fewer than 2 non-missing values", {
  df  <- data.frame(v = c(NA, NA, 5))
  out <- get_descriptive_stats(df, "v")
  expect_equal(out$N, 1)
  expect_true(is.na(out$Mean))
  expect_equal(out$Skew_flag, "—")
})

test_that("get_descriptive_stats() silently drops requested variables that don't exist in df", {
  df  <- data.frame(v = 1:10)
  out <- get_descriptive_stats(df, c("v", "ghost"))
  expect_equal(out$Variable, "v")
})

test_that("get_descriptive_stats() returns an empty data frame when none of the requested variables exist", {
  df  <- data.frame(v = 1:10)
  out <- get_descriptive_stats(df, "ghost")
  expect_equal(nrow(out), 0)
})

test_that("get_correlations() p-values match a direct cor.test() computation for the same pair", {
  set.seed(1)
  n <- 60
  x <- rnorm(n); y <- 0.4 * x + rnorm(n, sd = 0.9)
  df  <- data.frame(x = x, y = y)
  out <- get_correlations(df, c("x", "y"))
  ref <- cor.test(x, y)
  expect_equal(out$r["x", "y"], unname(ref$estimate), tolerance = 1e-8)
  expect_equal(out$p["x", "y"], ref$p.value, tolerance = 1e-6)
})

test_that("get_correlations() respects the method argument (spearman)", {
  set.seed(1)
  df <- data.frame(x = rnorm(50), y = rnorm(50))
  out <- get_correlations(df, c("x", "y"), method = "spearman")
  expect_equal(out$method, "spearman")
  expect_equal(out$r["x", "y"], cor(df$x, df$y, method = "spearman"), tolerance = 1e-8)
})

test_that("get_correlations() returns NULL matrices when fewer than two requested variables exist in df", {
  df  <- data.frame(x = 1:10)
  out <- get_correlations(df, c("x", "ghost"))
  expect_null(out$r)
  expect_null(out$p)
})
