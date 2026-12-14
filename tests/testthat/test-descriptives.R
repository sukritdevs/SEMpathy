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

make_reliable_scale_df <- function(n = 300, n_items = 4, seed = 1) {
  set.seed(seed)
  f <- rnorm(n)
  items <- lapply(seq_len(n_items), function(i) 0.75 * f + rnorm(n, sd = 0.6))
  df <- as.data.frame(items)
  names(df) <- paste0("i", seq_len(n_items))
  df
}

test_that("run_reliability() computes alpha and omega with 95% CIs for a well-correlated multi-item scale", {
  df  <- make_reliable_scale_df()
  out <- run_reliability(df, list(F1 = names(df)), method = "both")
  expect_equal(nrow(out), 1)
  expect_equal(out$N_Items, 4)
  expect_equal(out$N_Complete, 300)
  expect_true(out$Alpha > 0.5 && out$Alpha <= 1)
  expect_match(out$Alpha_95_CI, "^\\[")
  expect_true(out$Omega > 0.5 && out$Omega <= 1)
  expect_match(out$Omega_95_CI, "^\\[")
})

test_that("run_reliability() marks the other coefficient 'Not requested' when method is restricted to alpha or omega", {
  df <- make_reliable_scale_df()
  out_alpha <- run_reliability(df, list(F1 = names(df)), method = "alpha")
  expect_match(out_alpha$Alpha_95_CI, "^\\[")  # alpha was actually computed under method="alpha"
  expect_true(is.na(out_alpha$Omega))
  expect_equal(out_alpha$Omega_95_CI, "Not requested")

  out_omega <- run_reliability(df, list(F1 = names(df)), method = "omega")
  expect_true(is.na(out_omega$Alpha))
  expect_equal(out_omega$Alpha_95_CI, "Not requested")
})

test_that("run_reliability() flags a factor with fewer than two numeric items instead of computing anything", {
  df  <- data.frame(i1 = rnorm(50), label = letters[1:50], stringsAsFactors = FALSE)
  out <- run_reliability(df, list(F1 = c("i1", "label", "missing_item")), method = "both")
  expect_equal(out$N_Items, 1)  # 'label' isn't numeric, 'missing_item' isn't in df
  expect_match(out$Note, "at least two numeric items")
  expect_true(is.na(out$Alpha))
})

test_that("run_reliability() requires at least three items for omega, independent of alpha", {
  df  <- make_reliable_scale_df(n_items = 2)
  out <- run_reliability(df, list(F1 = names(df)), method = "both")
  expect_false(is.na(out$Alpha))     # alpha works fine with 2 items
  expect_true(is.na(out$Omega))
  expect_match(out$Note, "Omega requires at least three numeric items")
})

test_that("run_reliability() requires at least five complete rows for omega, even with enough items", {
  df <- make_reliable_scale_df(n = 30, n_items = 3)
  df[4:30, 1] <- NA  # leaves only 3 complete rows
  out <- run_reliability(df, list(F1 = names(df)), method = "both")
  expect_lt(out$N_Complete, 5)
  expect_true(is.na(out$Omega))
  expect_match(out$Note, "Omega requires five or more complete rows")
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

test_that("get_descriptive_stats() computes Mean/SD/Median/Min/Max matching base R for a plain numeric variable", {
  df  <- data.frame(v = c(1, 2, 3, 4, 5, 100))
  out <- get_descriptive_stats(df, "v")
  expect_equal(out$Mean, round(mean(df$v), 3))
  expect_equal(out$SD, round(sd(df$v), 3))
  expect_equal(out$Median, round(median(df$v), 3))
  expect_equal(out$Min, 1)
  expect_equal(out$Max, 100)
  expect_equal(out$N, 6)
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

test_that("get_correlations() returns a symmetric correlation matrix with NA on the diagonal of the p-value matrix", {
  set.seed(1)
  n <- 100
  x <- rnorm(n); y <- 0.6 * x + rnorm(n, sd = 0.8); z <- rnorm(n)
  df <- data.frame(x = x, y = y, z = z)
  out <- get_correlations(df, c("x", "y", "z"))
  expect_equal(out$method, "pearson")
  expect_equal(out$r["x", "y"], out$r["y", "x"])
  expect_true(all(is.na(diag(out$p))))
  # A real, fairly strong correlation (r ~= .6, n=100) should be significant.
  expect_lt(out$p["x", "y"], 0.05)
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
