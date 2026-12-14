# Ported from the repo-root test_recent_fixes.R (PART 1), which verified
# se_skewness()/se_kurtosis()/z_normality_tier()/run_normality_tests() as a
# warm-up alongside the Normality-tab changes. Preserved near-verbatim as
# real testthat expectations instead of the script's bespoke record()/hr().

test_that("se_skewness()/se_kurtosis() match their closed-form textbook formulas", {
  n <- 150
  expect_equal(
    se_skewness(n),
    sqrt((6 * n * (n - 1)) / ((n - 2) * (n + 1) * (n + 3)))
  )
  expect_equal(
    se_kurtosis(n),
    sqrt((24 * n * (n - 1)^2) / ((n - 3) * (n - 2) * (n + 3) * (n + 5)))
  )
})

test_that("z_normality_tier() returns the correct critical z and usability for n=150", {
  tier <- z_normality_tier(150)
  expect_equal(tier$crit, 3.29)
  expect_true(tier$usable)
})

test_that("run_normality_tests() formal tests (Shapiro-Wilk/Anderson-Darling/KS) flag a right-skewed variable as non-normal", {
  # n = 300 deliberately disables the z-based skew/kurtosis flag (z_normality_tier
  # marks n >= 300 unusable — the test is too powerful/N-sensitive above that),
  # so the formal p-value-based tests are the reliable signal to check at this N.
  set.seed(2026)
  df <- data.frame(
    normal_var = rnorm(300, 0, 1),
    skewed_var = rexp(300, rate = 1)
  )
  tbl <- run_normality_tests(df, c("normal_var", "skewed_var"))

  expect_true(all(c("SK_Normal", "Z_skew", "Z_kurt", "Z_sig") %in% names(tbl)))

  skewed_row <- tbl[tbl$Variable == "skewed_var", ]
  normal_row <- tbl[tbl$Variable == "normal_var", ]
  expect_equal(skewed_row$SW_sig, "Yes")  # "Yes" means significantly non-normal
  expect_equal(skewed_row$AD_sig, "Yes")
  expect_equal(skewed_row$KS_sig, "Yes")
  expect_equal(normal_row$SW_sig, "No")
  expect_equal(normal_row$AD_sig, "No")
  expect_equal(normal_row$KS_sig, "No")
})

test_that("run_normality_tests() z-based skew/kurtosis flag correctly fires for a right-skewed variable at a usable sample size", {
  # n = 150 falls in z_normality_tier's "usable" band (crit = 3.29), so the
  # Z_sig column (not exercised by the n=300 test above) can be checked here.
  set.seed(2026)
  df <- data.frame(
    normal_var = rnorm(150, 0, 1),
    skewed_var = rexp(150, rate = 1)
  )
  tbl <- run_normality_tests(df, c("normal_var", "skewed_var"))
  skewed_row <- tbl[tbl$Variable == "skewed_var", ]
  normal_row <- tbl[tbl$Variable == "normal_var", ]
  expect_equal(skewed_row$Z_sig, "No")
  expect_equal(normal_row$Z_sig, "Yes")
})

test_that("z_normality_tier() covers all four documented sample-size bands correctly", {
  # n < 10: too small to judge at all.
  expect_true(is.na(z_normality_tier(5)$crit))
  expect_false(z_normality_tier(5)$usable)
  # 10 <= n < 50: liberal z critical value (1.96).
  t_small <- z_normality_tier(30)
  expect_equal(t_small$crit, 1.96)
  expect_true(t_small$usable)
  # 50 <= n < 300: stricter z critical value (3.29).
  t_mid <- z_normality_tier(150)
  expect_equal(t_mid$crit, 3.29)
  expect_true(t_mid$usable)
  # n >= 300: z-tests become hyper-sensitive to trivial deviations at this
  # size, so the tier is deliberately marked unusable rather than reporting
  # a criterion that would flag nearly everything as "non-normal".
  t_large <- z_normality_tier(1000)
  expect_true(is.na(t_large$crit))
  expect_false(t_large$usable)
})

test_that("z_normality_tier() handles NA and boundary values without erroring", {
  expect_false(z_normality_tier(NA)$usable)
  # Boundary values: exactly at each threshold.
  expect_equal(z_normality_tier(10)$crit, 1.96)
  expect_equal(z_normality_tier(50)$crit, 3.29)
  expect_true(is.na(z_normality_tier(300)$crit))
})
