# Coverage gap closed: extract_modsem_params(), run_simple_slopes(),
# run_difference_test(), and run_johnson_neyman() — the moderation follow-up
# math (simple slopes, difference test, Johnson-Neyman region of
# significance), all previously untested. Uses a plain lavaan::sem() fit
# with a manually product-indicator-coded interaction term (rather than a
# real modsem::modsem() fit, which is slow to fit) — extract_modsem_params()'s
# first fallback tier (lavaan::parameterEstimates()) handles a plain lavaan
# object directly, so this exercises the exact same downstream math a real
# product-indicator (dblcent/UCA/RCA) moderation fit would produce.

make_moderation_fit <- function() {
  # The interaction column must be literally named "x:z" (paste0(x_var, ":",
  # z_var) — the exact convention run_simple_slopes()/extract_modsem_params()
  # look for), not an arbitrary name like "xz". lavaan treats "x:z" as a
  # plain literal identifier matching a data column of that name (confirmed
  # empirically) rather than parsing ":" as an operator.
  set.seed(1)
  n <- 400
  x <- rnorm(n); z <- rnorm(n)
  y <- 0.4 * x + 0.3 * z + 0.5 * x * z + rnorm(n, sd = 0.7)
  df <- data.frame(x = x, z = z, y = y, check.names = FALSE)
  df[["x:z"]] <- x * z
  lavaan::sem("y ~ x + z + x:z", data = df)
}

test_that("extract_modsem_params() tier 1 (plain lavaan::parameterEstimates) succeeds for a plain lavaan fit", {
  fit <- make_moderation_fit()
  out <- extract_modsem_params(fit)
  expect_true(is.data.frame(out))
  expect_true(all(c("lhs", "op", "rhs", "est") %in% names(out)))
  expect_true(any(out$lhs == "y" & out$op == "~" & out$rhs == "x:z"))
})

test_that("extract_modsem_params() tier 4 (coef() name-parsing fallback) reconstructs lhs/op/rhs from '~'-named coefficients", {
  # Simulate an object where parameterEstimates()/lavaan slots aren't
  # available, but coef() returns named "y~x"-style coefficients — the last
  # fallback tier this function relies on for unusual modsem result shapes.
  # An S3 method (not testthat mocking) is used deliberately: extract_modsem_params()
  # calls coef(fit_obj) UNQUALIFIED, and testthat's local_mocked_bindings() can only
  # reach a call site written pkg::fn(...) in a package that blanket-@imports its
  # dependencies (see R/globals.R's own comment) — normal S3 dispatch sidesteps
  # that entirely and is the more realistic simulation of "an object class coef()
  # doesn't know how to handle via its usual methods" besides.
  fake_fit <- structure(list(), class = "fake_modsem_fit")
  coef.fake_modsem_fit <- function(object, ...) c("y~x" = 0.4, "y~xz" = 0.5)
  registered <- registerS3method("coef", "fake_modsem_fit", coef.fake_modsem_fit, envir = environment())
  on.exit(try(rm(coef.fake_modsem_fit), silent = TRUE), add = TRUE)

  out <- extract_modsem_params(fake_fit)
  expect_true(is.data.frame(out))
  expect_true(any(out$lhs == "y" & out$rhs == "x"))
  expect_true(any(out$lhs == "y" & out$rhs == "xz"))
})

test_that("run_simple_slopes() computes slopes at -1SD/mean/+1SD of the moderator from b_x and b_xz", {
  fit <- make_moderation_fit()
  out <- run_simple_slopes(fit, x_var = "x", z_var = "z", y_var = "y")
  expect_null(out$error)
  # slope_mean = b_x; slope_low/high = b_x -/+ b_xz — internally consistent
  # regardless of the exact fitted values.
  expect_equal(out$slope_low,  out$b_x - out$b_xz)
  expect_equal(out$slope_high, out$b_x + out$b_xz)
  expect_equal(out$slope_mean, out$b_x)
  # The true simulated interaction (0.5) should be recovered reasonably well.
  expect_equal(out$b_xz, 0.5, tolerance = 0.15)
})

test_that("run_simple_slopes() returns an informative error when the requested paths don't exist in the fit", {
  fit <- make_moderation_fit()
  out <- run_simple_slopes(fit, x_var = "nonexistent", z_var = "z", y_var = "y")
  expect_false(is.null(out$error))
  expect_match(out$error, "Could not locate")
})

test_that("run_difference_test() delta always equals slope_high - slope_low (= 2*b_xz) by construction", {
  fit <- make_moderation_fit()
  slopes <- run_simple_slopes(fit, x_var = "x", z_var = "z", y_var = "y")
  out <- run_difference_test(slopes)
  expect_equal(out$delta, slopes$slope_high - slopes$slope_low)
  expect_equal(out$delta, 2 * slopes$b_xz, tolerance = 1e-8)
})

test_that("run_difference_test() produces a valid two-sided p-value when standard errors are available", {
  fit <- make_moderation_fit()
  slopes <- run_simple_slopes(fit, x_var = "x", z_var = "z", y_var = "y")
  out <- run_difference_test(slopes)
  expect_false(is.na(out$p_delta))
  expect_true(out$p_delta >= 0 && out$p_delta <= 1)
  # A real, fairly strong simulated interaction (0.5) should be detectable at n=400.
  expect_lt(out$p_delta, 0.05)
})

test_that("run_johnson_neyman() requires standard errors and gives a clear error when they're unavailable", {
  slopes_no_se <- list(se_high = NA_real_, se_low = NA_real_, se_mean = NA_real_)
  out <- run_johnson_neyman(slopes_no_se)
  expect_false(is.null(out$error))
  expect_match(out$error, "standard errors")
})

test_that("run_johnson_neyman() finds region-of-significance boundaries for a real fitted interaction", {
  fit <- make_moderation_fit()
  slopes <- run_simple_slopes(fit, x_var = "x", z_var = "z", y_var = "y")
  out <- run_johnson_neyman(slopes)
  expect_null(out$error)
  expect_true(is.numeric(out$z_crit))
  # With a real, detectable interaction, J-N should find at least one boundary
  # (not NULL) rather than "always/never significant everywhere".
  expect_false(is.null(out$jn_points))
})

test_that("summarise_modsem() strips EM-iteration noise lines from a captured summary", {
  # summarise_modsem() calls summary(fit_obj, ...) unqualified; a real S3
  # method for a throwaway class is the natural way to control what it
  # captures (see the extract_modsem_params test above for why this is
  # preferred over testthat mocking here).
  fake_fit <- structure(list(), class = "fake_summary_obj")
  summary.fake_summary_obj <- function(object, ...) {
    writeLines(c(
      "Some real output line",
      "Eval=12 ΔLL=0.001 relΔLL=0.0001",
      "  iter 3",
      "",
      "",
      "Another real line"
    ))
    invisible(NULL)
  }
  registerS3method("summary", "fake_summary_obj", summary.fake_summary_obj, envir = environment())
  on.exit(try(rm(summary.fake_summary_obj), silent = TRUE), add = TRUE)

  out <- summarise_modsem(fake_fit, method = "dblcent")
  expect_false(grepl("Eval=", out))
  expect_false(grepl("iter 3", out))
  expect_match(out, "Some real output line")
  expect_match(out, "Another real line")
})
