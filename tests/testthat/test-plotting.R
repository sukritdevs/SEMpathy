# Coverage gap closed: plot_johnson_neyman(), plot_simple_slopes(), and
# draw_sem_diagram() — previously untested. These are graphics-producing
# functions, so tests check the returned object's class/data content and that
# nothing errors, rather than pixel output. Real device calls are wrapped in a
# throwaway tempfile PNG device so nothing pops up or leaks into the test run.

with_png_device <- function(expr) {
  path <- tempfile(fileext = ".png")
  grDevices::png(path, width = 400, height = 300)
  on.exit(grDevices::dev.off(), add = TRUE)
  force(expr)
}

make_moderation_fit_and_results <- function() {
  set.seed(1)
  n <- 400
  x <- rnorm(n); z <- rnorm(n)
  y <- 0.4 * x + 0.3 * z + 0.5 * x * z + rnorm(n, sd = 0.7)
  df <- data.frame(x = x, z = z, y = y, check.names = FALSE); df[["x:z"]] <- x * z
  fit    <- lavaan::sem("y ~ x + z + x:z", data = df)
  slopes <- run_simple_slopes(fit, x_var = "x", z_var = "z", y_var = "y")
  list(slopes = slopes, jn = run_johnson_neyman(slopes))
}

test_that("plot_johnson_neyman() returns a ggplot with the expected axis labels for a real fitted interaction", {
  fx <- make_moderation_fit_and_results()
  p  <- plot_johnson_neyman(fx$jn, z_var = "z", x_var = "x", y_var = "y")
  expect_s3_class(p, "ggplot")
  expect_match(p$labels$title, "Johnson-Neyman")
  expect_match(p$labels$x, "^z")
})

test_that("plot_johnson_neyman()'s subtitle reports 'no J-N points' text when the slope has no significance boundary", {
  fx <- make_moderation_fit_and_results()
  jn_flat <- fx$jn
  jn_flat$jn_points <- NULL
  p <- plot_johnson_neyman(jn_flat, z_var = "z", x_var = "x", y_var = "y")
  expect_match(p$labels$subtitle, "No J-N points found")
})

test_that("plot_johnson_neyman() falls back to a base-graphics plot (no error) when jn_result carries an error", {
  expect_no_error(with_png_device(plot_johnson_neyman(list(error = "no SEs available"), "z", "x", "y")))
})

test_that("plot_simple_slopes() returns a ggplot with 2 slope lines (low/high) by default, or 3 when show_mean=TRUE", {
  fx <- make_moderation_fit_and_results()
  p_default <- plot_simple_slopes(fx$slopes, "x", "z", "y")
  expect_s3_class(p_default, "ggplot")
  expect_equal(nlevels(p_default$data$Level), 2)

  p_mean <- plot_simple_slopes(fx$slopes, "x", "z", "y", show_mean = TRUE)
  expect_equal(nlevels(p_mean$data$Level), 3)
})

test_that("plot_simple_slopes() only attaches CI ribbon data when show_ci=TRUE and SEs are available", {
  fx <- make_moderation_fit_and_results()
  p_no_ci <- plot_simple_slopes(fx$slopes, "x", "z", "y", show_ci = FALSE)
  expect_true(all(is.na(p_no_ci$data$Y_lo)))

  p_ci <- plot_simple_slopes(fx$slopes, "x", "z", "y", show_ci = TRUE)
  expect_false(all(is.na(p_ci$data$Y_lo)))
})

test_that("draw_sem_diagram() runs without error on a real CFA fit and respects custom variable labels", {
  set.seed(1)
  n <- 300
  f1 <- rnorm(n)
  df <- data.frame(
    x1 = 0.8 * f1 + rnorm(n, sd = 0.6),
    x2 = 0.75 * f1 + rnorm(n, sd = 0.66),
    x3 = 0.7 * f1 + rnorm(n, sd = 0.71)
  )
  fit <- lavaan::cfa(build_model_string(list(F1 = c("x1", "x2", "x3"))), data = df)
  expect_no_error(with_png_device(draw_sem_diagram(fit)))
  expect_no_error(with_png_device(draw_sem_diagram(fit, variable_labels = c(x1 = "Item One"))))
})
