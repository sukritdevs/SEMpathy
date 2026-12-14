# Coverage gap closed: generate_cfa_output_dir(), generate_output_dir(), and
# generate_dimensionality_output_dir() — the ZIP-bundle export functions,
# previously entirely untested despite being the same family of code (officer-
# adjacent file writing, gated on which optional analyses were run) that
# produced the real NAVY-color APA-report bug found earlier in this suite.
# Every file writes to tempdir() only.

make_export_cfa_fit <- function() {
  set.seed(1)
  n <- 300
  f1 <- rnorm(n)
  df <- data.frame(
    x1 = 0.8 * f1 + rnorm(n, sd = 0.6),
    x2 = 0.75 * f1 + rnorm(n, sd = 0.66),
    x3 = 0.7 * f1 + rnorm(n, sd = 0.71)
  )
  lavaan::cfa(build_model_string(list(F1 = c("x1", "x2", "x3"))), data = df)
}

make_export_sem_fit <- function() {
  set.seed(1)
  n <- 300
  f1 <- rnorm(n); f2 <- 0.5 * f1 + rnorm(n, sd = 0.85)
  df <- data.frame(
    x1 = 0.8 * f1 + rnorm(n, sd = 0.6), x2 = 0.75 * f1 + rnorm(n, sd = 0.66), x3 = 0.7 * f1 + rnorm(n, sd = 0.71),
    y1 = 0.8 * f2 + rnorm(n, sd = 0.6), y2 = 0.75 * f2 + rnorm(n, sd = 0.66), y3 = 0.7 * f2 + rnorm(n, sd = 0.71)
  )
  model <- paste(build_model_string(list(F1 = c("x1", "x2", "x3"), F2 = c("y1", "y2", "y3"))), "F2 ~ F1", sep = "\n")
  list(fit = lavaan::sem(model, data = df), model_string = model, estimator = "ML", missing_method = "listwise")
}

# ── generate_dimensionality_output_dir() ──────────────────────────────────────

test_that("[regression] two rapid exports never collide on the same tempdir, even within the same wall-clock second", {
  # All three export functions used to build their working directory from a
  # Sys.time()-formatted string at only 1-second resolution; two exports (e.g.
  # two concurrent Shiny sessions sharing one R process on a hosted deployment)
  # firing in the same second would silently share a directory and interleave/
  # overwrite each other's output files. Fixed via tempfile() instead.
  sem_result <- make_export_sem_fit()
  dirs <- replicate(5, generate_output_dir(sem_result, character(0)))
  expect_equal(length(unique(dirs)), 5)

  cfa_fit <- make_export_cfa_fit()
  cfa_dirs <- replicate(5, generate_cfa_output_dir(cfa_fit, list(F1 = c("x1", "x2", "x3")), character(0)))
  expect_equal(length(unique(cfa_dirs)), 5)

  dim_dirs <- replicate(5, generate_dimensionality_output_dir(list(fit_table = data.frame(Model = "Unidimensional", CFI = 0.9))))
  expect_equal(length(unique(dim_dirs)), 5)
})