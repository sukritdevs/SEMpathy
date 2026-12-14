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

test_that("generate_output_dir() writes an '[Export error]' placeholder instead of crashing when a result can't be serialized", {
  sem_result <- make_export_sem_fit()
  # A bare environment is one of the few values write.csv() truly can't coerce
  # in this app: a bare *function* would seem like an equally obvious choice,
  # but plyr (pulled in transitively by one of this package's own blanket
  # @import dependencies) registers as.data.frame.function, silently turning a
  # function into a data-frame-producing closure instead of erroring - so it
  # doesn't actually exercise this error path at all. Confirmed empirically.
  med <- list(table = new.env(), model_string = "m ~ a*x")
  dir <- generate_output_dir(sem_result, character(0), med_result = med)
  out_path <- file.path(dir, "12_mediation_indirect_effects.csv")
  expect_true(file.exists(out_path))
  expect_match(readLines(out_path)[1], "\\[Export error\\]")
  # The rest of the export must still complete despite this one failure.
  expect_true(file.exists(file.path(dir, "README.txt")))
})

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