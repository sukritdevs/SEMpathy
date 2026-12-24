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

# ── generate_cfa_output_dir() ──────────────────────────────────────────────────

test_that("generate_cfa_output_dir() writes the core CFA export files with sane content", {
  fit <- make_export_cfa_fit()
  dir <- generate_cfa_output_dir(fit, list(F1 = c("x1", "x2", "x3")), character(0))

  expect_true(file.exists(file.path(dir, "cfa_fit_indices.csv")))
  expect_true(file.exists(file.path(dir, "cfa_parameter_estimates.csv")))
  expect_true(file.exists(file.path(dir, "cfa_loadings.csv")))
  expect_true(file.exists(file.path(dir, "cfa_lavaan_summary.txt")))
  expect_true(file.exists(file.path(dir, "cfa_path_diagram.png")))
  expect_false(file.exists(file.path(dir, "modification_history.txt")))

  fi <- read.csv(file.path(dir, "cfa_fit_indices.csv"))
  expect_true(is.numeric(fi$CFI))
  expect_equal(fi$Estimator, "WLSMV")  # the function's own default, since not overridden here

  loadings <- read.csv(file.path(dir, "cfa_loadings.csv"))
  expect_equal(nrow(loadings), 3)
})

test_that("generate_cfa_output_dir() writes modification_history.txt only when cfa_extra is non-empty", {
  fit <- make_export_cfa_fit()
  dir <- generate_cfa_output_dir(fit, list(F1 = c("x1", "x2", "x3")), c("x1 ~~ x2"))
  hist_path <- file.path(dir, "modification_history.txt")
  expect_true(file.exists(hist_path))
  expect_true(any(grepl("x1 ~~ x2", readLines(hist_path))))
})

test_that("generate_cfa_output_dir() respects the estimator/missing_method arguments passed to it", {
  fit <- make_export_cfa_fit()
  dir <- generate_cfa_output_dir(fit, list(F1 = c("x1", "x2", "x3")), character(0),
                                  estimator = "MLR", missing_method = "fiml")
  fi <- read.csv(file.path(dir, "cfa_fit_indices.csv"))
  expect_equal(fi$Estimator, "MLR")
  expect_equal(fi$Missing, "fiml")
})

# ── generate_output_dir() ──────────────────────────────────────────────────────

test_that("generate_output_dir() writes only the always-present core files when every optional result is NULL", {
  sem_result <- make_export_sem_fit()
  dir <- generate_output_dir(sem_result, character(0))

  always_present <- c("01_sem_fit_indices.csv", "02_sem_parameter_estimates.csv", "03_lavaan_syntax.txt",
                       "04_lavaan_summary.txt", "06_path_diagram.png", "README.txt")
  for (f in always_present) expect_true(file.exists(file.path(dir, f)), info = f)

  never_present <- c("05_modification_history.txt", "07_moderation_results.txt", "09_multipath_moderation.csv",
                      "10_simple_slopes.csv", "11_johnson_neyman.txt", "12_mediation_indirect_effects.csv",
                      "14_invariance_fit_table.csv")
  for (f in never_present) expect_false(file.exists(file.path(dir, f)), info = f)
})

test_that("generate_output_dir() writes 05_modification_history.txt only when cfa_extra is non-empty", {
  sem_result <- make_export_sem_fit()
  dir <- generate_output_dir(sem_result, c("y1 ~~ y2"))
  expect_true(file.exists(file.path(dir, "05_modification_history.txt")))
})

test_that("generate_output_dir() writes moderation files (07/08) only for a successful modsem_result", {
  sem_result <- make_export_sem_fit()

  dir_ok <- generate_output_dir(sem_result, character(0),
                                 modsem_result = list(fit = sem_result$fit, method = "dblcent", model_string = "Y ~ X + Z + X:Z"))
  expect_true(file.exists(file.path(dir_ok, "07_moderation_results.txt")))
  expect_true(file.exists(file.path(dir_ok, "08_modsem_syntax.txt")))

  dir_err <- generate_output_dir(sem_result, character(0), modsem_result = list(error = "failed to converge"))
  expect_false(file.exists(file.path(dir_err, "07_moderation_results.txt")))
})

test_that("generate_output_dir() writes the multipath moderation table (09) when supplied as a data frame", {
  sem_result <- make_export_sem_fit()
  dir <- generate_output_dir(sem_result, character(0),
                              multipath_result = data.frame(Path = c("A->B", "C->D"), Estimate = c(0.2, 0.3)))
  out <- read.csv(file.path(dir, "09_multipath_moderation.csv"))
  expect_equal(nrow(out), 2)
})

test_that("generate_output_dir() writes simple-slopes (10/10b) and Johnson-Neyman (11/11b) files from real fitted results", {
  set.seed(1)
  n <- 400
  x <- rnorm(n); z <- rnorm(n)
  y <- 0.4 * x + 0.3 * z + 0.5 * x * z + rnorm(n, sd = 0.7)
  df <- data.frame(x = x, z = z, y = y, check.names = FALSE); df[["x:z"]] <- x * z
  mod_fit <- lavaan::sem("y ~ x + z + x:z", data = df)
  slopes  <- run_simple_slopes(mod_fit, x_var = "x", z_var = "z", y_var = "y")
  jn      <- run_johnson_neyman(slopes)

  sem_result <- make_export_sem_fit()
  dir <- generate_output_dir(sem_result, character(0), slopes_result = slopes, jn_result = jn)

  expect_true(file.exists(file.path(dir, "10_simple_slopes.csv")))
  expect_true(file.exists(file.path(dir, "10b_simple_slopes_plot.png")))
  expect_true(file.exists(file.path(dir, "11_johnson_neyman.txt")))
  expect_true(file.exists(file.path(dir, "11b_johnson_neyman_plot.png")))

  sl <- read.csv(file.path(dir, "10_simple_slopes.csv"))
  expect_equal(sl$Level, c("Low (−1 SD)", "Mean (0 SD)", "High (+1 SD)"))
})

test_that("generate_output_dir() writes mediation files (12/13) when med_result$table is present", {
  sem_result <- make_export_sem_fit()
  med <- list(table = data.frame(Effect = "ind1", Estimate = 0.1), model_string = "m ~ a*x\ny ~ b*m")
  dir <- generate_output_dir(sem_result, character(0), med_result = med)
  expect_true(file.exists(file.path(dir, "12_mediation_indirect_effects.csv")))
  expect_true(file.exists(file.path(dir, "13_mediation_syntax.txt")))
})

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

test_that("generate_output_dir() writes invariance files (14-16) from a plain result list, and structural comparison files (17/18) when nested inside it", {
  sem_result <- make_export_sem_fit()
  inv <- list(
    fit_table = data.frame(Model = "configural", CFI = 0.98),
    diff_table = data.frame(Comparison = "configural vs metric", dCFI = -0.001),
    conclusion = "Metric invariance is supported.",
    structural_comparison = list(
      lrt = data.frame(Df = c(1, 2), Chisq = c(2.1, 5.3)),
      params = data.frame(lhs = "F2", op = "~", rhs = "F1", est = 0.4)
    )
  )
  dir <- generate_output_dir(sem_result, character(0), invariance_result = inv)
  expect_true(file.exists(file.path(dir, "14_invariance_fit_table.csv")))
  expect_true(file.exists(file.path(dir, "15_invariance_difference_tests.csv")))
  expect_true(file.exists(file.path(dir, "16_invariance_interpretation.txt")))
  expect_true(file.exists(file.path(dir, "17_structural_group_comparison_lrt.csv")))
  expect_true(file.exists(file.path(dir, "18_structural_group_params.csv")))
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

test_that("generate_dimensionality_output_dir() always writes the fit-comparison table and README, and skips optional files when absent", {
  dim_compare <- list(fit_table = data.frame(Model = "Unidimensional", CFI = 0.9))
  dir <- generate_dimensionality_output_dir(dim_compare)

  expect_true(file.exists(file.path(dir, "01_fit_comparison.csv")))
  expect_true(file.exists(file.path(dir, "README.txt")))
  expect_false(file.exists(file.path(dir, "02_nested_chisq_tests.csv")))
  expect_false(file.exists(file.path(dir, "03_ecv_bifactor_indices.csv")))
  expect_false(file.exists(file.path(dir, "04_puc.txt")))
})

test_that("generate_dimensionality_output_dir() prepends an OVERALL row to the ECV table and writes all optional sections when present", {
  ecv_result <- list(overall = 0.65, by_subscale = data.frame(Factor = c("F1", "F2"), ECV = c(0.7, 0.6),
                                                               General_Var = c(1, 1), Specific_Var = c(0.4, 0.6)))
  dim_compare <- list(
    fit_table = data.frame(Model = c("Unidimensional", "Correlated"), CFI = c(0.8, 0.98)),
    lrt_table = data.frame(Comparison = "Unidimensional vs. Correlated (oblique)", p = "< .001"),
    ecv_result = ecv_result,
    puc = 0.75,
    omega_tbl = data.frame(Factor = "General", Omega = 0.85)
  )
  dir <- generate_dimensionality_output_dir(dim_compare)

  expect_true(file.exists(file.path(dir, "02_nested_chisq_tests.csv")))
  expect_true(file.exists(file.path(dir, "04_puc.txt")))
  expect_true(file.exists(file.path(dir, "05_omega_reliability.csv")))

  ecv_out <- read.csv(file.path(dir, "03_ecv_bifactor_indices.csv"))
  expect_equal(ecv_out$Factor[1], "OVERALL")
  expect_equal(ecv_out$ECV[1], 0.65)
  expect_setequal(ecv_out$Factor[-1], c("F1", "F2"))
})

test_that("generate_dimensionality_output_dir() writes per-model syntax/diagram/summary files for every model in dim_compare$fits", {
  fit <- make_export_cfa_fit()
  dim_compare <- list(
    fit_table = data.frame(Model = "Unidimensional", CFI = 0.9),
    models = list(Unidimensional = "F1 =~ x1 + x2 + x3"),
    fits   = list(Unidimensional = fit)
  )
  dir <- generate_dimensionality_output_dir(dim_compare)
  expect_true(file.exists(file.path(dir, "model_syntax_Unidimensional.txt")))
  expect_true(file.exists(file.path(dir, "diagram_Unidimensional.png")))
  expect_true(file.exists(file.path(dir, "lavaan_summary_Unidimensional.txt")))
})

test_that("an ordinal CFA writes its polychoric correlations and thresholds to the bundle", {
  d <- load_example("campus")$df
  items <- names(d)[1:8]
  fit <- lavaan::cfa("A =~ SUP1 + SUP2 + SUP3 + SUP4\nB =~ EFF1 + EFF2 + EFF3 + EFF4", data = d, ordered = items)
  dir <- withr::local_tempdir()
  write_polychoric_files(fit, dir, "cfa")
  expect_true(file.exists(file.path(dir, "cfa_polychoric_correlations.csv")))
  th <- utils::read.csv(file.path(dir, "cfa_thresholds.csv"))
  expect_true(all(grepl("\\|t", th$threshold)))
})

test_that("a continuous CFA writes its sample covariances and means to the bundle (Jackson et al., 2009)", {
  fit <- lavaan::cfa("visual =~ x1 + x2 + x3", lavaan::HolzingerSwineford1939, meanstructure = TRUE)
  dir <- withr::local_tempdir()
  write_polychoric_files(fit, dir, "cfa")
  cv <- utils::read.csv(file.path(dir, "cfa_sample_covariances.csv"), row.names = 1)
  expect_equal(dim(cv), c(3L, 3L))
  expect_true(file.exists(file.path(dir, "cfa_sample_means.csv")))
  expect_false(file.exists(file.path(dir, "cfa_polychoric_correlations.csv")))
})
