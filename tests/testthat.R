# Run the full test suite:
#
#   Rscript tests/testthat.R
#
# ...from the PROJECT ROOT. Dev-loads the package with pkgload::load_all()
# (not a full install) before test_dir() runs, so every internal function
# (helpers.R's ~70 pure SEM/psychometric functions, helpers_project_store.R's
# 9 project I/O functions) is visible to every test file with no `:::` and no
# manual re-sourcing of config.R/helpers.R the way test_recent_fixes.R used to
# do it.

if (!requireNamespace("testthat", quietly = TRUE)) {
  stop("Package 'testthat' is required to run tests. Install it with: install.packages(\"testthat\")")
}
if (!requireNamespace("pkgload", quietly = TRUE)) {
  stop("Package 'pkgload' is required to run tests. Install it with: install.packages(\"pkgload\")")
}

library(testthat)
pkgload::load_all(".", quiet = TRUE)

# Mirror all console output (including the pass/fail summary and any error
# messages) to tests/last_test_run.log, in addition to printing it as usual.
.log_path <- file.path("tests", "last_test_run.log")
.log_con <- file(.log_path, open = "wt")
sink(.log_con, split = TRUE)
sink(.log_con, type = "message", append = TRUE)
cat("Test run started:", format(Sys.time()), "\n")
cat("R version:", R.version.string, "\n\n")

.test_ok <- TRUE
.test_results <- tryCatch({
  test_dir("tests/testthat", reporter = "summary")
}, error = function(e) {
  .test_ok <<- FALSE
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("RESULT: TEST RUN ERRORED (did not finish — see below)\n")
  cat(strrep("=", 70), "\n", sep = "")
  print(e)
  NULL
})

if (!is.null(.test_results)) {
  .df <- tryCatch(as.data.frame(.test_results), error = function(e) NULL)
  cat("\n", strrep("=", 70), "\n", sep = "")
  if (!is.null(.df) && nrow(.df) > 0) {
    .n_files  <- length(unique(.df$file))
    .n_tests  <- nrow(.df)
    .n_failed <- if ("failed" %in% names(.df)) sum(.df$failed, na.rm = TRUE) else NA_integer_
    .n_error  <- if ("error"  %in% names(.df)) sum(as.integer(.df$error),  na.rm = TRUE) else NA_integer_
    .n_skip   <- if ("skipped" %in% names(.df)) sum(as.integer(.df$skipped), na.rm = TRUE) else NA_integer_
    .n_warn   <- if ("warning" %in% names(.df)) sum(.df$warning, na.rm = TRUE) else NA_integer_
    .n_expect <- if ("nb" %in% names(.df)) sum(.df$nb, na.rm = TRUE) else NA_integer_

    if ((!is.na(.n_failed) && .n_failed > 0) || (!is.na(.n_error) && .n_error > 0)) {
      .test_ok <- FALSE
      cat("RESULT: TESTS FAILED\n")
    } else {
      cat("RESULT: ALL TESTS PASSED\n")
    }
    cat(sprintf("  %d test file(s), %d test(s)", .n_files, .n_tests))
    if (!is.na(.n_expect)) cat(sprintf(", %d expectation(s) checked", .n_expect))
    cat("\n")
    if (!is.na(.n_failed)) cat(sprintf("  Failed:   %d\n", .n_failed))
    if (!is.na(.n_error))  cat(sprintf("  Errors:   %d\n", .n_error))
    if (!is.na(.n_skip))   cat(sprintf("  Skipped:  %d\n", .n_skip))
    if (!is.na(.n_warn) && .n_warn > 0) cat(sprintf("  Warnings: %d\n", .n_warn))
  } else {
    cat("RESULT: ALL TESTS PASSED (detailed counts unavailable this run — see the dots above for per-file detail)\n")
  }
  cat(strrep("=", 70), "\n", sep = "")
}

cat("\nTest run finished:", format(Sys.time()), "\n")
sink(type = "message")
sink()
close(.log_con)
cat("Full log written to:", normalizePath(.log_path), "\n")

if (!.test_ok) quit(status = 1, save = "no")
