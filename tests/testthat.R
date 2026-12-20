# Run the full test suite from the PROJECT ROOT:
#
#   Rscript tests/testthat.R                 everything
#   Rscript tests/testthat.R guidance cfa    only files whose name contains one of these
#   Rscript tests/testthat.R --fast          everything except the browser tests (test-e2e-*)
#
# Test files are independent, so several R processes (half the cores, at most 8;
# SEMPATHY_TEST_WORKERS overrides) each take the next file when they are free. They dev-load
# the package with pkgload::load_all(), so internal functions are visible without `:::`.
# Results go to tests/last_test_run.log, and the exit code is 1 if anything failed.

for (pkg in c("testthat", "pkgload", "callr")) if (!requireNamespace(pkg, quietly = TRUE))
  stop(sprintf("Package '%s' is required to run tests. Install it with: install.packages(\"%s\")", pkg, pkg))
if (!file.exists("DESCRIPTION")) stop("Run this from the project root (the folder containing DESCRIPTION).")

files <- list.files("tests/testthat", "^test-.*\\.R$")
wanted <- commandArgs(trailingOnly = TRUE)
if ("--fast" %in% wanted) { files <- files[!grepl("^test-e2e", files)]; wanted <- setdiff(wanted, "--fast") }
if (length(wanted)) files <- files[Reduce(`|`, lapply(wanted, grepl, x = files, fixed = TRUE))]
if (!length(files)) stop("No test file matches: ", paste(wanted, collapse = ", "))

cores <- parallel::detectCores()
workers <- suppressWarnings(as.integer(Sys.getenv("SEMPATHY_TEST_WORKERS")))
if (is.na(workers)) workers <- max(1L, min(8L, if (is.na(cores)) 1L else cores %/% 2L))
workers <- min(workers, length(files))

# Never touches the real project store.
prepare_worker <- function() {
  Sys.setenv(R_USER_DATA_DIR = tempfile("sempathy-test-store-"), NOT_CRAN = "true", OMP_THREAD_LIMIT = "1")
  suppressWarnings(suppressMessages(pkgload::load_all(".", quiet = TRUE)))
  invisible()
}
run_file <- function(file) {
  started <- Sys.time()
  results <- testthat::test_file(file.path("tests/testthat", file), reporter = "silent", stop_on_failure = FALSE,
                                 package = "SEMpathy", load_package = "none")
  rows <- lapply(results, function(test) {
    kind <- vapply(test$results, function(r) class(r)[1], "")
    bad <- test$results[kind %in% c("expectation_failure", "expectation_error")]
    skip <- test$results[kind == "expectation_skip"]
    data.frame(file = file, test = test$test, checks = sum(kind %in% c("expectation_success", "expectation_failure")),
               failed = length(bad), skipped = length(skip), warnings = sum(kind == "expectation_warning"),
               message = paste(vapply(c(bad, skip), conditionMessage, ""), collapse = "\n"))
  })
  if (!length(rows)) stop("the file contains no tests")
  cbind(do.call(rbind, rows), seconds = as.numeric(difftime(Sys.time(), started, units = "secs")))
}

started <- Sys.time()
# Biggest first, so that a long file is not left for the end.
queue <- files[order(-file.size(file.path("tests/testthat", files)))]
sessions <- lapply(seq_len(workers), function(i) { s <- callr::r_session$new(); s$call(prepare_worker); s })
current <- rep(NA_character_, workers)
results <- list()
failed_file <- function(file, why) data.frame(file = file, test = "(file did not finish)", checks = 0L, failed = 1L,
                                              skipped = 0L, warnings = 0L, message = why, seconds = 0)
while (any(!vapply(sessions, is.null, NA))) {
  for (i in seq_along(sessions)) {
    s <- sessions[[i]]
    if (is.null(s)) next
    if (identical(unname(s$poll_process(50)), "timeout")) next
    message <- s$read()
    if (is.null(message)) next
    if (message$code != 200) {   # the process itself died
      stopped <- current[i]
      results[[length(results) + 1]] <- failed_file(if (is.na(stopped)) "(setup)" else stopped, "The R process stopped unexpectedly.")
      sessions[i] <- list(NULL); next
    }
    if (!is.na(current[i])) results[[length(results) + 1]] <-
      if (is.null(message$error)) message$result else failed_file(current[i], conditionMessage(message$error))
    else if (!is.null(message$error)) { results[[length(results) + 1]] <- failed_file("(setup)", conditionMessage(message$error)); s$close(); sessions[i] <- list(NULL); next }
    if (length(queue)) { current[i] <- queue[1]; queue <- queue[-1]; s$call(run_file, list(file = current[i])) }
    else { s$close(); sessions[i] <- list(NULL) }
  }
}
if (length(queue)) results <- c(results, lapply(queue, failed_file, why = "Not run: every test process had stopped."))
results <- do.call(rbind, results)

log <- character(0)
say <- function(...) { line <- sprintf(...); log <<- c(log, line); cat(line, "\n", sep = "") }
say("Tests run %s with %s", format(started, "%Y-%m-%d %H:%M"), R.version.string)
for (file in sort(unique(results$file))) {
  x <- results[results$file == file, ]
  say("  %-34s %3d tests  %4d checks  %5.1fs%s", file, nrow(x), sum(x$checks), max(x$seconds),
      paste0("", if (sum(x$failed)) sprintf("  %d FAILED", sum(x$failed)), if (sum(x$skipped)) sprintf("  %d skipped", sum(x$skipped))))
}
for (i in which(results$failed > 0)) say("\nFAILED  %s: %s\n%s", results$file[i], results$test[i], results$message[i])
for (i in which(results$skipped > 0)) say("SKIPPED %s: %s (%s)", results$file[i], results$test[i], results$message[i])
ok <- !any(results$failed > 0)
say("\n%s  %d files, %d tests, %d checks, %d failed, %d skipped, %d warnings, %.0fs on %d processes",
    if (ok) "ALL TESTS PASSED" else "TESTS FAILED", length(unique(results$file)), nrow(results), sum(results$checks),
    sum(results$failed), sum(results$skipped), sum(results$warnings),
    as.numeric(difftime(Sys.time(), started, units = "secs")), workers)
writeLines(log, "tests/last_test_run.log", useBytes = TRUE)
if (!ok) quit(status = 1, save = "no")
