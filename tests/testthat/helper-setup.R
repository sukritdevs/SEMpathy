# Auto-sourced by testthat::test_dir()/test_file() before any test-*.R file
# runs (testthat convention: every helper*.R in tests/testthat/ loads first).
#
# SEMpathy is loaded via pkgload::load_all() (see tests/testthat.R) before
# this test suite runs, so every internal function (helpers.R's ~70 pure
# SEM/psychometric functions, helpers_project_store.R's project I/O
# functions) is already visible to every test file with no `:::` and no
# manual source()-ing of config.R/R/helpers.R the way the old
# test_recent_fixes.R script did it.

# Available to every test file: the package source root.
project_root <- function() {
  dir <- getwd()
  for (i in 1:10) {
    if (file.exists(file.path(dir, "DESCRIPTION"))) return(dir)
    parent <- dirname(dir)
    if (parent == dir) break
    dir <- parent
  }
  stop(
    "Could not find the project root (a folder containing DESCRIPTION) by ",
    "searching upward from getwd() = '", getwd(), "'. Run tests via ",
    "`Rscript tests/testthat.R` from the project root."
  )
}

# Shared fixture: two-group data for a single 3-item factor, continuous or
# ordinal, used by test-invariance.R, test-apa-report.R, and
# test-reliability.R. Kept here (not inside one test file) so every test
# file can rely on it regardless of file execution order.
simulate_two_group_data <- function(n_per_group = 400, ordinal = FALSE, seed = 2026) {
  set.seed(seed)
  make_group <- function(loading_shift = 0) {
    f1 <- rnorm(n_per_group)
    loadings <- c(0.8, 0.7, 0.75) + loading_shift
    items <- sapply(loadings, function(l) l * f1 + rnorm(n_per_group, sd = sqrt(1 - l^2)))
    colnames(items) <- paste0("x", 1:3)
    as.data.frame(items)
  }
  g1 <- make_group(0); g2 <- make_group(0)
  g1$group <- "A"; g2$group <- "B"
  df <- rbind(g1, g2)
  if (ordinal) {
    for (v in c("x1", "x2", "x3")) {
      df[[v]] <- as.ordered(cut(df[[v]], breaks = c(-Inf, -1, 0, 1, Inf), labels = FALSE))
    }
  }
  df
}
