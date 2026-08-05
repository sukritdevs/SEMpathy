
suppressMessages({
  library(lavaan)
})

set.seed(2026)

results <- list()   # name -> TRUE/FALSE
notes   <- list()   # name -> character vector of detail lines

record <- function(name, passed, ...) {
  results[[name]] <<- isTRUE(passed)
  notes[[name]]   <<- c(...)
}

hr <- function(title) cat("\n== ", title, " ", strrep("=", max(0, 70 - nchar(title))), "\n", sep = "")

n_test <- 150

record("2c_continuous_categorical_flag", isTRUE(inv_cont$categorical == FALSE),
       sprintf("inv_cont$categorical = %s (expected FALSE)", inv_cont$categorical))

record("2e_ordinal_categorical_flag", isTRUE(inv_ord$categorical == TRUE),
       sprintf("inv_ord$categorical = %s (expected TRUE)", inv_ord$categorical))
bi_df <- bi_df[bi_df$group == "A", c("x1","x2","x3")]
bi_df$x4 <- 0.7 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.7)
bi_df$x5 <- 0.65 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.75)
bi_df$x6 <- 0.6 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.8)

## ============================================================================
## Summary
## ============================================================================
hr("SUMMARY")
n_total <- length(results)