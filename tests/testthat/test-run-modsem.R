# Coverage gap closed: run_modsem() itself with a REAL modsem::modsem() fit
# (elsewhere in the suite it's only ever mocked out). Uses method="dblcent"
# (product-indicator, no EM loop) since it's fast enough for a unit test and
# still exercises the actual do.call()/argument-building logic this function
# is responsible for.

make_modsem_df <- function() {
  set.seed(1)
  n <- 400
  X <- rnorm(n); Z <- rnorm(n)
  x1 <- X + rnorm(n, sd = 0.3); x2 <- 0.8 * X + rnorm(n, sd = 0.3)
  z1 <- Z + rnorm(n, sd = 0.3); z2 <- 0.8 * Z + rnorm(n, sd = 0.3)
  Y  <- 0.4 * X + 0.3 * Z + 0.5 * X * Z + rnorm(n, sd = 0.5)
  y1 <- Y + rnorm(n, sd = 0.3); y2 <- 0.8 * Y + rnorm(n, sd = 0.3)
  data.frame(x1 = x1, x2 = x2, z1 = z1, z2 = z2, y1 = y1, y2 = y2)
}

test_that("run_modsem() fits a real dblcent interaction model and returns a modsem object with the interaction term", {
  df    <- make_modsem_df()
  model <- "
    X =~ x1 + x2
    Z =~ z1 + z2
    Y =~ y1 + y2
    Y ~ X + Z + X:Z
  "
  result <- run_modsem(model, df, method = "dblcent")
  expect_false(is.list(result) && !is.null(result$error))

  params <- extract_modsem_params(result)
  expect_true(is.data.frame(params))
  # dblcent's product-indicator approach names the interaction predictor "XZ"
  # (no colon) in its parameter table, unlike the raw ":"-joined column name
  # used elsewhere in this app's own lavaan syntax for manual product indicators.
  int_row <- params[params$lhs == "Y" & params$op == "~" & params$rhs == "XZ", ]
  expect_equal(nrow(int_row), 1)
  expect_equal(int_row$est, 0.5, tolerance = 0.15)
})

test_that("run_modsem() returns a list(error=) instead of raising when the model syntax is invalid", {
  df     <- make_modsem_df()
  result <- run_modsem("Y ~ nonexistent_latent_variable", df, method = "dblcent")
  expect_true(is.list(result))
  expect_false(is.null(result$error))
})
