# Ported from the repo-root test_recent_fixes.R (PART 4). Guards a real
# historical migration: get_model_implied_reliability() used to call the
# deprecated semTools::reliability(); it now computes the same four-column
# output (alpha, omega hierarchical, omega total, AVE) from
# semTools::compRelSEM() + semTools::AVE(), with auto-detected bifactor
# general-factor handling so omega-hierarchical stays correct for a general
# factor that loads on every item.

test_that("[regression] R/helpers.R has no remaining LIVE calls to the deprecated semTools::reliability()", {
  # A couple of comment lines legitimately mention the old function name
  # (documenting the migration, and inside the generated replication
  # script's own explanatory comment) — those are fine. Only flag a match
  # that isn't preceded by a '#' on the same line (i.e. not commented out).
  helpers_src <- readLines(file.path(project_root(), "R", "helpers.R"), warn = FALSE)
  hits <- grep("semTools::reliability\\s*\\(", helpers_src, value = TRUE)
  live_calls <- hits[!grepl("#.*semTools::reliability\\s*\\(", hits)]
  expect_length(live_calls, 0)
})

test_that("get_model_implied_reliability() returns the expected 4-column table for a simple 1-factor model", {
  df_cont <- simulate_two_group_data(400, ordinal = FALSE)
  model_1f <- build_model_string(list(F1 = c("x1", "x2", "x3")))
  fit <- lavaan::cfa(model_1f, data = df_cont)

  mrel <- get_model_implied_reliability(fit)
  expect_true(is.data.frame(mrel))
  expect_equal(nrow(mrel), 1)
  expect_true(all(c("Factor", "α (Cronbach)", "ω_h (hierarchical)", "ω_t (total)", "AVE") %in% names(mrel)))
  expect_false(is.na(mrel[["α (Cronbach)"]][1]))
})

test_that("[regression] get_model_implied_reliability() auto-detects a bifactor general factor and reports omega_h < omega_t", {
  # General factor loads on every item; S1/S2 are orthogonal specific factors.
  # omega-hierarchical for General should be LOWER than omega-total for
  # General, since omega_h excludes the specific factors' contribution — the
  # auto-detection property this fix depends on.
  set.seed(2026)
  bi_df <- simulate_two_group_data(400, ordinal = FALSE)
  bi_df <- bi_df[bi_df$group == "A", c("x1", "x2", "x3")]
  bi_df$x4 <- 0.7 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.7)
  bi_df$x5 <- 0.65 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.75)
  bi_df$x6 <- 0.6 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.8)

  bi_model <- paste(
    "General =~ x1 + x2 + x3 + x4 + x5 + x6",
    "S1 =~ x1 + x2 + x3",
    "S2 =~ x4 + x5 + x6",
    "General ~~ 0*S1", "General ~~ 0*S2", "S1 ~~ 0*S2",
    sep = "\n"
  )
  bi_fit <- lavaan::cfa(bi_model, data = bi_df, std.lv = TRUE, orthogonal = TRUE)

  mrel_bi <- get_model_implied_reliability(bi_fit)
  expect_true("General" %in% mrel_bi$Factor)

  gen_row <- mrel_bi[mrel_bi$Factor == "General", ]
  omega_h <- gen_row[["ω_h (hierarchical)"]]
  omega_t <- gen_row[["ω_t (total)"]]
  expect_false(is.na(omega_h))
  expect_false(is.na(omega_t))
  expect_lt(omega_h, omega_t)
})

test_that("get_model_implied_reliability() handles a multi-factor correlated model (no general factor) without erroring", {
  df <- simulate_two_group_data(300, ordinal = FALSE)
  df <- df[df$group == "A", c("x1", "x2", "x3")]
  df$y1 <- rnorm(nrow(df)); df$y2 <- 0.6 * df$y1 + rnorm(nrow(df), sd = 0.8); df$y3 <- 0.65 * df$y1 + rnorm(nrow(df), sd = 0.75)
  model <- "F1 =~ x1 + x2 + x3\nF2 =~ y1 + y2 + y3"
  fit <- lavaan::cfa(model, data = df)

  mrel <- get_model_implied_reliability(fit)
  expect_equal(nrow(mrel), 2)
  expect_setequal(mrel$Factor, c("F1", "F2"))
})
