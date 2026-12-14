
test_that("get_orthogonal_pairs() ignores factors not present in factor_names", {
  pairs <- get_orthogonal_pairs(
    factor_names = c("F1", "F2"),
    factor_corr_settings = list(F1 = "orthogonal", Ghost = "orthogonal")
  )
  expect_true(all(grepl("^(F1|F2)__(F1|F2)$", pairs)))
})

test_that("apa_p() formats p-values in APA style (no leading zero, '< .001' floor)", {
  expect_equal(apa_p(0.5), ".500")
  expect_equal(apa_p(0.05), ".050")
  expect_equal(apa_p(0.0005), "< .001")
  expect_equal(apa_p(NA), "\u2014")
})

test_that("apa_format_table() rounds numeric columns to 3 decimals and APA-formats p-value-named columns", {
  df <- data.frame(Estimate = 1.23456789, p = 0.0234, label = "x", stringsAsFactors = FALSE)
  out <- apa_format_table(df)
  expect_equal(out$Estimate, 1.235)
  expect_equal(out$p, ".023")
  expect_equal(out$label, "x")  # non-numeric columns untouched
})

test_that("apa_format_table() passes through non-data-frame input unchanged", {
  expect_equal(apa_format_table("not a data frame"), "not a data frame")
})

test_that("evaluate_fit() treats NA fit indices as failing that criterion, not as passing", {
  expect_equal(evaluate_fit(list(cfi = NA_real_, rmsea = NA_real_, srmr = NA_real_)), "POOR")
})

test_that("inject_interaction() adds missing main-effect predictors (x_var/z_var) before the interaction term", {
  model <- "Y ~ M"  # neither X nor W present yet
  out <- inject_interaction(model, outcome = "Y", x_var = "X", z_var = "W")
  expect_match(out, "Y ~ M \\+ X \\+ W \\+ X:W")
})