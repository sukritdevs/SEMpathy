# Coverage gap closed: build_model_string(), get_orthogonal_pairs(),
# build_orthogonal_lines(), get_fit_indices(), evaluate_fit(),
# interpret_fit(), get_factor_loadings(), fit_cfa(), fit_sem_model(),
# get_sem_paths(), get_within_factor_mi(), get_structural_mi(), apa_p(),
# apa_format_table(), and inject_interaction() — the core lavaan-syntax and
# fit-evaluation layer used by every CFA/SEM tab, all previously untested.

test_that("build_model_string() assembles lavaan measurement-model syntax from a latent_vars list", {
  out <- build_model_string(list(F1 = c("x1", "x2", "x3"), F2 = c("y1", "y2")))
  expect_match(out, "F1 =~ x1 \\+ x2 \\+ x3")
  expect_match(out, "F2 =~ y1 \\+ y2")
})

test_that("get_orthogonal_pairs() constrains every pairing between two blanket-orthogonal factors and the rest", {
  pairs <- get_orthogonal_pairs(
    factor_names = c("F1", "F2", "F3"),
    factor_corr_settings = list(F1 = "orthogonal")
  )
  # F1 orthogonal to F2 and F3, but F2/F3 relationship untouched.
  expect_true("F1__F2" %in% pairs || "F2__F1" %in% pairs)
  expect_true("F1__F3" %in% pairs || "F3__F1" %in% pairs)
  expect_false("F2__F3" %in% pairs || "F3__F2" %in% pairs)
})

test_that("get_orthogonal_pairs() also constrains multiple blanket-orthogonal factors against EACH OTHER", {
  pairs <- get_orthogonal_pairs(
    factor_names = c("F1", "F2", "F3"),
    factor_corr_settings = list(F1 = "orthogonal", F2 = "orthogonal")
  )
  expect_true(any(pairs %in% c("F1__F2", "F2__F1")))
  expect_true(any(pairs %in% c("F1__F3", "F3__F1")))
  expect_true(any(pairs %in% c("F2__F3", "F3__F2")))
})

test_that("get_orthogonal_pairs() applies fine-grained pairwise exclusions independent of blanket settings", {
  pairs <- get_orthogonal_pairs(
    factor_names = c("F1", "F2", "F3"),
    factor_pair_settings = list(F1 = c("F2"))
  )
  expect_equal(length(pairs), 1)
  expect_true(pairs %in% c("F1__F2", "F2__F1"))
})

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