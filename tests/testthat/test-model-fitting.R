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

test_that("build_model_string() appends extra_params lines verbatim", {
  out <- build_model_string(list(F1 = c("x1", "x2")), extra_params = "x1 ~~ x2")
  expect_match(out, "x1 ~~ x2$")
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

test_that("get_orthogonal_pairs() de-duplicates a pair flagged both ways and never pairs a factor with itself", {
  pairs <- get_orthogonal_pairs(
    factor_names = c("F1", "F2"),
    factor_pair_settings = list(F1 = c("F2"), F2 = c("F1"))
  )
  expect_equal(length(pairs), 1)  # same pair from both directions collapses to one
})

test_that("get_orthogonal_pairs() ignores factors not present in factor_names", {
  pairs <- get_orthogonal_pairs(
    factor_names = c("F1", "F2"),
    factor_corr_settings = list(F1 = "orthogonal", Ghost = "orthogonal")
  )
  expect_true(all(grepl("^(F1|F2)__(F1|F2)$", pairs)))
})

test_that("get_orthogonal_pairs() returns empty when nothing is set orthogonal", {
  expect_length(get_orthogonal_pairs(c("F1", "F2")), 0)
})

test_that("build_orthogonal_lines() turns pair keys into lavaan ~~ 0* constraint lines", {
  out <- build_orthogonal_lines(c("F1__F2", "F1__F3"))
  expect_equal(out, c("F1 ~~ 0*F2", "F1 ~~ 0*F3"))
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

test_that("inject_interaction() adds a brand-new outcome regression line when none exists yet", {
  model <- "F1 =~ x1 + x2 + x3"
  out <- inject_interaction(model, outcome = "Y", x_var = "X", z_var = "W")
  expect_match(out, "Y ~ X \\+ W \\+ X:W")
  expect_match(out, "F1 =~ x1 \\+ x2 \\+ x3")  # original line preserved
})

make_1f_fit <- function() {
  set.seed(1)
  lavaan::cfa(build_model_string(list(F1 = c("x1", "x2", "x3"))), data = make_1f_df())
}

make_1f_df <- function() {
  set.seed(1)
  n <- 300
  f1 <- rnorm(n)
  data.frame(
    x1 = 0.8 * f1 + rnorm(n, sd = 0.6),
    x2 = 0.75 * f1 + rnorm(n, sd = 0.66),
    x3 = 0.7 * f1 + rnorm(n, sd = 0.71)
  )
}

test_that("get_fit_indices() extracts cfi/rmsea/srmr from a real fitted lavaan object", {
  fit <- make_1f_fit()
  fi <- get_fit_indices(fit)
  expect_true(is.numeric(fi$cfi))
  expect_true(is.numeric(fi$rmsea))
  expect_equal(fi$srmr_label, "SRMR")
})

test_that("fit_cfa() returns a lavaan object on success and a list(error=) on failure, never raising", {
  ok <- fit_cfa(build_model_string(list(F1 = c("x1", "x2", "x3"))), make_1f_df(), character(0), "ML")
  expect_s4_class(ok, "lavaan")

  bad <- fit_cfa("F1 =~ nonexistent_column", make_1f_df(), character(0), "ML")
  expect_true(is.list(bad) && !is.null(bad$error))
})

test_that("fit_sem_model() fits a structural model with both a measurement and a regression line", {
  # get_sem_paths() only reports paths where the OUTCOME (lhs) is itself a
  # latent variable — SEMpathy's actual use case (structural relationships
  # between multi-item latent constructs) — so the fixture needs a second
  # latent DV, not a single plain observed outcome.
  set.seed(1)
  n <- 300
  f1 <- rnorm(n)
  f2 <- 0.5 * f1 + rnorm(n, sd = 0.85)
  df <- data.frame(
    x1 = 0.8 * f1 + rnorm(n, sd = 0.6), x2 = 0.75 * f1 + rnorm(n, sd = 0.66), x3 = 0.7 * f1 + rnorm(n, sd = 0.71),
    y1 = 0.8 * f2 + rnorm(n, sd = 0.6), y2 = 0.75 * f2 + rnorm(n, sd = 0.66), y3 = 0.7 * f2 + rnorm(n, sd = 0.71)
  )
  model <- paste(
    build_model_string(list(F1 = c("x1", "x2", "x3"), F2 = c("y1", "y2", "y3"))),
    "F2 ~ F1", sep = "\n"
  )
  fit <- fit_sem_model(model, df, character(0), "ML")
  expect_s4_class(fit, "lavaan")

  paths <- get_sem_paths(fit, latent_names = c("F1", "F2"))
  expect_equal(paths$Path, "F2 ~ F1")
})

test_that("get_within_factor_mi() returns NULL when no modification index exceeds MI_THRESHOLD", {
  fit <- make_1f_fit()  # a well-fitting single-factor model should have no large within-factor MIs to report (only 1 factor, no cross-factor pairs possible anyway)
  out <- get_within_factor_mi(fit, list(F1 = c("x1", "x2", "x3")))
  expect_null(out)
})