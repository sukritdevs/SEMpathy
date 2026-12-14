# Coverage gap closed: build_dimensionality_models(), check_dimensionality_item_overlap(),
# get_dimensionality_fit_table(), run_dimensionality_lrt(), compute_ecv(), compute_puc(),
# and interpret_dimensionality() — the bifactor/second-order dimensionality-testing
# workflow, all previously untested.

test_that("build_dimensionality_models() assembles all four nested model strings from a subfactor item list", {
  out <- build_dimensionality_models(list(F1 = c("x1", "x2", "x3"), F2 = c("y1", "y2", "y3")),
                                      general_name = "General", higher_name = "Higher")
  expect_setequal(names(out), c("Unidimensional", "Correlated", "SecondOrder", "Bifactor"))

  expect_match(out$Unidimensional, "General =~ x1 \\+ x2 \\+ x3 \\+ y1 \\+ y2 \\+ y3")

  expect_match(out$Correlated, "F1 =~ x1 \\+ x2 \\+ x3")
  expect_match(out$Correlated, "F2 =~ y1 \\+ y2 \\+ y3")
  expect_false(grepl("Higher", out$Correlated))

  expect_match(out$SecondOrder, "F1 =~ x1 \\+ x2 \\+ x3")
  expect_match(out$SecondOrder, "Higher =~ F1 \\+ F2")

  expect_match(out$Bifactor, "General =~ x1 \\+ x2 \\+ x3 \\+ y1 \\+ y2 \\+ y3")
  expect_match(out$Bifactor, "F1 =~ x1 \\+ x2 \\+ x3")
  # Every general/sub-factor pairing is constrained orthogonal, including sub-vs-sub.
  expect_match(out$Bifactor, "General ~~ 0\\*F1")
  expect_match(out$Bifactor, "General ~~ 0\\*F2")
  expect_match(out$Bifactor, "F1 ~~ 0\\*F2")
})

test_that("build_dimensionality_models() sanitizes factor and item names to valid lavaan identifiers", {
  out <- build_dimensionality_models(list("Sub Factor 1" = c("Item 1!", "Item 2!")),
                                      general_name = "Gen Eral", higher_name = "Higher")
  expect_match(out$Unidimensional, "^[A-Za-z_][A-Za-z0-9_]* =~")
  expect_false(grepl("[!?#]", out$Unidimensional))
})

test_that("check_dimensionality_item_overlap() flags items shared by more than one sub-factor", {
  out <- check_dimensionality_item_overlap(list(F1 = c("x1", "x2"), F2 = c("x2", "x3")))
  expect_equal(out, "x2")
})

test_that("check_dimensionality_item_overlap() returns character(0) when no item is shared", {
  out <- check_dimensionality_item_overlap(list(F1 = c("x1", "x2"), F2 = c("y1", "y2")))
  expect_length(out, 0)
})

# Shared fixture for the fit-table / LRT / ECV tests below: a real general factor (g)
# plus two real specific factors (s1, s2), fitted with build_dimensionality_models()'s
# own generated syntax so the tests exercise the exact strings the app would produce.
make_dimensionality_fits <- function() {
  set.seed(1)
  n <- 400
  g <- rnorm(n); s1 <- rnorm(n); s2 <- rnorm(n)
  df <- data.frame(
    x1 = 0.5 * g + 0.6 * s1 + rnorm(n, sd = 0.5),
    x2 = 0.55 * g + 0.65 * s1 + rnorm(n, sd = 0.5),
    x3 = 0.5 * g + 0.6 * s1 + rnorm(n, sd = 0.5),
    y1 = 0.5 * g + 0.6 * s2 + rnorm(n, sd = 0.5),
    y2 = 0.55 * g + 0.65 * s2 + rnorm(n, sd = 0.5),
    y3 = 0.5 * g + 0.6 * s2 + rnorm(n, sd = 0.5)
  )
  subfactor_items <- list(F1 = c("x1", "x2", "x3"), F2 = c("y1", "y2", "y3"))
  models <- build_dimensionality_models(subfactor_items, general_name = "General", higher_name = "Higher")
  list(
    subfactor_items = subfactor_items,
    fits = list(
      Unidimensional = suppressWarnings(lavaan::cfa(models$Unidimensional, data = df)),
      Correlated     = suppressWarnings(lavaan::cfa(models$Correlated, data = df)),
      Bifactor       = suppressWarnings(lavaan::cfa(models$Bifactor, data = df))
    )
  )
}

test_that("get_dimensionality_fit_table() reports one row per model with a GOOD/POOR verdict matching its fit", {
  d  <- make_dimensionality_fits()
  ft <- get_dimensionality_fit_table(d$fits)

  expect_equal(nrow(ft), 3)
  expect_setequal(ft$Model, c("Unidimensional", "Correlated", "Bifactor"))
  expect_true(all(c("CFI", "TLI", "RMSEA", "SRMR", "ChiSq", "df", "p", "AIC", "BIC", "npar", "Status") %in% names(ft)))
  # The single general factor can't explain both independent group factors -> poor fit;
  # letting the two group factors load freely (or via the bifactor) fits well.
  expect_equal(ft$Status[ft$Model == "Unidimensional"], "POOR")
  expect_equal(ft$Status[ft$Model == "Correlated"], "GOOD")
  expect_true(is.numeric(ft$npar[ft$Model == "Unidimensional"]))
})

test_that("run_dimensionality_lrt() only reports comparisons whose BOTH models are present in fits", {
  d   <- make_dimensionality_fits()  # no SecondOrder fit supplied
  lrt <- run_dimensionality_lrt(d$fits)

  expect_true(all(grepl("Second-order", lrt$Comparison) == FALSE))
  expect_setequal(lrt$Comparison, c("Unidimensional vs. Correlated (oblique)", "Unidimensional vs. Bifactor"))
})

test_that("run_dimensionality_lrt() correctly favors the more complex model when it fits significantly better", {
  d   <- make_dimensionality_fits()
  lrt <- run_dimensionality_lrt(d$fits)
  row <- lrt[lrt$Comparison == "Unidimensional vs. Correlated (oblique)", ]

  expect_gt(row[["Δdf"]], 0)
  expect_match(row$Verdict, "fits significantly better")
  expect_equal(row$p, "< .001")
})

test_that("compute_ecv() computes overall and per-subscale explained common variance from real bifactor loadings", {
  d   <- make_dimensionality_fits()
  ecv <- compute_ecv(d$fits$Bifactor, "General", d$subfactor_items)

  expect_true(is.numeric(ecv$overall))
  expect_true(ecv$overall >= 0 && ecv$overall <= 1)
  expect_setequal(ecv$by_subscale$Factor, c("F1", "F2"))
  expect_true(all(ecv$by_subscale$ECV >= 0 & ecv$by_subscale$ECV <= 1))
})

test_that("compute_ecv() overall ECV is the general-factor share of TOTAL common variance across both tiers, not a simple average of the per-subscale ECVs", {
  # Exact arithmetic check via a mocked get_factor_loadings(), independent of any
  # particular lavaan fit: General loads .8/.6 on F1's two items (var 0.64+0.36=1.00)
  # and .5 on F2's one item (var 0.25); F1's own group factor loads .3 on its items
  # (var 0.09*2=0.18); F2's group factor loads .4 on its item (var 0.16).
  fake_loadings <- data.frame(
    Factor = c("General", "General", "General", "F1", "F1", "F2"),
    Item   = c("x1", "x2", "y1", "x1", "x2", "y1"),
    Beta   = c(0.8, 0.6, 0.5, 0.3, 0.3, 0.4),
    stringsAsFactors = FALSE
  )
  testthat::local_mocked_bindings(get_factor_loadings = function(...) fake_loadings)

  ecv <- compute_ecv("irrelevant-placeholder", "General", list(F1 = c("x1", "x2"), F2 = c("y1")))

  gen_f1 <- 0.8^2 + 0.6^2       # 1.00
  spc_f1 <- 0.3^2 + 0.3^2       # 0.18
  gen_f2 <- 0.5^2               # 0.25
  spc_f2 <- 0.4^2               # 0.16
  expect_equal(ecv$by_subscale$ECV[ecv$by_subscale$Factor == "F1"], round(gen_f1 / (gen_f1 + spc_f1), 3))
  expect_equal(ecv$by_subscale$ECV[ecv$by_subscale$Factor == "F2"], round(gen_f2 / (gen_f2 + spc_f2), 3))
  expect_equal(ecv$overall, round((gen_f1 + gen_f2) / (gen_f1 + gen_f2 + spc_f1 + spc_f2), 3))
})

test_that("compute_ecv() surfaces the error from get_factor_loadings() instead of crashing", {
  testthat::local_mocked_bindings(get_factor_loadings = function(...) NULL)
  out <- compute_ecv("irrelevant", "General", list(F1 = c("x1")))
  expect_false(is.null(out$error))
})

test_that("compute_puc() is exact fractional arithmetic: 1 minus the share of pairs that fall within a single sub-factor", {
  # 3 sub-factors of sizes 2,2,2 (p=6): within-pairs = 3*choose(2,2... wait use choose(2,2)) — computed directly below.
  out <- compute_puc(list(F1 = c("x1", "x2"), F2 = c("y1", "y2"), F3 = c("z1", "z2")))
  total_pairs  <- choose(6, 2)                     # 15
  within_pairs <- 3 * choose(2, 2)                 # 3
  expect_equal(out, round(1 - within_pairs / total_pairs, 3))
})

test_that("compute_puc() returns 1 when every sub-factor has only a single item (no within-factor pairs possible)", {
  out <- compute_puc(list(F1 = "x1", F2 = "y1", F3 = "z1"))
  expect_equal(out, 1)
})

test_that("interpret_dimensionality() returns 'unidimensional' when the more complex model is not a meaningful CFI improvement", {
  fit_table <- data.frame(Model = c("Unidimensional", "Correlated"), CFI = c(0.990, 0.995), stringsAsFactors = FALSE)
  lrt_table <- data.frame(Comparison = "Unidimensional vs. Correlated (oblique)", p = "< .001", stringsAsFactors = FALSE)
  out <- interpret_dimensionality(fit_table, lrt_table, ecv_overall = 0.9, puc = 0.9, omega_h = 0.8)
  expect_equal(out$verdict, "unidimensional")
  expect_false(out$multi_meaningfully_better)
})

test_that("interpret_dimensionality() defaults to 'unidimensional' (not a crash) when the LRT comparison row is missing", {
  # isTRUE(NA) is FALSE, so a missing/ambiguous LRT row short-circuits
  # multi_meaningfully_better to FALSE rather than propagating NA — the
  # function's own "inconclusive" branch is unreachable through this path,
  # confirmed empirically; this documents the actual (conservative) fallback.
  fit_table <- data.frame(Model = c("Unidimensional", "Correlated"), CFI = c(0.90, 0.98), stringsAsFactors = FALSE)
  lrt_table <- data.frame(Comparison = "Unidimensional vs. Bifactor", p = "< .001", stringsAsFactors = FALSE)
  out <- interpret_dimensionality(fit_table, lrt_table, ecv_overall = 0.5, puc = 0.5, omega_h = 0.5)
  expect_equal(out$verdict, "unidimensional")
  expect_false(out$multi_meaningfully_better)
})

test_that("interpret_dimensionality() returns 'essentially_unidimensional' when multi-factor fits meaningfully better but ECV/PUC both clear .70", {
  fit_table <- data.frame(Model = c("Unidimensional", "Correlated"), CFI = c(0.90, 0.98), stringsAsFactors = FALSE)
  lrt_table <- data.frame(Comparison = "Unidimensional vs. Correlated (oblique)", p = "< .001", stringsAsFactors = FALSE)
  out <- interpret_dimensionality(fit_table, lrt_table, ecv_overall = 0.75, puc = 0.80, omega_h = 0.7)
  expect_equal(out$verdict, "essentially_unidimensional")
  expect_true(out$multi_meaningfully_better)
  expect_true(out$essentially_unidim)
})

test_that("interpret_dimensionality() returns 'multidimensional' when multi-factor fits meaningfully better and ECV/PUC do not both clear .70", {
  fit_table <- data.frame(Model = c("Unidimensional", "Correlated"), CFI = c(0.90, 0.98), stringsAsFactors = FALSE)
  lrt_table <- data.frame(Comparison = "Unidimensional vs. Correlated (oblique)", p = "< .001", stringsAsFactors = FALSE)
  out <- interpret_dimensionality(fit_table, lrt_table, ecv_overall = 0.40, puc = 0.80, omega_h = 0.4)
  expect_equal(out$verdict, "multidimensional")
  expect_true(out$multi_meaningfully_better)
  expect_false(out$essentially_unidim)
})
