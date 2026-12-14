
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
