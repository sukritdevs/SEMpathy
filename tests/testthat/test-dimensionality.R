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

test_that("[regression] run_dimensionality_lrt() tests Second-order against Bifactor, which are nested", {
  for (is_ordinal in c(TRUE, FALSE)) {
    fits <- fit_dimensionality_set(simulate_bifactor_data(ordinal = is_ordinal), ordinal = is_ordinal)
    lrt  <- run_dimensionality_lrt(fits)
    row  <- lrt[lrt$Comparison == "Second-order vs. Bifactor", ]
    ref  <- if (is_ordinal)
      lavaan::lavTestLRT(fits$SecondOrder, fits$Bifactor, method = "satorra.2000")
    else lavaan::lavTestLRT(fits$SecondOrder, fits$Bifactor)

    expect_equal(nrow(row), 1)
    expect_equal(row[["Δdf"]], 7L)
    expect_equal(row[["Δχ²"]], round(ref[["Chisq diff"]][2], 2))
  }
})

test_that("[regression] with three sub-factors, Second-order vs. Correlated is reported as equivalent, not tested", {
  fits <- fit_dimensionality_set(simulate_bifactor_data())
  expect_silent(lrt <- run_dimensionality_lrt(fits))
  row <- lrt[lrt$Comparison == "Second-order vs. Correlated (oblique)", ]

  expect_equal(row[["Δdf"]], 0L)
  expect_true(is.na(row[["Δχ²"]]))
  expect_equal(row$p, "—")
  expect_match(row$Verdict, "Equivalent models")
})

test_that("with four sub-factors, Second-order vs. Correlated keeps its difference test", {
  fits <- fit_dimensionality_set(simulate_bifactor_data(sizes = c(3, 3, 3, 3)))
  lrt  <- run_dimensionality_lrt(fits)
  row  <- lrt[lrt$Comparison == "Second-order vs. Correlated (oblique)", ]

  expect_equal(row[["Δdf"]], 2L)
  expect_false(is.na(row[["Δχ²"]]))
})

test_that("[regression] with two sub-factors, no difference test uses the unidentified second-order model", {
  fits <- fit_dimensionality_set(simulate_bifactor_data(sizes = c(4, 4), ordinal = FALSE), ordinal = FALSE)
  lrt  <- run_dimensionality_lrt(fits)
  so   <- lrt[grepl("Second-order", lrt$Comparison), ]

  expect_equal(nrow(so), 3)
  expect_true(all(is.na(so[["Δχ²"]])))
  expect_true(all(grepl("not identified", so$Verdict)))
  expect_false(is.na(lrt[["Δχ²"]][lrt$Comparison == "Unidimensional vs. Bifactor"]))
})

test_that("[regression] the Dimensionality tab shows the omega table and matching narrative", {
  sim <- simulate_bifactor_data()
  rv <- shiny::reactiveValues(df = sim$df, latent_vars = sim$items, ordinal_cols = names(sim$df),
                              estimator = "WLSMV", missing_choice = "pairwise")
  suppressWarnings(shiny::testServer(server_dimensionality, args = list(rv = rv), {
    session$setInputs(dim_subfactors = names(sim$items), dim_general_name = "General",
                      dim_higher_name = "Higher")
    session$setInputs(run_dim_compare_btn = 1)

    expect_false(is.na(rv$dim_compare$omega_h))

    # The table's output id is created inside the module, so it must be namespaced
    omega_ui <- output$dim_omega_ui$html
    expect_match(omega_ui, session$ns("dim_omega_full_table"), fixed = TRUE)

    text <- output$dim_interpretation_ui$html
    expect_false(grepl("Bifactor-vs-Second-order", text))
    expect_match(text, "proportionality-constrained bifactor")
    expect_match(text, "equivalent")
  }))
})

test_that("[regression] the dimensionality export keeps the reliability note or failure reason", {
  tbl <- data.frame(Factor = "General", Omega = 0.85)
  attr(tbl, "note") <- "Latent response scale."
  dir <- generate_dimensionality_output_dir(list(fit_table = data.frame(Model = "Bifactor"), omega_tbl = tbl))
  expect_match(readLines(file.path(dir, "05_omega_reliability_notes.txt")), "Latent response")

  dir <- generate_dimensionality_output_dir(list(fit_table = data.frame(Model = "Bifactor"),
                                                 omega_tbl = list(error = "boom")))
  expect_match(readLines(file.path(dir, "05_omega_reliability_notes.txt")), "boom")
})

test_that("[regression] the replication script runs the same difference tests as the app", {
  script_for <- function(n_sub) {
    sim <- simulate_bifactor_data(sizes = rep(3, n_sub), n = 50)
    generate_replication_script(list(dim_compare = list(
      models = build_dimensionality_models(sim$items), subfactor_items = sim$items)))
  }
  has <- function(script, a, b) any(grepl(sprintf("lavTestLRT(dim_fit_%s, dim_fit_%s)", a, b),
                                          script, fixed = TRUE))
  three <- script_for(3)
  expect_true(has(three, "SecondOrder", "Bifactor"))
  expect_false(has(three, "SecondOrder", "Correlated"))
  expect_true(has(script_for(4), "SecondOrder", "Correlated"))
  two <- script_for(2)
  expect_false(has(two, "SecondOrder", "Bifactor"))
  expect_false(has(two, "Unidimensional", "SecondOrder"))
})
