# Ported from the repo-root test_recent_fixes.R (PART 2) — the single most
# valuable regression test in the old script. Documents and guards a real
# historical bug: for ordinal/categorical indicators, Scalar ("intercepts")
# and Strict ("residuals") equality constraints were silent no-ops under
# lavaan's default delta parameterization, so Scalar/Strict fit measures
# collapsed to be numerically identical to Metric. The fix routes categorical
# models through group.equal = "thresholds" (Scalar) and
# parameterization = "theta" (so "residuals" is meaningful at Strict).
#
# Also guards the exact shape of the list this function returns, since
# R/app_shell_server.R and R/server_moderation.R build rv$invariance_result
# from these exact fields — an implicit interface that's otherwise
# undocumented anywhere in the codebase.

model_1f <- build_model_string(list(F1 = c("x1", "x2", "x3")))

test_that("run_invariance_tests() fits all four steps for continuous indicators", {
  df_cont <- simulate_two_group_data(400, ordinal = FALSE)
  inv_cont <- run_invariance_tests(
    model = model_1f, df = df_cont, group_var = "group",
    ordinal_cols = character(0), estimator = "ML", missing_method = "listwise",
    type = "cfa"
  )
  expect_true(all(vapply(inv_cont[c("config", "metric", "scalar", "strict")], inherits, logical(1), "lavaan")))
  expect_false(inv_cont$categorical)
})

test_that("run_invariance_tests() adds real constraints at each continuous-data step (model df strictly increases)", {
  # NOTE: lavInspect(fit, "npar")/coef() report one entry PER parameter SLOT,
  # including a duplicate for each group's copy of a cross-group-labeled
  # (constrained-equal) parameter — they do NOT deduplicate by label, so
  # npar does not shrink when a group.equal constraint is added even though
  # the constraint is real. Model df (sample moments minus TRULY independent
  # parameters) is the correct, chi-square-test-relevant quantity to check
  # here, and is what get_fit_indices()/summarise_invariance() actually use
  # throughout this codebase.
  df_cont <- simulate_two_group_data(400, ordinal = FALSE)
  inv_cont <- run_invariance_tests(
    model = model_1f, df = df_cont, group_var = "group",
    ordinal_cols = character(0), estimator = "ML", missing_method = "listwise",
    type = "cfa"
  )
  model_df <- vapply(inv_cont[c("config", "metric", "scalar", "strict")],
                     function(f) lavaan::fitMeasures(f, "df"), numeric(1))
  expect_true(all(diff(model_df) >= 0))
  expect_gt(model_df["metric"], model_df["config"])
  expect_gt(model_df["scalar"], model_df["metric"])
  expect_gt(model_df["strict"], model_df["scalar"])
})

test_that("run_invariance_tests() fits all four steps for ordinal indicators, correctly flagged categorical", {
  df_ord <- simulate_two_group_data(400, ordinal = TRUE)
  inv_ord <- run_invariance_tests(
    model = model_1f, df = df_ord, group_var = "group",
    ordinal_cols = c("x1", "x2", "x3"), estimator = "WLSMV", missing_method = "listwise",
    type = "cfa"
  )
  expect_true(all(vapply(inv_ord[c("config", "metric", "scalar", "strict")], inherits, logical(1), "lavaan")))
  expect_true(inv_ord$categorical)
})

test_that("[regression] ordinal Strict step is actually fit under theta parameterization", {
  df_ord <- simulate_two_group_data(400, ordinal = TRUE)
  inv_ord <- run_invariance_tests(
    model = model_1f, df = df_ord, group_var = "group",
    ordinal_cols = c("x1", "x2", "x3"), estimator = "WLSMV", missing_method = "listwise",
    type = "cfa"
  )
  expect_equal(inv_ord$strict@Options$parameterization, "theta")
})

test_that("[regression] ordinal Scalar/Strict fit measures are no longer identical to Metric (the bug this test exists for)", {
  df_ord <- simulate_two_group_data(400, ordinal = TRUE)
  inv_ord <- run_invariance_tests(
    model = model_1f, df = df_ord, group_var = "group",
    ordinal_cols = c("x1", "x2", "x3"), estimator = "WLSMV", missing_method = "listwise",
    type = "cfa"
  )
  fm_metric <- lavaan::fitMeasures(inv_ord$metric, c("chisq", "df", "cfi", "rmsea"))
  fm_scalar <- lavaan::fitMeasures(inv_ord$scalar, c("chisq", "df", "cfi", "rmsea"))
  fm_strict <- lavaan::fitMeasures(inv_ord$strict, c("chisq", "df", "cfi", "rmsea"))

  expect_false(isTRUE(all.equal(unname(fm_metric), unname(fm_scalar), tolerance = 1e-6)))
  expect_false(isTRUE(all.equal(unname(fm_scalar), unname(fm_strict), tolerance = 1e-6)))
  expect_gt(fm_scalar["df"], fm_metric["df"])
  expect_gt(fm_strict["df"], fm_scalar["df"])
})

test_that("[regression] ordinal Scalar step constrains thresholds AND intercepts", {
  # 'intercepts' alone is a no-op for ordinal items; 'thresholds' alone leaves the
  # intercepts free, so a biased item cannot make the step fail. Both are required.
  df_ord <- simulate_two_group_data(400, ordinal = TRUE)
  inv_ord <- run_invariance_tests(
    model = model_1f, df = df_ord, group_var = "group",
    ordinal_cols = c("x1", "x2", "x3"), estimator = "WLSMV", missing_method = "listwise",
    type = "cfa"
  )
  scalar_geq <- inv_ord$scalar@Options$group.equal
  expect_true("thresholds" %in% scalar_geq)
  expect_true("intercepts" %in% scalar_geq)
})

test_that("summarise_invariance() + the rv$invariance_result shape matches what app_shell_server.R/server_moderation.R build", {
  df_ord <- simulate_two_group_data(400, ordinal = TRUE)
  inv_ord <- run_invariance_tests(
    model = model_1f, df = df_ord, group_var = "group",
    ordinal_cols = c("x1", "x2", "x3"), estimator = "WLSMV", missing_method = "listwise",
    type = "cfa"
  )
  summ_ord <- summarise_invariance(inv_ord)
  inv_result_shape <- c(
    summ_ord[c("fit_table", "diff_table", "fits")],
    list(conclusion = "test", inv_level_decisions = NULL, structural_comparison = NULL,
         group_var = "group", step_errors = summ_ord$step_errors,
         categorical = inv_ord$categorical, model = inv_ord$model, type = inv_ord$type)
  )
  expect_false(is.null(inv_result_shape$categorical))
  expect_false(is.null(inv_result_shape$group_var))
  expect_true(is.data.frame(inv_result_shape$fit_table))
})

test_that("score tests locate the planted non-invariant items, and the headline names only the leaders", {
  set.seed(5); n <- 800
  g <- rep(c("a", "b"), each = n)
  f <- rnorm(2 * n) + ifelse(g == "b", .3, 0)
  d <- as.data.frame(sapply(c(.8, .75, .7, .65, .7, .75), function(l) l * f + rnorm(2 * n, sd = sqrt(1 - l^2))))
  names(d) <- paste0("x", 1:6)
  d$x1 <- d$x1 + ifelse(g == "b", 1, 0); d$x2 <- d$x2 + ifelse(g == "b", 1, 0)        # biased items
  d[] <- lapply(d, function(v) as.integer(cut(v, c(-Inf, -.8, 0, .8, 1.6, Inf)))); d$g <- g
  inv <- suppressWarnings(run_invariance_tests("F =~ x1+x2+x3+x4+x5+x6", d, "g", paste0("x", 1:6), "WLSMV", "listwise"))
  cand <- partial_invariance_candidates(inv$scalar)
  expect_setequal(unique(utils::head(cand$Item, 4)), c("x1", "x2"))
  expect_true(all(cand$p_holm >= cand$p))
  f <- explain_partial_invariance(cand, "Scalar")[[1]]
  expect_match(f$title, "x2 and x1|x1 and x2")
  expect_match(f$detail, "spreads")
  expect_true("byrne_partial" %in% f$refs)
  expect_null(partial_invariance_candidates(list(error = "no fit")))
})

test_that("invariance cut-offs follow Chen (2007) and, for many groups, Rutkowski and Svetina (2014)", {
  expect_equal(inv_cuts(2, "metric"), list(cfi = -.01, rmsea = .015, srmr = .030))
  expect_equal(inv_cuts(2, "scalar")$srmr, .015)
  expect_equal(inv_cuts(12, "metric")[c("cfi", "rmsea")], list(cfi = -.02, rmsea = .03))
  expect_equal(inv_cuts(12, "scalar")$cfi, -.01)
})

test_that("the model is fitted in each group on its own, and AIC/BIC are reported (van de Schoot et al., 2012)", {
  d <- lavaan::HolzingerSwineford1939
  m <- "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6"
  bg <- configural_by_group(m, d, "school", NULL, "MLR", "fiml")
  expect_equal(nrow(bg), 2)
  expect_true(all(c("Group", "n", "CFI", "RMSEA", "SRMR", "Non-significant loadings") %in% names(bg)))
  expect_equal(sum(bg$n), nrow(d))
  f <- explain_configural_by_group(bg)
  expect_equal(f[[1]]$refs, "vandeschoot_2012")
  expect_match(f[[1]]$detail, "Pasteur: CFI = ")
  expect_null(configural_by_group(m, d[d$school == "Pasteur", ], "school", NULL, "MLR", "fiml"))

  s <- summarise_invariance(run_invariance_tests(m, d, "school", NULL, "MLR", "fiml"))
  shown <- inv_display_table(s$fit_table)
  expect_true(all(c("AIC", "BIC") %in% names(shown)))
  # WLSMV has no AIC/BIC: the columns are dropped rather than shown empty
  d2 <- d; for (v in paste0("x", 1:6)) d2[[v]] <- cut(d2[[v]], 4, labels = FALSE)
  s2 <- summarise_invariance(run_invariance_tests(m, d2, "school", paste0("x", 1:6), "WLSMV", "pairwise"))
  expect_false(any(c("AIC", "BIC") %in% names(inv_display_table(s2$fit_table))))
})

test_that("partial invariance findings say sum scores need full scalar invariance", {
  cand <- data.frame(Parameter = "intercept of x3", Item = "x3", Type = "Intercept", X2 = 20, df = 1,
                     p = 1e-5, p_holm = 1e-4, stringsAsFactors = FALSE)
  f <- explain_partial_invariance(cand, "Scalar")
  expect_true(any(vapply(f, function(x) grepl("sum or mean scores needs full scalar", x$detail), NA)))
})
