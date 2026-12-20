# One test per defect found in the 2026-12-14 testing pass. Each states what used to
# happen; all use simulated data with a known answer.

# Ordinal items on one factor; `dif` shifts items 1-2 in group b, `mean_diff` shifts the factor.
sim_dif <- function(dif = 0, mean_diff = 0, n = 800, seed = 5) {
  set.seed(seed)
  g <- rep(c("a", "b"), each = n)
  f <- rnorm(2 * n) + ifelse(g == "b", mean_diff, 0)
  d <- as.data.frame(sapply(c(.8, .75, .7, .65, .7, .75), function(l) l * f + rnorm(2 * n, sd = sqrt(1 - l^2))))
  names(d) <- paste0("x", 1:6)
  d$x1 <- d$x1 + ifelse(g == "b", dif, 0)
  d$x2 <- d$x2 + ifelse(g == "b", dif, 0)
  d[] <- lapply(d, function(v) as.integer(cut(v, c(-Inf, -.8, 0, .8, 1.6, Inf))))
  d$g <- g
  d
}
run_inv <- function(d) suppressWarnings(run_invariance_tests(
  "F =~ x1+x2+x3+x4+x5+x6", d, "g", paste0("x", 1:6), "WLSMV", "listwise"))

test_that("ordinal invariance rejects scalar invariance for biased items (was reported as Strict)", {
  summ <- suppressWarnings(summarise_invariance(run_inv(sim_dif(dif = 1, mean_diff = .3))))
  expect_equal(interpret_invariance(summ$diff_table)$supported, "Metric")
})

test_that("ordinal invariance still passes when only the latent mean differs", {
  inv <- run_inv(sim_dif(mean_diff = .8))
  summ <- suppressWarnings(summarise_invariance(inv))
  expect_equal(interpret_invariance(summ$diff_table)$supported, "Strict")
  pt <- lavaan::parTable(inv$scalar)
  expect_gt(pt$est[pt$op == "~1" & pt$lhs == "F" & pt$group == 2], .5)
})

test_that("ordinal invariance steps fit for binary and three-category items", {
  for (k in 2:3) {
    d <- sim_dif()
    d[paste0("x", 1:6)] <- lapply(d[paste0("x", 1:6)], function(v)
      if (k == 2) as.integer(v > 2) else as.integer(cut(v, c(0, 1, 3, 5))))
    summ <- suppressWarnings(summarise_invariance(run_inv(d)))
    expect_false(any(summ$fit_table$Status == "FAILED"))
  }
})

test_that("ordinal and higher-order reliability is computed, not blank", {
  sim <- simulate_bifactor_data()
  fits <- fit_dimensionality_set(sim)

  corr <- get_model_implied_reliability(fits$Correlated)
  expect_false(anyNA(corr[["ω_t (total)"]]))
  # agrees with semTools on the latent-response scale, where semTools does work
  ref <- suppressWarnings(semTools::compRelSEM(fits$Correlated, obs.var = FALSE, ord.scale = FALSE, simplify = TRUE))
  expect_equal(corr[["ω_h (hierarchical)"]], unname(round(unlist(ref)[corr$Factor], 3)), tolerance = .002)

  so <- get_model_implied_reliability(fits$SecondOrder)
  sub <- so$Factor %in% names(sim$items)
  # a subscale's own reliability, the same as in the correlated model (semTools gave .38-.51)
  expect_equal(so[["ω_h (hierarchical)"]][sub], corr[["ω_h (hierarchical)"]], tolerance = .005)
  expect_true(all(so[["ω from higher-order factor"]][sub] < so[["ω_h (hierarchical)"]][sub]))
  expect_false(is.na(so[["ω_h (hierarchical)"]][so$Factor == "Higher"]))
})

test_that("reliability handles mixed ordinal and continuous items", {
  sim <- simulate_bifactor_data(ordinal = FALSE)
  d <- sim$df
  d$x1 <- as.integer(cut(d$x1, c(-Inf, -.5, .5, Inf)))
  fit <- suppressWarnings(fit_cfa(build_model_string(sim$items), d, "x1", "WLSMV", "listwise"))
  out <- get_model_implied_reliability(fit)
  expect_false(anyNA(out[["ω_t (total)"]]))
  expect_match(out$Scale[1], "Mixed")
})

test_that("correlation p-values use the pairwise N (p was .0003 where the truth is .32)", {
  set.seed(2)
  d <- data.frame(a = rnorm(500)); d$b <- .3 * d$a + rnorm(500); d$a[41:500] <- NA
  out <- get_correlations(d, c("a", "b"))
  expect_equal(out$p[1, 2], stats::cor.test(d$a, d$b)$p.value)
})

test_that("omega does not silently reverse a negatively keyed item", {
  set.seed(4); f <- rnorm(400)
  d <- data.frame(q1 = .8 * f + rnorm(400, sd = .6), q2 = .8 * f + rnorm(400, sd = .6),
                  q3 = .8 * f + rnorm(400, sd = .6), q4 = -.8 * f + rnorm(400, sd = .6))
  expect_silent(out <- run_reliability(d, list(q = names(d))))
  # composite of three positive and one negative item: (3*.8 - .8)^2 / ((3*.8 - .8)^2 + 4*.36) = .64
  expect_equal(out$Omega, .64, tolerance = .05)   # was .87
  expect_match(out$Note, "reverse-code")
})

test_that("covariance lines are neither cycles nor regression equations", {
  expect_false(model_has_cycle("A =~ x1+x2\nB ~ A\nA ~~ 0*B"))
  expect_true(model_has_cycle("y ~ a\na ~ y"))
  expect_equal(inject_interaction("A ~~ 0*B\nA ~ X", "A", "X", "Z"), "A ~~ 0*B\nA ~ X + Z + X:Z")
})

test_that("paths into or out of a higher-order factor are listed", {
  sim <- simulate_bifactor_data(sizes = c(3, 3, 3, 3), ordinal = FALSE)
  model <- paste0(build_model_string(sim$items[1:3]), "\nH =~ S1+S2+S3\nS4 =~ x10+x11+x12\nH ~ S4")
  fit <- suppressWarnings(fit_sem_model(model, sim$df, character(0), "ML", "listwise"))
  expect_equal(get_sem_paths(fit, names(sim$items))$Path, "H ~ S4")
})

test_that("multi-path moderation reports SE and p (blank for QML/LMS before)", {
  d <- moderation_data()
  for (method in c("qml", "dblcent")) {
    out <- suppressWarnings(test_moderated_path(measurement, d, character(0), "Y", "X", "Z", method))
    expect_false(is.na(out$se), info = method)
    expect_false(is.na(out$p), info = method)
  }
})

test_that("the Word report includes dimensionality results without a joint CFA", {
  sim <- simulate_bifactor_data()
  fits <- fit_dimensionality_set(sim)
  table <- get_dimensionality_fit_table(fits)
  lrt <- run_dimensionality_lrt(fits)
  rv <- list(df = sim$df, latent_vars = sim$items, ordinal_cols = names(sim$df),
             dim_compare = list(fit_table = table, lrt_table = lrt, puc = .73,
                                ecv_result = list(overall = .48),
                                verdict = interpret_dimensionality(table, lrt, .48, .73, .6)))
  out <- tempfile(fileext = ".docx"); on.exit(unlink(out))
  generate_apa_report(rv, out)
  text <- officer::docx_summary(officer::read_docx(out))$text
  expect_true(any(grepl("Dimensionality", text)))
})

test_that("a non-converged model gives 'no indices', not an error (it ended the Shiny session)", {
  sim <- simulate_bifactor_data()
  fit <- suppressWarnings(lavaan::cfa(build_model_string(sim$items), sim$df, estimator = "ML",
                                      control = list(iter.max = 2)))
  expect_false(lavaan::lavInspect(fit, "converged"))
  fi <- get_fit_indices(fit)
  expect_true(is.na(fi$cfi))
  expect_equal(evaluate_fit(fi), "NOT CONVERGED")
  expect_match(interpret_fit(fi), "did not converge")
  expect_no_error(suppressWarnings(get_factor_loadings(fit)))
  table <- suppressWarnings(get_dimensionality_fit_table(list(Bifactor = fit)))
  expect_equal(table$Status, "NOT CONVERGED")
  expect_match(compute_ecv(fit, "General", sim$items)$error, "did not converge")
})

test_that("the Word report survives a dimensionality run whose bifactor model failed", {
  rv <- list(dim_compare = list(
    fit_table = data.frame(Model = "Bifactor", Status = "NOT CONVERGED"),
    lrt_table = NULL, puc = .5, ecv_result = list(error = "did not converge"),
    verdict = list(verdict = "multidimensional")))
  out <- tempfile(fileext = ".docx"); on.exit(unlink(out))
  expect_no_error(generate_apa_report(rv, out))
})

test_that("a fit without usable standard errors is flagged, in mediation too", {
  set.seed(1); n <- 300
  f <- rnorm(n)
  d <- as.data.frame(replicate(9, .8 * f + rnorm(n, sd = .6))); names(d) <- paste0("v", 1:9)
  good <- lavaan::cfa("F =~ v1+v2+v3+v4", d)
  expect_null(fit_problem(good))
  bad <- suppressWarnings(lavaan::cfa("F =~ v1+v2", d))       # two indicators: not identified
  expect_match(fit_problem(bad), "do not interpret")
  # regressions among all three indicators of a higher-order factor are not identified either
  model <- "A =~ v1+v2+v3\nB =~ v4+v5+v6\nC =~ v7+v8+v9\nH =~ A+B+C"
  out <- suppressWarnings(run_mediation_sem(model, d, character(0), "ML", "listwise",
    list(list(type = "serial", x = "A", m1 = "B", m2 = "C", y = "H")), use_bootstrap = FALSE))
  expect_match(paste(out$estimator_note, out$error), "do not interpret|not converge|constraint|identif")
})
