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
  # no general or higher-order factor: the omegas are named by their denominator
  expect_true(all(c("Factor", "α (Cronbach)", "ω (model-implied variance)", "ω (observed variance)", "AVE") %in% names(mrel)))
  expect_false(any(c("ω_h (hierarchical)", "ω_t (total)") %in% names(mrel)))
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

# Bifactor omegas recomputed independently of the code under test, from
# parameterEstimates(), with the textbook formulas (Rodriguez, Reise, & Haviland, 2016):
# lg = general loading, ls = specific loading, h2 = lg^2 + ls^2.
expected_bifactor_omegas <- function(fit, items) {
  p  <- lavaan::parameterEstimates(fit, standardized = TRUE)
  p  <- p[p$op == "=~", ]
  lg <- stats::setNames(p$std.all[p$lhs == "General"], p$rhs[p$lhs == "General"])
  ls <- stats::setNames(p$std.all[p$lhs != "General"], p$rhs[p$lhs != "General"])
  h2 <- lg^2 + ls[names(lg)]^2
  spec_sq <- vapply(items, function(i) sum(ls[i])^2, numeric(1))
  total_den <- sum(lg)^2 + sum(spec_sq) + sum(1 - h2)
  sub <- lapply(items, function(i) {
    den <- sum(lg[i])^2 + sum(ls[i])^2 + sum(1 - h2[i])
    c(h = sum(ls[i])^2 / den, t = (sum(lg[i])^2 + sum(ls[i])^2) / den)
  })
  data.frame(
    Factor = c("General", names(items)),
    h = c(sum(lg)^2 / total_den, vapply(sub, `[[`, numeric(1), "h")),
    t = c((sum(lg)^2 + sum(spec_sq)) / total_den, vapply(sub, `[[`, numeric(1), "t")),
    stringsAsFactors = FALSE
  )
}

for (is_ordinal in c(TRUE, FALSE)) {
  label <- if (is_ordinal) "ordinal (WLSMV)" else "continuous (ML)"
  test_that(paste("[regression] bifactor reliability has omega_H, total omega, omega_s and omega_HS -", label), {
    sim  <- simulate_bifactor_data(ordinal = is_ordinal)
    fit  <- fit_dimensionality_set(sim, ordinal = is_ordinal)$Bifactor
    mrel <- get_model_implied_reliability(fit)
    exp  <- expected_bifactor_omegas(fit, sim$items)
    got  <- mrel[match(exp$Factor, mrel$Factor), ]

    expect_false(anyNA(got[["α (Cronbach)"]]))
    expect_equal(got[["ω_h (hierarchical)"]], exp$h, tolerance = 0.002)
    expect_equal(got[["ω_t (total)"]], exp$t, tolerance = 0.002)
    # omega_HS excludes the general factor, so it is well below the subscale's omega_s
    expect_true(all(got[["ω_h (hierarchical)"]][-1] < got[["ω_t (total)"]][-1] - 0.2))
    expect_match(mrel$Level[mrel$Factor == "S1"], "ωHS")
    expect_equal(grepl("latent response", attr(mrel, "note")), is_ordinal)
    expect_equal(all(grepl("Latent response", mrel$Scale)), is_ordinal)
  })
}

test_that("get_model_implied_reliability() leaves ordinary continuous CFA results unchanged", {
  sim <- simulate_bifactor_data(ordinal = FALSE)
  fit <- fit_dimensionality_set(sim, ordinal = FALSE)$Correlated
  mrel <- get_model_implied_reliability(fit)

  direct <- function(...) round(as.numeric(semTools::compRelSEM(fit, ..., simplify = TRUE)), 3)
  expect_equal(mrel[["α (Cronbach)"]], direct(tau.eq = TRUE))
  expect_equal(mrel[["ω (observed variance)"]], direct(obs.var = TRUE))
  expect_equal(mrel[["ω (model-implied variance)"]], direct(obs.var = FALSE))
  expect_false("Level" %in% names(mrel))
  expect_match(attr(mrel, "note"), "differ only in the denominator")
})

test_that("[regression] get_model_implied_reliability() explains blank cells instead of returning them silently", {
  sim  <- simulate_bifactor_data(ordinal = TRUE)
  fit  <- fit_dimensionality_set(sim, ordinal = TRUE)$Correlated
  mrel <- get_model_implied_reliability(fit)

  # Holds whether or not the installed semTools can compute these: a blank needs a reason.
  if (anyNA(mrel[["ω (observed variance)"]])) expect_match(attr(mrel, "note"), "could not be computed")
  else expect_false(grepl("could not be computed", paste(attr(mrel, "note"), collapse = "")))
})

test_that("unequal loadings are flagged: alpha is then a lower bound (McNeish, 2018, agreeableness example)", {
  d <- psych::bfi[, 1:5]; d$A1 <- 7 - d$A1
  r <- run_reliability(d, list(Agree = names(d)), "omega")
  expect_match(r$Note, "Standardised loadings range from \\.3[0-9] to \\.7[0-9]")
  expect_match(r$Note, "alpha understates reliability")
  # roughly equal loadings (simulated): no flag
  set.seed(1); f <- rnorm(400)
  eq <- as.data.frame(sapply(1:5, function(i) .7 * f + rnorm(400, sd = .71)))
  expect_false(grepl("understates", run_reliability(eq, list(E = names(eq)), "omega")$Note %||% ""))
})

test_that("categorical omega (Green & Yang, 2009) matches MBESS and is shown for ordinal items", {
  d <- lavaan::HolzingerSwineford1939[, paste0("x", c(1:3, 7:9))]
  for (v in names(d)) d[[v]] <- cut(d[[v]], 4, labels = FALSE)
  fit <- lavaan::cfa("g =~ x1 + x2 + x3 + x7 + x8 + x9", d, ordered = names(d), estimator = "WLSMV")
  # MBESS::ci.reliability(d, type = "categorical") gives .659311 for these data (checked 2026-12-24)
  expect_equal(categorical_omega(fit, "g"), .659311, tolerance = 1e-5)
  if (requireNamespace("MBESS", quietly = TRUE)) {
    suppressMessages(library(lavaan))   # MBESS calls lavaan() unqualified
    m <- suppressWarnings(MBESS::ci.reliability(d, type = "categorical", interval.type = "none"))$est
    expect_equal(categorical_omega(fit, "g"), m, tolerance = 1e-6)
  }
  mrel <- get_model_implied_reliability(fit)
  expect_equal(mrel[["Categorical ω"]], round(.659311, 3))
  expect_match(attr(mrel, "note"), "Categorical ω is the reliability of the sum of the observed category scores")
  expect_equal(preferred_omega(mrel), mrel[["Categorical ω"]])
  # continuous items: no categorical column, the observed-variance omega is preferred
  cont <- lavaan::cfa("g =~ x1 + x2 + x3", lavaan::HolzingerSwineford1939)
  r2 <- get_model_implied_reliability(cont)
  expect_false("Categorical ω" %in% names(r2))
  expect_equal(preferred_omega(r2), r2[["ω (observed variance)"]])
})
