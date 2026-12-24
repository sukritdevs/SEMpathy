# The guidance engine (R/helpers_guidance.R): plain functions from analysis state to advice.
# Real lavaan fits on simulated data with a known structure, no mocks.

sim_items <- function(n = 300, loadings = c(.8, .75, .7, .65), prefix = "a", f = rnorm(n), seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  x <- sapply(loadings, function(l) l * f + sqrt(1 - l^2) * rnorm(length(f)))
  colnames(x) <- paste0(prefix, seq_along(loadings))
  as.data.frame(x)
}
state <- function(...) {
  base <- list(df = NULL, latent_vars = list(), cfa_fit = NULL, sem_fit = NULL, reliability_results = NULL,
               estimator = "WLSMV", missing_choice = "pairwise", ordinal_cols = character(0), cfa_model = "",
               sem_model = "", specs = list(), decision_log = list())
  utils::modifyList(base, list(...))
}

# ── Flags and next step ───────────────────────────────────────────────────────

test_that("pages open in order, and results open their own page even without data", {
  empty <- app_flags(state())
  expect_true(empty$open_tab_data)
  expect_false(empty$open_tab_scales || empty$open_tab_cfa || empty$open_tab_sem)
  with_data <- app_flags(state(df = data.frame(a = 1:3)))
  expect_true(with_data$open_tab_scales)
  expect_false(with_data$open_tab_cfa)
  restored <- app_flags(state(cfa_fit = structure(list(), class = "lavaan")))
  expect_true(restored$open_tab_cfa && restored$open_tab_sem)
})

test_that("next_step() walks the workflow one step at a time", {
  expect_equal(next_step(state())$page, "tab_data")
  d <- sim_items(seed = 1)
  expect_equal(next_step(state(df = d))$page, "tab_scales")
  scales <- list(A = names(d))
  expect_match(next_step(state(df = d, latent_vars = scales))$title, "reliability")
  expect_equal(next_step(state(df = d, latent_vars = scales, reliability_results = data.frame(x = 1)))$page, "tab_cfa")
})

test_that("next_step() sends a poorly fitting CFA back for inspection, a good one on to SEM", {
  set.seed(2)
  f <- rnorm(400)
  d <- cbind(sim_items(f = f, prefix = "a"), sim_items(f = .2 * f + rnorm(400), prefix = "b"))
  scales <- list(A = paste0("a", 1:4), B = paste0("b", 1:4))
  good <- fit_cfa(build_model_string(scales), d, character(0), "ML", "listwise")
  rv <- state(df = d, latent_vars = scales, reliability_results = data.frame(x = 1), cfa_fit = good,
              cfa_model = build_model_string(scales), estimator = "ML", missing_choice = "listwise")
  expect_equal(next_step(rv)$page, "tab_sem")
  wrong <- list(A = c("a1", "a2", "b1", "b2"), B = c("a3", "a4", "b3", "b4"))   # items in the wrong scales
  poor <- suppressWarnings(fit_cfa(build_model_string(wrong), d, character(0), "ML", "listwise"))
  rv$cfa_fit <- poor
  expect_match(next_step(rv)$title, "fits poorly")
})

# ── Stale results ─────────────────────────────────────────────────────────────

test_that("a result becomes stale when the model, estimator or an item's level changes", {
  rv <- state(df = data.frame(a1 = 1), latent_vars = list(A = c("a1", "a2")), cfa_model = "A =~ a1 + a2",
              cfa_fit = structure(list(), class = "lavaan"))
  rv$specs <- list(cfa = current_spec(rv, "cfa"))
  expect_false(stale_analyses(rv)[["cfa"]])
  expect_true(stale_analyses(modifyList(rv, list(estimator = "MLR")))[["cfa"]])
  expect_true(stale_analyses(modifyList(rv, list(cfa_model = "A =~ a1 + a2\na1 ~~ a2")))[["cfa"]])
  expect_true(stale_analyses(modifyList(rv, list(ordinal_cols = "a1")))[["cfa"]])
  # Marking a column that is not an item does not matter.
  expect_false(stale_analyses(modifyList(rv, list(ordinal_cols = "age")))[["cfa"]])
  # Projects saved before specs existed: unknown, so not called stale.
  expect_false(stale_analyses(modifyList(rv, list(specs = list())))[["cfa"]])
})

# ── Data readiness ────────────────────────────────────────────────────────────

test_that("data_readiness() flags small samples, missing answers, constant and duplicated rows", {
  set.seed(3)
  d <- data.frame(q1 = sample(1:5, 80, TRUE), q2 = sample(1:5, 80, TRUE), same = 1, group = "a")
  d$q1[1:30] <- NA
  d <- rbind(d, d[50, ])
  out <- data_readiness(d, ordinal_cols = c("q1", "q2"))
  expect_equal(out$size$status, "attention")
  expect_equal(out$missing$status, "attention")
  expect_match(out$missing$detail, "q1")
  expect_match(out$constant$detail, "same")
  expect_match(out$text$title, "1 column is not numeric")
  expect_null(out$duplicates)   # two short items: identical rows are expected by chance
  wide <- as.data.frame(matrix(sample(1:5, 80 * 10, TRUE), 80))
  wide <- rbind(wide, wide[7, ])
  expect_match(data_readiness(wide)$duplicates$title, "1 row is an exact copy")
})

test_that("data_readiness() is quiet about a clean, large dataset", {
  set.seed(4)
  d <- sim_items(n = 500)
  out <- data_readiness(d)
  expect_true(all(vapply(out, `[[`, "", "status") == "ok"))
  expect_named(out, c("size", "missing"))
})

test_that("data_readiness() names a rarely chosen answer option", {
  d <- data.frame(q1 = c(rep(1:4, 50), 5, 5), q2 = rep(1:2, 101))
  out <- data_readiness(d, ordinal_cols = c("q1", "q2"))
  expect_match(out$sparse$detail, "q1")
  expect_false(grepl("q2", out$sparse$detail))
})

# ── Settings ──────────────────────────────────────────────────────────────────

test_that("recommend_settings() picks WLSMV for ordinal items and MLR with FIML for continuous ones", {
  set.seed(5)
  ord <- data.frame(a = sample(1:5, 200, TRUE), b = sample(1:5, 200, TRUE))
  rec <- recommend_settings(ord, c("a", "b"), list(A = c("a", "b")))
  expect_equal(c(rec$estimator, rec$missing), c("WLSMV", "pairwise"))
  expect_match(rec$alternative, "five or more")
  three <- data.frame(a = sample(1:3, 200, TRUE), b = sample(1:3, 200, TRUE))
  alt3 <- recommend_settings(three, c("a", "b"), list(A = c("a", "b")))$alternative
  expect_false(grepl("five or more", alt3))                       # three categories: MLR not offered
  expect_match(alt3, "N = 200, WLSMV")                           # but the small-sample caveat (Li, 2016)
  big <- three[rep(seq_len(200), 2), ]
  expect_null(recommend_settings(big, c("a", "b"), list(A = c("a", "b")))$alternative)
  cont <- sim_items()
  cont$a1[1] <- NA
  rec <- recommend_settings(cont, character(0), list(A = names(cont)))
  expect_equal(c(rec$estimator, rec$missing), c("MLR", "fiml"))
  expect_equal(recommend_settings(sim_items(seed = 1), character(0), list(A = paste0("a", 1:4)))$missing, "listwise")
  expect_null(recommend_settings(cont, character(0), list()))
})

test_that("settings_conflict() catches every combination lavaan refuses, before fitting", {
  d <- data.frame(a = c(1, 2, NA), b = 1:3)
  lv <- list(A = c("a", "b"))
  expect_match(settings_conflict("MLR", "pairwise", d, "a", lv)$title, "ordinal")
  expect_match(settings_conflict("WLSMV", "fiml", d, "a", lv)$title, "FIML")
  expect_match(settings_conflict("MLR", "pairwise", d, character(0), lv)$title, "pairwise")
  expect_equal(settings_conflict("WLSMV", "pairwise", d, character(0), lv)$status, "info")
  expect_null(settings_conflict("WLSMV", "pairwise", d, "a", lv))
  expect_null(settings_conflict("MLR", "fiml", d, character(0), lv))
  # Each refused combination really does fail in lavaan.
  set.seed(6)
  x <- sim_items(n = 200)
  x$a1 <- as.integer(cut(x$a1, 4)); x$a2[1:5] <- NA
  model <- "A =~ a1 + a2 + a3 + a4"
  expect_false(is.null(suppressWarnings(fit_cfa(model, x, "a1", "MLR", "listwise"))$error))
  expect_false(is.null(suppressWarnings(fit_cfa(model, x, "a1", "WLSMV", "ml"))$error))
})

# ── Reading results ───────────────────────────────────────────────────────────

test_that("a saturated model is called untestable, not good (3 items, 0 df)", {
  d <- sim_items(loadings = c(.8, .7, .6), seed = 7)
  fit <- fit_cfa("A =~ a1 + a2 + a3", d, character(0), "ML", "listwise")
  fi <- get_fit_indices(fit)
  expect_equal(evaluate_fit(fi), "SATURATED")
  expect_match(explain_fit(fi)$headline, "df = 0")
  expect_match(interpret_fit(fi), "0 degrees of freedom")
})

test_that("explain_fit() reads each index and says what to do", {
  good <- list(cfi = .97, tli = .96, rmsea = .04, rmsea_lower = .02, rmsea_upper = .06, srmr = .03,
               srmr_label = "SRMR", chisq = 80, df = 50, pvalue = .01, converged = TRUE)
  out <- explain_fit(good, n = 500)
  expect_equal(out$status, "GOOD")
  expect_length(out$points, 4)
  expect_match(out$points[4], "trivial")
  poor <- modifyList(good, list(cfi = .85, rmsea = .11))
  expect_match(explain_fit(poor)$action, "Locate the misspecification")
  # Few degrees of freedom: RMSEA is imprecise, and the reader is told so.
  expect_true(any(grepl("imprecise", explain_fit(modifyList(good, list(df = 2, rmsea = .10)))$points)))
  expect_match(explain_fit(list(converged = FALSE))$headline, "did not converge")
})

test_that("explain_measurement() finds a weak item, a reversed item and overlapping factors", {
  set.seed(8)
  f <- rnorm(500); g <- .92 * f + sqrt(1 - .92^2) * rnorm(500)
  d <- cbind(sim_items(f = f, loadings = c(.8, .75, .7, .2), prefix = "a"), sim_items(f = g, prefix = "b"))
  d$a3 <- -d$a3
  fit <- fit_cfa("A =~ a1 + a2 + a3 + a4\nB =~ b1 + b2 + b3 + b4", d, character(0), "ML", "listwise")
  out <- explain_measurement(fit, c(a4 = "The bus is late"))
  expect_match(out$weak$detail, "The bus is late")
  expect_match(out$negative$detail, "a3")
  expect_match(out$overlap$detail, "A\u2013B r = ")
  expect_null(out$loadings)
})

test_that("explain_measurement() reports a clean model as clean", {
  d <- sim_items(seed = 9)
  out <- explain_measurement(fit_cfa("A =~ a1 + a2 + a3 + a4", d, character(0), "ML", "listwise"))
  expect_named(out, "loadings")
  expect_equal(out$loadings$status, "ok")
})

test_that("explain_paths() puts each path in words and flags a factor with no paths", {
  set.seed(10)
  x <- rnorm(400); m <- .5 * x + rnorm(400, sd = .85); z <- rnorm(400)
  d <- cbind(sim_items(f = x, prefix = "x"), sim_items(f = m, prefix = "m"), sim_items(f = z, prefix = "z"))
  model <- "X =~ x1 + x2 + x3 + x4\nM =~ m1 + m2 + m3 + m4\nZ =~ z1 + z2 + z3 + z4\nM ~ X"
  out <- explain_paths(fit_sem_model(model, d, character(0), "ML", "listwise"))
  titles <- vapply(out, `[[`, "", "title")
  expect_match(titles[1], "X \u2192 M: \u03b2 = ")
  expect_equal(out[[1]]$tag, "Sig.")
  expect_match(out[[1]]$plain, "higher on X")
  expect_true(any(grepl("without structural paths: Z", titles)))
  expect_true(any(grepl("^R\u00b2", titles)))
})

test_that("mediation effects are named after the chains they come from", {
  chains <- list(list(type = "simple", x = "X", m = "M", y = "Y"),
                 list(type = "parallel", x = "X", ms = c("M1", "M2"), y = "Y"),
                 list(type = "serial", x = "X", m1 = "A", m2 = "B", y = "Y"))
  expect_equal(effect_name("ind1", chains), "X \u2192 M \u2192 Y")
  expect_equal(effect_name("ind2_2", chains), "X \u2192 M2 \u2192 Y")
  expect_match(effect_name("total_ind2", chains), "total indirect")
  expect_equal(effect_name("ind_serial3", chains), "X \u2192 A \u2192 B \u2192 Y")
  expect_equal(effect_name("ind9", chains), "ind9")
})

test_that("explain_mediation() reads the interval and warns about a quick bootstrap", {
  result <- list(use_bootstrap = TRUE, n_bootstrap = 200, left_out = "Stress",
                 table = data.frame(Effect = c("ind1", "tot1"), Estimate = c(.12, .5), `95% CI` = c("[0.05, 0.20]", "[0.3, 0.7]"),
                                    check.names = FALSE))
  out <- explain_mediation(result, list(list(type = "simple", x = "X", m = "M", y = "Y")))
  titles <- vapply(out, `[[`, "", "title")
  expect_match(titles[1], "Indirect effect X \u2192 M \u2192 Y: ab = 0.120")
  expect_true(any(grepl("B = 200", titles)))
  expect_true(any(grepl("Stress omitted", titles)))
  result$table$`95% CI`[1] <- "[-0.02, 0.20]"
  expect_match(explain_mediation(result)[[1]]$plain, "no clear evidence")
})

test_that("explain_slopes() describes the direction and refuses to compare significance", {
  slopes <- list(slope_low = .1, slope_high = .6, p_low = .30, p_high = .001, se_low = .1,
                 x_var = "Load", y_var = "Eng", z_var = "Ctrl")
  out <- explain_slopes(slopes)
  expect_match(out[[1]]$plain, "gets stronger")
  expect_match(out[[1]]$action, "not on which slope")
  slopes$slope_low <- -.3; slopes$se_low <- NA
  out <- explain_slopes(slopes)
  expect_match(out[[1]]$plain, "changes direction")
  expect_match(out[[2]]$title, "No standard errors")
})

test_that("explain_interaction() leads with whether there is moderation, on the workload practice data", {
  d <- load_example("workload")$df
  model <- paste("Workload =~ LOAD1 + LOAD2 + LOAD3", "Control =~ CTRL1 + CTRL2 + CTRL3",
                 "Engagement =~ ENG1 + ENG2 + ENG3", "Engagement ~ Workload + Control + Workload:Control", sep = "\n")
  fit <- run_modsem(model, d, "qml")
  out <- explain_interaction(list(fit = fit, x = "Workload", z = "Control", y = "Engagement"))
  expect_equal(out[[1]]$tag, "Sig.")
  expect_match(out[[1]]$title, "Workload \u00d7 Control \u2192 Engagement")
  expect_match(out[[1]]$plain, "Control changes the effect")
  expect_match(explain_interaction(list(fit = fit, x = "Workload", z = "Nope", y = "Engagement"))[[1]]$title, "not found")
})

test_that("discriminant validity is classed from the upper confidence limit of each factor correlation (Ronkko & Cho, 2022)", {
  set.seed(8); n <- 400
  f <- MASS::mvrnorm(n, c(0, 0, 0), matrix(c(1, .97, .3, .97, 1, .3, .3, .3, 1), 3))
  item <- function(k) f[, k] * .8 + rnorm(n, 0, .6)
  d <- data.frame(a1 = item(1), a2 = item(1), a3 = item(1), b1 = item(2), b2 = item(2), b3 = item(2),
                  c1 = item(3), c2 = item(3), c3 = item(3))
  fit <- lavaan::cfa("A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nC =~ c1 + c2 + c3", d)
  dv <- discriminant_cicfa(fit)
  expect_equal(dv$Problem[dv$Factor1 == "A" & dv$Factor2 == "B"], "Severe")
  expect_true(all(dv$Problem[dv$Factor2 == "C"] == "None"))
  ov <- explain_measurement(fit)$overlap
  expect_match(ov$title, "severe problem")
  expect_match(ov$detail, "A\u2013B r = ")
  expect_null(discriminant_cicfa(lavaan::cfa("A =~ a1 + a2 + a3", d)))
})

test_that("the ordinal fit note depends on whether the robust indices (Savalei, 2021) were available", {
  d <- lavaan::HolzingerSwineford1939[, paste0("x", 1:9)]
  for (v in names(d)) d[[v]] <- cut(d[[v]], 4, labels = FALSE)
  f <- lavaan::cfa("a =~ x1+x2+x3\nb =~ x4+x5+x6\nc =~ x7+x8+x9", d, ordered = names(d), estimator = "WLSMV")
  fi <- get_fit_indices(f)
  expect_true(fi$robust)
  expect_equal(round(fi$cfi, 3), .920); expect_equal(round(fi$cfi_scaled, 3), .969)
  pts <- explain_fit(fi, 301)$points
  expect_true(any(grepl("robust RMSEA, CFI and TLI.*Savalei, 2021", pts)))
  expect_true(any(grepl("scaled CFI that software often prints is .969", pts, fixed = TRUE)))
  fi$robust <- FALSE
  expect_true(any(grepl("lenient here (Xia & Yang, 2019)", explain_fit(fi, 301)$points, fixed = TRUE)))
  # continuous MLM: Savalei (2018) worked example
  m <- lavaan::cfa("visual =~ x1+x2+x3\ntextual =~ x4+x5+x6\nspeed =~ x7+x8+x9", lavaan::HolzingerSwineford1939, estimator = "MLM")
  fm <- get_fit_indices(m)
  expect_equal(round(c(fm$cfi, fm$rmsea, fm$rmsea_lower, fm$rmsea_upper), 3), c(.932, .091, .070, .113))
})

test_that("overfitting is flagged from TLI above 1, few df, few people per parameter and post-hoc changes", {
  hs <- lavaan::HolzingerSwineford1939
  ok <- overfit_check(get_fit_indices(lavaan::cfa("visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9", hs)))
  expect_equal(ok$status, "ok")
  f <- list(converged = TRUE, tli = 1.02, chisq = 3, df = 4, npar = 30, nobs = 100)
  o <- overfit_check(f, modifications = 2)
  expect_equal(o$status, "attention")
  expect_match(o$detail, "TLI is above 1", fixed = TRUE)
  expect_match(o$detail, "Only 4 degrees of freedom", fixed = TRUE)
  expect_match(o$detail, "3.3 people per free parameter", fixed = TRUE)
  expect_match(o$detail, "2 parameters were added after seeing the data", fixed = TRUE)
  expect_equal(overfit_check(list(converged = TRUE, df = 0))$status, "info")
  expect_null(overfit_check(list(converged = FALSE)))
})
