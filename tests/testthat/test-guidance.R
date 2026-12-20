# The guidance engine (R/helpers_guidance.R): plain functions from analysis state to advice.
# Real lavaan fits on simulated data with a known structure, no mocks.

sim_items <- function(n = 300, loadings = c(.8, .75, .7, .65), prefix = "a", f = rnorm(n), seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  x <- sapply(loadings, function(l) l * f + sqrt(1 - l^2) * rnorm(length(f)))
  colnames(x) <- paste0(prefix, seq_along(loadings))
  as.data.frame(x)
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
  expect_match(explain_fit(fi)$headline, "cannot be tested")
  expect_match(interpret_fit(fi), "0 degrees of freedom")
})

test_that("explain_paths() puts each path in words and flags a factor with no paths", {
  set.seed(10)
  x <- rnorm(400); m <- .5 * x + rnorm(400, sd = .85); z <- rnorm(400)
  d <- cbind(sim_items(f = x, prefix = "x"), sim_items(f = m, prefix = "m"), sim_items(f = z, prefix = "z"))
  model <- "X =~ x1 + x2 + x3 + x4\nM =~ m1 + m2 + m3 + m4\nZ =~ z1 + z2 + z3 + z4\nM ~ X"
  out <- explain_paths(fit_sem_model(model, d, character(0), "ML", "listwise"))
  titles <- vapply(out, `[[`, "", "title")
  expect_match(titles[1], "X \u2192 M: higher goes with higher")
  expect_equal(out[[1]]$tag, "Clear")
  expect_true(any(grepl("Z is not connected", titles)))
  expect_true(any(grepl("How much is explained", titles)))
})

test_that("mediation effects are named after the chains they come from", {
  chains <- list(list(type = "simple", x = "X", m = "M", y = "Y"),
                 list(type = "parallel", x = "X", ms = c("M1", "M2"), y = "Y"),
                 list(type = "serial", x = "X", m1 = "A", m2 = "B", y = "Y"))
  expect_equal(effect_name("ind1", chains), "X \u2192 M \u2192 Y")
  expect_equal(effect_name("ind2_2", chains), "X \u2192 M2 \u2192 Y")
  expect_match(effect_name("total_ind2", chains), "all mediators")
  expect_equal(effect_name("ind_serial3", chains), "X \u2192 A \u2192 B \u2192 Y")
  expect_equal(effect_name("ind9", chains), "ind9")
})

test_that("explain_mediation() reads the interval and warns about a quick bootstrap", {
  result <- list(use_bootstrap = TRUE, n_bootstrap = 200, left_out = "Stress",
                 table = data.frame(Effect = c("ind1", "tot1"), Estimate = c(.12, .5), `95% CI` = c("[0.05, 0.20]", "[0.3, 0.7]"),
                                    check.names = FALSE))
  out <- explain_mediation(result, list(list(type = "simple", x = "X", m = "M", y = "Y")))
  titles <- vapply(out, `[[`, "", "title")
  expect_match(titles[1], "X \u2192 M \u2192 Y: there is evidence")
  expect_true(any(grepl("quick look", titles)))
  expect_true(any(grepl("Stress is not in this model", titles)))
  result$table$`95% CI`[1] <- "[-0.02, 0.20]"
  expect_match(explain_mediation(result)[[1]]$title, "not established")
})

test_that("explain_slopes() describes the direction and refuses to compare significance", {
  slopes <- list(slope_low = .1, slope_high = .6, p_low = .30, p_high = .001, se_low = .1,
                 x_var = "Load", y_var = "Eng", z_var = "Ctrl")
  out <- explain_slopes(slopes)
  expect_match(out[[1]]$title, "gets stronger")
  expect_match(out[[1]]$action, "not enough")
  slopes$slope_low <- -.3; slopes$se_low <- NA
  out <- explain_slopes(slopes)
  expect_match(out[[1]]$title, "changes direction")
  expect_match(out[[2]]$title, "No standard errors")
})

test_that("explain_interaction() leads with whether there is moderation, on the workload practice data", {
  d <- load_example("workload")$df
  model <- paste("Workload =~ LOAD1 + LOAD2 + LOAD3", "Control =~ CTRL1 + CTRL2 + CTRL3",
                 "Engagement =~ ENG1 + ENG2 + ENG3", "Engagement ~ Workload + Control + Workload:Control", sep = "\n")
  fit <- run_modsem(model, d, "qml")
  out <- explain_interaction(list(fit = fit, x = "Workload", z = "Control", y = "Engagement"))
  expect_equal(out[[1]]$tag, "Clear")
  expect_match(out[[1]]$title, "Control changes the effect of Workload on Engagement")
  expect_match(explain_interaction(list(fit = fit, x = "Workload", z = "Nope", y = "Engagement"))[[1]]$title, "could not be found")
})
