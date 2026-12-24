# Change over time (R/helpers_longitudinal.R): data shapes, the RI-CLPM against the classic
# CLPM, panel networks, DSEM bookkeeping and the latent network. The practice datasets were
# simulated with known effects (data-raw/generate_longitudinal_examples.R).

panel <- function() load_example("panel")$df
SERIES <- list(stress = paste0("stress_t", 1:4), sleep = paste0("sleep_t", 1:4))

# ── Shapes ────────────────────────────────────────────────────────────────────

test_that("wave columns are found, and numbered questionnaire items are not taken for waves", {
  series <- wave_series(panel())
  expect_equal(series$stress$columns, SERIES$stress)
  expect_true(series$stress$explicit)
  campus <- wave_series(load_example("campus")$df)
  expect_false(any(vapply(campus, `[[`, NA, "explicit")))     # SUP1 ... SUP4 are items, not waves
  expect_equal(wave_series(data.frame(a = 1:3)), list())
})

test_that("each practice dataset is recognised as what it is", {
  expect_equal(detect_data_shape(panel())$shape, "panel")
  diary <- detect_data_shape(load_example("diary")$df)
  expect_equal(c(diary$shape, diary$id, diary$time), c("diary", "person", "day"))
  help <- detect_data_shape(load_example("helpseeking")$df)
  expect_equal(c(help$shape, help$id, help$time), c("diary", "person", "day"))
  for (key in c("campus", "motivation", "workload")) expect_equal(detect_data_shape(load_example(key)$df)$shape, "cross_sectional", info = key)
})

test_that("a questionnaire answered on a 1 to 5 scale is not mistaken for diary data", {
  set.seed(1)
  likert <- as.data.frame(matrix(sample(1:5, 400 * 10, TRUE), 400))
  expect_equal(detect_data_shape(likert)$shape, "cross_sectional")
  expect_null(longitudinal_hint(likert))
})

test_that("Data readiness points longitudinal data to the right page", {
  out <- data_readiness(load_example("diary")$df)
  expect_match(out$longitudinal$title, "Intensive longitudinal")
  expect_equal(next_step(list(df = panel(), latent_vars = list(), specs = list(), decision_log = list()))$page, "tab_longitudinal")
})

# ── RI-CLPM ───────────────────────────────────────────────────────────────────

test_that("build_panel_model() writes the RI-CLPM and refuses what cannot be identified", {
  syntax <- build_panel_model(SERIES)
  expect_match(syntax, "RI_stress =~ 1*stress_t1 + 1*stress_t2", fixed = TRUE)
  expect_true(grepl("c_stress_sleep*wstress3", syntax, fixed = TRUE))
  expect_false(grepl("RI_", build_panel_model(SERIES, "clpm")))
  expect_match(build_panel_model(SERIES, stationary = FALSE), "c_stress_sleep_4", fixed = TRUE)
  expect_error(build_panel_model(lapply(SERIES, `[`, 1:2)), "three waves")
  expect_error(build_panel_model(list(a = c("a1", "a2", "a3"), b = c("b1", "b2"))), "same number")
  expect_error(build_panel_model(SERIES["stress"]), "two measures")
})

test_that("the RI-CLPM recovers the planted within-person effects, and the CLPM invents one", {
  res <- fit_panel_models(panel(), SERIES)
  ri <- panel_effects(res$riclpm, SERIES)
  cl <- panel_effects(res$clpm, SERIES)
  beta <- function(e, from, to) e$Beta[e$From == from & e$To == to]
  p <- function(e, from, to) e$p[e$From == from & e$To == to]
  expect_lt(abs(beta(ri, "stress", "sleep") - .20), .08)
  expect_lt(abs(beta(ri, "sleep", "stress") - 0), .06)
  expect_gt(p(ri, "sleep", "stress"), .05)
  expect_lt(p(cl, "sleep", "stress"), .05)                      # the false positive
  expect_gt(beta(cl, "stress", "stress"), beta(ri, "stress", "stress") + .15)   # inflated carry-over
  expect_true(all(panel_stability(res$riclpm, SERIES) > .3))
  text <- paste(vapply(explain_panel(res), function(f) paste(f$title, f$detail), ""), collapse = " ")
  expect_match(text, "reflects stable between-person differences")
  expect_match(text, "\u0394\u03c7\u00b2\\(3\\)")
  expect_true(any(grepl("would have reported", vapply(explain_panel(res), function(f) f$plain %||% "", ""))))
  # The practice data were simulated with the same lagged effects at every wave, so equal effects hold
  # (Mulder & Hamaker, 2021), and both measures have a clear stable part.
  expect_gt(utils::tail(res$time_invariance[["Pr(>Chisq)"]], 1), .05)
  expect_match(text, "Equal lagged effects across waves")
  expect_length(panel_flat_intercepts(res$riclpm, SERIES), 0)
  method <- methods_text(methods_sections(list(df = panel(), latent_vars = list(), specs = list(), decision_log = list(), panel_result = res)))
  expect_match(method, "Equality of the lagged effects across waves was tested")
  expect_false(grepl("\\{|\\}", method))
})

test_that("changing lagged effects fail the equal-effects test, and a measure without a stable part is named", {
  set.seed(11); n <- 600; waves <- 4
  a <- matrix(0, n, waves); b <- matrix(0, n, waves)
  ri <- rnorm(n, 0, 1)
  a[, 1] <- rnorm(n); b[, 1] <- rnorm(n)
  for (t in 2:waves) {
    a[, t] <- .1 * t * a[, t - 1] + rnorm(n)                # carry-over grows from wave to wave
    b[, t] <- .3 * b[, t - 1] + .2 * a[, t - 1] + rnorm(n)
  }
  d <- data.frame(a + 0, b + ri); names(d) <- c(paste0("A", 1:waves), paste0("B", 1:waves))
  series <- list(A = paste0("A", 1:waves), B = paste0("B", 1:waves))
  res <- suppressWarnings(fit_panel_models(d, series))
  expect_lt(utils::tail(res$time_invariance[["Pr(>Chisq)"]], 1), .05)
  expect_equal(panel_flat_intercepts(res$riclpm, series), "A")
})

test_that("a panel model that cannot be fitted says so", {
  bad <- panel(); bad[unlist(SERIES)] <- NA
  res <- suppressWarnings(fit_panel_models(bad, SERIES))
  expect_match(explain_panel(res)[[1]]$title, "could not be estimated")
})

test_that("the replication script refits the same RI-CLPM", {
  res <- fit_panel_models(panel(), SERIES)
  code <- longitudinal_script(list(panel_result = res))
  env <- new.env(); env$df <- panel()
  eval(parse(text = paste(code[!grepl("^summary|lavTestLRT", code)], collapse = "\n")), envir = env)
  expect_equal(lavaan::coef(env$riclpm), lavaan::coef(res$riclpm), tolerance = 1e-6)
})

# ── Panel networks ────────────────────────────────────────────────────────────

test_that("the panel network recovers the temporal and between-person structure", {
  skip_if_not_installed("psychonetrics")
  net <- fit_panel_network(panel(), SERIES)
  expect_lt(abs(net$temporal["stress", "sleep"] - .20), .08)   # rows: from, columns: to
  expect_lt(abs(net$temporal["sleep", "stress"] - 0), .08)
  expect_lt(abs(net$between["stress", "sleep"] - .60), .1)
  expect_false(net$pruned)
  expect_true(fit_panel_network(panel(), SERIES, prune_alpha = .01)$pruned)
})

# ── DSEM bookkeeping (the fit itself is in test-dsem.R) ───────────────────────

fake_dsem <- function(rhat = 1.001, ess = 900, divergent = 0) list(
  vars = c("mood", "rumination"), chains = 2, iter = 1000, preset = "dynamics", divergent = divergent,
  summary = data.frame(
    Param = c("mu_1", "phi(1)_11", "phi(1)_12", "phi(1)_21", "phi(1)_22", "sigma_mu_1", "sigma_phi(1)_11", "r_mu_1.mu_2"),
    Type = c(rep("Fixed effect", 5), "Random effect SD", "Random effect SD", "Random effect correlation"),
    mean = c(3, .35, .2, .01, .3, .7, .1, .2), `2.5%` = c(2.8, .3, .15, -.04, .25, .6, .05, -.1),
    `97.5%` = c(3.2, .4, .25, .06, .35, .8, .15, .4), sd = .03, Rhat = rhat, Bulk_ESS = ess, Tail_ESS = ess, check.names = FALSE))

test_that("mlts parameter names become plain effects, in the right direction", {
  e <- dsem_effects(fake_dsem())
  expect_equal(e$Effect[e$Param == "phi(1)_12"], "Cross-lag rumination \u2192 mood")   # j at t-1 -> i at t
  expect_equal(e$Effect[e$Param == "phi(1)_21"], "Cross-lag mood \u2192 rumination")
  expect_equal(e$Effect[e$Param == "phi(1)_11"], "Autoregression mood")
  expect_equal(e$Effect[e$Param == "sigma_phi(1)_11"], "SD of autoregression mood")
  expect_false(any(grepl("^r_", e$Param)))
})

test_that("explain_dsem() refuses to read an unconverged run", {
  ok <- explain_dsem(fake_dsem())
  expect_match(ok[[1]]$title, "Converged")
  expect_true(any(startsWith(vapply(ok, `[[`, "", "title"), "\u03c6\u2081\u2082 = 0.200, 95% CrI [0.150, 0.250] (cross-lag rumination")))
  bad <- explain_dsem(fake_dsem(rhat = 1.05, ess = 40, divergent = 3))
  expect_equal(bad[[1]]$status, "attention")
  expect_match(bad[[1]]$detail, "3 divergent")
  # Before convergence no effect is tagged clear or unclear.
  expect_false(any(vapply(bad, function(f) !is.null(f$tag), NA)))
  expect_match(bad[[length(bad)]]$title, "provisional")
})

test_that("progress is read from Stan's output", {
  lines <- c("Chain 1: Iteration:  500 / 1000 [ 50%]", "Chain 2: Iteration: 250 / 1000 [ 25%]", "noise")
  expect_equal(dsem_progress(lines, chains = 2, iter = 1000), .375)
  expect_equal(dsem_progress(character(0), 2, 1000), 0)
  expect_equal(format_duration(90), "2 minutes")
})

test_that("diary readiness flags short series and missing entries", {
  d <- load_example("diary")$df
  out <- diary_readiness(d, "person", "day", c("mood", "rumination"))
  expect_match(out$people$title, "80 people")
  expect_equal(out$missing$status, "info")
  short <- d[d$day <= 8, ]
  expect_match(diary_readiness(short, "person", "day", "mood")$short$title, "short")
})

# ── Latent network ────────────────────────────────────────────────────────────

test_that("the latent network matches the CFA when nothing is pruned, and prunes indirect links", {
  d <- load_example("campus")$df; d$WEL4r <- reverse_item(d$WEL4r, 1, 5)
  scales <- list(Support = paste0("SUP", 1:4), Efficacy = paste0("EFF", 1:4),
                 Stress = paste0("STR", 1:4), Wellbeing = c(paste0("WEL", 1:3), "WEL4r"))
  fit <- suppressWarnings(fit_cfa(build_model_string(scales), d, unlist(scales), "WLSMV"))
  full <- latent_network(fit, d, scales, unlist(scales), prune = FALSE)
  expect_equal(full$matrix, -stats::cov2cor(solve(lavaan::lavInspect(fit, "cor.lv")[names(scales), names(scales)])) * (1 - diag(4)),
               ignore_attr = TRUE)
  skip_if_not_installed("psychonetrics")
  pruned <- latent_network(fit, d, scales, unlist(scales))
  expect_match(pruned$method, "pruned")
  expect_equal(pruned$matrix["Support", "Stress"], 0)          # their link runs through wellbeing
  expect_match(paste(vapply(explain_latent_network(pruned), `[[`, "", "title"), collapse = " "), "Pruned to zero")
})

# ── The page itself ───────────────────────────────────────────────────────────

test_that("the panel journey runs through the module server and is logged", {
  rv <- shiny::reactiveValues(df = panel(), decision_log = list(), lon = NULL, panel_result = NULL, panel_net = NULL, dsem_result = NULL)
  suppressWarnings(shiny::testServer(server_longitudinal, args = list(rv = rv), {
    session$setInputs(lon_shape = "panel", lon_series = c("stress"), confirm_lon_btn = 1)
    expect_null(rv$lon)                                          # one measure is not enough
    session$setInputs(lon_series = c("stress", "sleep"), confirm_lon_btn = 2)
    expect_equal(rv$lon$shape, "panel")
    session$setInputs(panel_stationary = TRUE, fit_panel_btn = 1)
    expect_null(rv$panel_result)                                 # the cross-lagged effects were not chosen yet
    session$setInputs(cross_stress__sleep = "both", fit_panel_btn = 2)
    expect_true(is_lav(rv$panel_result$riclpm))
    expect_setequal(rv$panel_result$cross, c("stress->sleep", "sleep->stress"))
    expect_match(as.character(output$panel_diagram_ui$html), "<svg")
    expect_true(all(c("Panel measures", "Panel model") %in% vapply(rv$decision_log, `[[`, "", "decision")))
  }))
})

test_that("diary settings are checked before they are accepted", {
  rv <- shiny::reactiveValues(df = load_example("diary")$df, decision_log = list(), lon = NULL, panel_result = NULL, panel_net = NULL, dsem_result = NULL)
  shiny::testServer(server_longitudinal, args = list(rv = rv), {
    session$setInputs(lon_shape = "diary", diary_id = "person", diary_time = "mood", diary_vars = "rumination", confirm_lon_btn = 1)
    expect_null(rv$lon)                                          # mood is not an order column
    session$setInputs(diary_time = "day", diary_vars = c("mood", "rumination"), confirm_lon_btn = 2)
    expect_equal(rv$lon[c("shape", "id", "time")], list(shape = "diary", id = "person", time = "day"))
  })
})


test_that("DSEM parameters are written in conventional notation, each with a definition", {
  expect_equal(dsem_symbol("phi(1)_12"), "\u03c6<sub>12</sub>")
  expect_equal(dsem_symbol("mu_2", html = FALSE), "\u03bc\u2082")
  expect_equal(dsem_symbol("sigma_mu_1"), "\u03c3<sub>\u03bc<sub>1</sub></sub>")
  expect_equal(dsem_symbol("sigma_1"), "\u03c3<sub>\u03b61</sub>")
  expect_equal(dsem_symbol("r.zeta_12", html = FALSE), "r(\u03b6\u2081, \u03b6\u2082)")
  expect_equal(dsem_symbol("r_mu_1.phi(1)_11", html = FALSE), "\u03c1(\u03bc\u2081, \u03c6\u2081\u2081)")
  # Every parameter name mlts can return has a type, and every type a definition.
  params <- c("mu_1", "phi(1)_11", "phi(1)_12", "sigma_1", "ln.sigma2_1", "r.zeta_12", "sigma_mu_1",
              "sigma_phi(1)_12", "sigma_ln.sigma2_1", "r_mu_1.mu_2")
  types <- vapply(params, dsem_param_type, "")
  expect_false(anyNA(types))
  expect_true(all(types %in% names(DSEM_PARAMETER_TYPES)))
  expect_true(all(vapply(DSEM_PARAMETER_TYPES, function(t) nzchar(t$def) && nzchar(t$plain) && t$level %in% c("Within", "Between"), NA)))
  # Fixed innovation SDs (mlts: sigma_k) are reported, not dropped.
  fake <- fake_dsem()
  fake$summary <- rbind(fake$summary, transform(fake$summary[1, ], Param = "sigma_1", Type = "Fixed effect"))
  e <- dsem_effects(fake)
  expect_equal(e$Effect[e$Param == "sigma_1"], "Innovation SD mood")
  expect_equal(dsem_effects(fake, correlations = TRUE)$Param, "r_mu_1.mu_2")
})

test_that("the user's parameter-level choices become the matching mlts model", {
  skip_if_not_installed("mlts")
  q <- 2
  # Presets give exactly the model the mlts shortcuts give.
  for (k in c("means", "dynamics", "full")) {
    args <- Filter(Negate(is.null), dsem_model_args(q, dsem_structure(q, k)))
    ours <- suppressMessages(do.call(mlts::mlts_model, args))
    ref <- suppressMessages(mlts::mlts_model(q = q, fix_dynamics = k == "means", fix_inno_vars = k != "full"))
    expect_identical(ours[c("Param", "isRandom")], ref[c("Param", "isRandom")], info = k)
    expect_equal(dsem_preset_of(q, dsem_structure(q, k)), k)
  }
  # An empty choice is character(0): Shiny would read NULL as "leave the boxes as they are".
  expect_identical(dsem_structure(q, "means")$random, character(0))
  # Custom: random autoregressions only, mood -> rumination omitted, innovations uncorrelated.
  s <- dsem_structure_clean(q, random = c("phi(1)_11", "phi(1)_22", "phi(1)_21"), zero = "phi(1)_21", independent = TRUE)
  expect_equal(s$random, c("phi(1)_11", "phi(1)_22"))                 # an omitted effect cannot be random
  expect_equal(dsem_preset_of(q, s), "custom")
  m <- suppressMessages(do.call(mlts::mlts_model, Filter(Negate(is.null), dsem_model_args(q, s))))
  expect_false("phi(1)_21" %in% m$Param)
  expect_false(any(grepl("^r\\.zeta", m$Param)))
  expect_equal(m$isRandom[match(c("phi(1)_11", "phi(1)_12", "phi(1)_22"), m$Param)], c(1, 0, 1))
  expect_equal(dsem_structure_label(list(vars = c("mood", "rumination"), structure = s)),
               "random \u03bc, \u03c6\u2081\u2081, \u03c6\u2082\u2082; \u03c6\u2082\u2081 = 0; uncorrelated innovations")
  spec <- dsem_job_spec(data.frame(p = 1, t = 1, a = 1, b = 1), "p", "t", c("a", "b"), "custom", "quick", s)
  expect_equal(spec$preset, "custom")
  expect_equal(spec$model_args$fixef_zero, "phi(1)_21")
  expect_match(paste(longitudinal_script(list(dsem_result = list(vars = c("a", "b"), structure = s, iter = 1000, chains = 2),
                                              lon = list(id = "p", time = "t"))), collapse = "\n"), 'fixef_zero = "phi(1)_21"', fixed = TRUE)
})

test_that("standardised cross-lags come from mlts, and old results without them still read", {
  res <- fake_dsem()
  res$std_within <- data.frame(Type = "Fixed effect", Param = c("phi(1)_11", "phi(1)_12", "phi(1)_21", "phi(1)_22"),
    Std.Est = c(.4, .25, .02, .3), SD = .02, `2.5%` = c(.36, .21, -.02, .26), `97.5%` = c(.44, .29, .06, .34), check.names = FALSE)
  s <- dsem_standardised(res)
  expect_equal(s$Param, c("phi(1)_12", "phi(1)_21"))                     # cross-lags only
  expect_equal(s$Effect[1], "Cross-lag rumination \u2192 mood")
  expect_equal(s$Upper[2], .06)
  expect_true(any(grepl("^Standardised cross-lagged", vapply(explain_dsem(res), `[[`, "", "title"))))
  expect_null(dsem_standardised(fake_dsem()))
})

test_that("whole-number order columns get a grid of 1, and skipped days are counted", {
  expect_equal(dsem_tinterval(c(1, 2, 4, NA)), 1)
  expect_null(dsem_tinterval(c(1.5, 2.25)))
  d <- data.frame(p = c("a", "a", "a", "b", "b"), day = c(1, 2, 5, 1, 2), y = 1:5)
  expect_equal(dsem_skipped(d, "p", "day"), 2L)                          # days 3 and 4 for person a
  r <- diary_readiness(d, "p", "day", "y")
  expect_match(r$skipped$title, "^2 skipped values")
  expect_match(r$icc$title, "ICC")
  spec <- dsem_job_spec(d, "p", "day", "y", "means", "quick")
  expect_equal(spec$tinterval, 1)
})

test_that("several prompts a day: days counted from 1, prompts run on, nights filled", {
  d <- data.frame(p = rep(c("a", "b"), each = 6), day = c(1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4),
                  beep = rep(1:3, 4), y = 1:12, trait = rep(c(2, 5), each = 6))
  b <- dsem_running_beep(d$p, d$day, d$beep)
  expect_true(b$restarts)
  expect_equal(b$day, rep(c(1, 1, 1, 2, 2, 2), 2))                       # person b starts on day 3
  expect_equal(b$beep, rep(1:6, 2))
  running <- dsem_running_beep(d$p, d$day, rep(1:6, 2) + 10)
  expect_false(running$restarts)
  expect_equal(running$beep, rep(1:6, 2))
  spec <- dsem_job_spec(d, "p", "beep", "y", "means", "quick", day = "day", overnight = 2)
  expect_true(spec$day); expect_equal(spec$overnight, 2L); expect_null(spec$tinterval); expect_equal(spec$beeps_per_day, 3)
  expect_equal(spec$data$time, rep(1:6, 2))
  r <- diary_readiness(d, "p", "beep", "y", day = "day", overnight = 2)
  expect_match(r$days$title, "Several prompts a day")
  expect_match(r$days$detail, "2 missing rows are added")
  expect_null(r$skipped)
  script <- paste(longitudinal_script(list(dsem_result = c(spec, list(vars = "y", iter = 1000, chains = 2)),
                                           lon = list(id = "p", time = "beep", day = "day"))), collapse = "\n")
  expect_match(script, "beep = \"beep_running\", days = \"day_index\", n_overnight_NAs = 2", fixed = TRUE)
  expect_match(script, "df$beep_running <- (df$day_index - 1) * 3 + df$beep", fixed = TRUE)
})

test_that("person-level variables are found, and become predictors or outcomes of the random effects", {
  d <- data.frame(p = rep(c("a", "b", "c", "d"), each = 3), t = rep(1:3, 4), y = 1:12, trait = rep(c(1, 2, 3, 4), each = 3),
                  same = 1, varies = c(1:11, NA))
  expect_equal(person_level_columns(d, "p", c("t", "y")), "trait")
  q <- 2; s <- dsem_structure(q, "means")
  a <- dsem_model_args(q, s, covariates = "trait", outcomes = "wb")
  expect_equal(a$ranef_pred, "trait"); expect_equal(a$out_pred, "wb")
  expect_null(dsem_model_args(q, s)$ranef_pred)
  expect_false(dsem_all_random(q, s))
  expect_true(dsem_all_random(q, dsem_structure(q, "full")))
  expect_false(dsem_all_random(q, dsem_structure_clean(q, dsem_structure(q, "full")$random, zero = "phi(1)_12")))
  spec <- dsem_job_spec(d, "p", "t", "y", "means", "quick", covariates = "trait")
  expect_true("trait" %in% names(spec$data))
  expect_equal(spec$model_args$ranef_pred, "trait")
})

test_that("predictors, outcomes, R\u00b2 and trace draws are named and explained", {
  types <- vapply(c("b_mu_1.ON.neuroticism", "b_phi(1)_11.ON.neuroticism", "b_ln.sigma2_1.ON.neuroticism",
                    "b_wellbeing.ON.mu_1", "b_wellbeing.ON.phi(1)_11", "alpha_wellbeing", "sigma_wellbeing"), dsem_param_type, "")
  expect_equal(unname(types), c("re_pred", "re_pred", "re_pred", "out_pred", "out_pred", "alpha_out", "sigma_out"))
  expect_true(all(types %in% names(DSEM_PARAMETER_TYPES)))
  expect_equal(dsem_symbol("b_phi(1)_11.ON.neuroticism"), "neuroticism \u2192 \u03c6<sub>11</sub>")
  expect_equal(dsem_symbol("b_wellbeing.ON.mu_1", html = FALSE), "\u03bc\u2081 \u2192 wellbeing")
  expect_equal(dsem_param_type("sigma_1"), "sigma")                      # innovation SD, not an outcome
  res <- fake_dsem()
  extra <- data.frame(Param = c("b_phi(1)_11.ON.neuroticism", "b_wellbeing.ON.phi(1)_11", "alpha_wellbeing", "sigma_wellbeing"),
                      Type = "RE prediction", mean = c(.05, -.3, .1, .9), `2.5%` = c(.01, -.5, -.1, .8), `97.5%` = c(.09, -.1, .3, 1),
                      sd = .02, Rhat = 1.001, Bulk_ESS = 900, Tail_ESS = 900, check.names = FALSE)
  res$summary <- rbind(res$summary, extra)
  e <- dsem_effects(res)
  expect_equal(e$Effect[e$Param == "b_phi(1)_11.ON.neuroticism"], "neuroticism \u2192 autoregression mood")
  expect_equal(e$Effect[e$Param == "b_wellbeing.ON.phi(1)_11"], "Autoregression mood \u2192 wellbeing")
  expect_equal(e$Effect[e$Param == "sigma_wellbeing"], "Residual SD wellbeing")
  res$r2_within <- data.frame(Variable = 1:2, Estimate = c(.19, .17), SD = .01, Lower = c(.17, .15), Upper = c(.21, .19),
                              PersonMin = c(.08, .11), PersonMax = c(.5, .24))
  titles <- vapply(explain_dsem(res), `[[`, "", "title")
  expect_true(any(grepl("^Within-person R\u00b2.*mood = \\.19", titles)))
  expect_true(any(grepl("^Person-level predictors of the random effects: neuroticism", titles)))
  expect_true(any(grepl("^Random effects predicting person-level outcomes", titles)))
  # Trace plots draw every chain of the chosen parameter.
  trace <- array(rnorm(200), c(50, 2, 2), dimnames = list(NULL, c("chain:1", "chain:2"), c("mu_1", "phi(1)_11")))
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  expect_silent(dsem_trace_plot(trace, "phi(1)_11", "Autoregression mood"))
})

# ── Growth curves ─────────────────────────────────────────────────────────────

test_that("a linear growth curve recovers a planted mean slope and slope variance", {
  set.seed(3)
  n <- 400; i <- rnorm(n, 3, 1); s <- rnorm(n, .5, .3)
  d <- as.data.frame(sapply(0:3, function(t) i + s * t + rnorm(n, 0, .4)))
  names(d) <- paste0("mood_t", 1:4)
  res <- fit_growth(d, list(mood = names(d)), "linear")
  gp <- growth_parameters(res)
  expect_lt(abs(gp$Estimate[gp$Parameter == "Mean slope"] - .5), .05)
  expect_lt(abs(gp$Estimate[gp$Parameter == "Variance slope"] - .09), .03)
  expect_match(explain_growth(res)$slope_mood$title, "^mood: mean slope = 0\\.[45][0-9]{2} \\(SE")
})

test_that("growth shapes are compared from no growth up, residual variances tested, and predictors of growth recovered", {
  set.seed(4)
  n <- 500; x <- rnorm(n); i <- rnorm(n, 3, 1) + .4 * x; s <- rnorm(n, .5, .3) + .2 * x
  d <- as.data.frame(sapply(0:3, function(t) i + s * t + rnorm(n, 0, .4)))
  names(d) <- paste0("mood_t", 1:4); d$x <- x
  res <- fit_growth(d, list(mood = paste0("mood_t", 1:4)), "free")
  expect_equal(res$shape_table$Shape, c("No growth (intercept only)", "Linear", "Free (latent basis)"))
  expect_lt(res$lrt_growth[["Pr(>Chisq)"]], .001)                 # there is growth
  expect_gt(utils::tail(as.data.frame(res$comparison), 1)[["Pr(>Chisq)"]], .01)   # and it is linear
  expect_gt(res$lrt_residuals[["Pr(>Chisq)"]], .01)              # equal residual variances planted
  f <- explain_growth(res)
  expect_match(f$shapes$title, "^Shape of change: No growth")
  cond <- fit_growth(d, list(mood = paste0("mood_t", 1:4)), "linear", covariates = "x")
  gp <- growth_parameters(cond)
  expect_lt(abs(gp$Estimate[gp$Parameter == "Slope on x"] - .2), .05)
  expect_lt(abs(gp$Estimate[gp$Parameter == "Intercept on x"] - .4), .1)
  expect_true("Intercept of the slope" %in% gp$Parameter)
  expect_match(build_growth_model(list(mood = paste0("mood_t", 1:4)), "linear", covariates = "x"), "s_mood ~ x", fixed = TRUE)
  expect_match(build_growth_model(list(mood = paste0("mood_t", 1:4)), "none"), "^i_mood =~ 1\\*mood_t1")
  pp <- build_growth_model(list(a = paste0("a", 1:3), b = paste0("b", 1:3)), "linear")
  expect_match(pp, "a2 ~~ b2", fixed = TRUE)                      # same-wave residual covariances
})

test_that("growth syntax follows the shape and time scores, and impossible models are refused", {
  s <- list(x = paste0("x", 1:4))
  expect_match(build_growth_model(s, "linear", c(0, 1, 2, 4)), "s_x =~ 0*x1 + 1*x2 + 2*x3 + 4*x4", fixed = TRUE)
  expect_match(build_growth_model(s, "quadratic"), "q_x =~ 0*x1 + 1*x2 + 4*x3 + 9*x4", fixed = TRUE)
  expect_match(build_growth_model(s, "free"), "s_x =~ 0*x1 + x2 + x3 + 1*x4", fixed = TRUE)
  expect_error(build_growth_model(list(x = c("a", "b")), "linear"), "at least three waves")
  expect_error(build_growth_model(list(x = c("a", "b", "c")), "quadratic"), "four or more|at least four")
})

test_that("the growth curve runs from the page for two measures, and is described in the Method section", {
  rv <- shiny::reactiveValues(df = load_example("panel")$df, decision_log = list(), specs = list(), latent_vars = list(),
                              lon = list(shape = "panel", series = list(stress = paste0("stress_t", 1:4), sleep = paste0("sleep_t", 1:4))),
                              panel_result = NULL, panel_net = NULL, dsem_result = NULL, growth_result = NULL)
  shiny::testServer(server_longitudinal, args = list(rv = rv), {
    session$setInputs(growth_measures = c("stress", "sleep"), growth_shape = "linear", growth_times = "0, 1, 2, 3",
                      growth_estimator = "MLR", growth_missing = "fiml", fit_growth_btn = 1)
    expect_true(is_lav(rv$growth_result$fit))
    expect_true(any(grepl("slope", growth_parameters(rv$growth_result)$Parameter)))
  })
  text <- methods_text(methods_sections(shiny::isolate(shiny::reactiveValuesToList(rv))))
  expect_match(text, "linear latent growth curve (Curran et al., 2010) for stress and sleep, estimated jointly", fixed = TRUE)
  expect_false(grepl(") (", text, fixed = TRUE))
  expect_match(paste(longitudinal_script(shiny::isolate(shiny::reactiveValuesToList(rv))), collapse = "\n"), "lavaan::growth(growth_model", fixed = TRUE)
})

# ── Scales measured at several waves ──
long_items_data <- function(n = 400, seed = 1) {
  pop <- paste("S1 =~ .7*s1_t1 + .7*s2_t1 + .6*s3_t1 + .7*s4_t1", "S2 =~ .7*s1_t2 + .7*s2_t2 + .6*s3_t2 + .7*s4_t2",
               "S3 =~ .7*s1_t3 + .7*s2_t3 + .6*s3_t3 + .7*s4_t3", "Q1 =~ .8*q1_t1 + .7*q2_t1 + .7*q3_t1",
               "Q2 =~ .8*q1_t2 + .7*q2_t2 + .7*q3_t2", "Q3 =~ .8*q1_t3 + .7*q2_t3 + .7*q3_t3",
               "S1 ~~ .6*S2 + .5*S3", "S2 ~~ .6*S3", "Q1 ~~ .5*Q2", "Q2 ~~ .5*Q3", sep = "\n")
  d <- lavaan::simulateData(pop, sample.nobs = n, standardized = TRUE, seed = seed); d$age <- stats::rnorm(n); d
}

test_that("wave columns are recognised before or after the item name, and item numbers are not waves", {
  wc <- wave_columns(c("SUP1", "INT1", "stress_t1", "T2_sleep3", "x.w3", "mood_wave12", "age"))
  expect_equal(wc$col, c("stress_t1", "T2_sleep3", "x.w3", "mood_wave12"))
  expect_equal(wc$item, c("stress", "sleep3", "x", "mood"))
  expect_equal(wc$wave, c(1L, 2L, 3L, 12L))
})

test_that("items measured at each wave form one scale per wave, matched across waves with residual covariances", {
  d <- long_items_data()
  g <- get_prefix_groups(d)
  expect_setequal(names(g$scale_groups), c("q_T1", "q_T2", "q_T3", "s_T1", "s_T2", "s_T3"))
  expect_equal(g$scale_groups$s_T2, paste0("s", 1:4, "_t2"))
  map <- longitudinal_scale_map(g$scale_groups)
  expect_setequal(names(map), c("q", "s"))
  expect_equal(map$s$items$s3, c("s3_t1", "s3_t2", "s3_t3"))
  covs <- longitudinal_residual_covs(g$scale_groups)
  expect_length(covs, 7 * 3)                                # 7 items, 3 pairs of waves each
  expect_true("s1_t1 ~~ s1_t3" %in% covs)
  expect_true(all(covs %in% strsplit(build_model_string(g$scale_groups), "\n")[[1]]))
  # a scale whose items differ at one wave is not matched
  lv <- g$scale_groups; lv$s_T3 <- lv$s_T3[-4]
  expect_equal(longitudinal_scale_map(lv)$s$waves, 1:2)       # wave 3 has other items, so it is left out
  rel <- run_reliability(d, g$scale_groups, "alpha")
  tab <- reliability_by_wave(rel, map)
  expect_equal(names(tab), c("Scale", "Wave 1", "Wave 2", "Wave 3"))
  expect_match(tab$`Wave 2`[tab$Scale == "s"], "^\u03b1 = \\.7")
})

test_that("invariance across waves holds for a scale simulated as invariant", {
  d <- long_items_data(500)
  map <- longitudinal_scale_map(get_prefix_groups(d)$scale_groups)
  inv <- run_longitudinal_invariance(map$s, d, character(0), "ML", "listwise")
  summ <- summarise_invariance(inv)
  expect_equal(summ$fit_table$df, c(39L, 45L, 51L, 59L))     # 4 items x 3 waves, residual covariances across waves
  expect_true(all(summ$diff_table$Overall == "Constraints supported"))
  expect_equal(inv$type, "longitudinal")
})

test_that("the cross-lagged effects are the ones chosen; autoregressive effects are always in", {
  s <- build_panel_model(SERIES, cross = "stress->sleep")
  expect_match(s, "c_stress_sleep*wstress1", fixed = TRUE)
  expect_false(grepl("c_sleep_stress", s, fixed = TRUE))
  expect_match(s, "a_sleep_sleep*wsleep1", fixed = TRUE)
  none <- build_panel_model(SERIES, cross = character(0))
  expect_false(grepl("c_", none, fixed = TRUE))
  res <- fit_panel_models(panel(), SERIES, cross = "stress->sleep")
  e <- panel_effects(res$riclpm, SERIES)
  expect_equal(e$From[e$Kind == "Cross-lagged"], "stress")
  expect_equal(res$cross, "stress->sleep")
})

test_that("the Data page asks for the study design and the number of waves", {
  rv <- shiny::reactiveValues(df = long_items_data(100), decision_log = list(), specs = list())
  shiny::testServer(server_data, args = list(rv = rv), {
    session$setInputs(design_type = "panel", design_waves = 3, confirm_design_btn = 1)
    expect_equal(rv$design, list(type = "panel", waves = 3L))
    expect_match(design_label(rv$design), "Panel data, 3 waves", fixed = TRUE)
  })
})
