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
  expect_match(out$longitudinal$title, "diary data")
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
  expect_match(ok[[1]]$title, "converged")
  expect_true(any(grepl("Spill-over rumination", vapply(ok, `[[`, "", "title"))))
  bad <- explain_dsem(fake_dsem(rhat = 1.05, ess = 40, divergent = 3))
  expect_equal(bad[[1]]$status, "attention")
  expect_match(bad[[1]]$detail, "3 divergent")
  # Before convergence no effect is tagged clear or unclear.
  expect_false(any(vapply(bad, function(f) identical(f$tag, "Clear") || identical(f$tag, "Unclear"), NA)))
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
  expect_match(paste(vapply(explain_latent_network(pruned), `[[`, "", "title"), collapse = " "), "no link")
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
    expect_true(is_lav(rv$panel_result$riclpm))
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

