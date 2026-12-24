# Power and sample size: the RMSEA tests against published values, the analytic test of one
# parameter against the simulation, and the page itself.

test_that("RMSEA-based sample sizes match MacCallum, Browne and Sugawara (1996) and semPower", {
  expect_equal(n_rmsea(40, .05, .08), 252)                 # test of close fit, df = 40, power .80 (their Table 4)
  skip_if_not_installed("semPower")
  sp <- suppressMessages(semPower::semPower.aPriori(effect = .05, effect.measure = "RMSEA", alpha = .05, power = .80, df = 40))
  expect_equal(n_rmsea(40, 0, .05), sp$requiredN)          # test of exact fit
  expect_gt(n_rmsea(40, .05, .01), 250)                    # not-close fit needs more people
  expect_lt(abs(power_rmsea(252, 40, .05, .08) - .80), .01)
  expect_true(is.na(n_rmsea(0, .05, .08)))
})

test_that("a population model is read, freed, and has one parameter fixed for the null model", {
  pop <- POWER_EXAMPLE
  pp <- population_params(pop)
  expect_equal(pp$value[pp$id == "F2 ~ F1"], .3)
  ana <- analysis_syntax(pop, fix0 = "F2 ~ F1")
  expect_true("F2 ~ 0*F1" %in% ana)
  expect_true("F1 =~ x1 + x2 + x3" %in% analysis_syntax(pop))
})

test_that("the analytic and the Monte Carlo power agree for a path of .30", {
  skip_if_not_installed("semPower")
  a <- power_parameter(POWER_EXAMPLE, "F2 ~ F1")
  expect_equal(a$df, 1)
  expect_gt(a$n, 120); expect_lt(a$n, 190)
  mc <- power_monte_carlo(POWER_EXAMPLE, a$n, reps = 200)
  expect_lt(abs(mc$power[mc$id == "F2 ~ F1"] - .80), .08)
  expect_lt(abs(mc$mean_estimate[mc$id == "F2 ~ F1"] - .30), .05)
})

test_that("a fitted model becomes a population model, indirect effect included", {
  d <- load_example("campus")$df
  m <- paste(build_model_string(list(Support = paste0("SUP", 1:4), Efficacy = paste0("EFF", 1:4))),
             "Efficacy ~ a*Support", "ind := a*1", sep = "\n")
  fit <- suppressWarnings(lavaan::sem(m, data = d))
  pop <- population_syntax(fit)
  expect_true(any(grepl("^Efficacy ~ 0\\.[0-9]+\\*Support$", pop)))
  expect_true("ind := a*1" %in% pop)
  pp <- population_params(pop)
  expect_equal(pp$value[pp$op == ":="], pp$value[pp$id == "Efficacy ~ Support"])
})

test_that("the power page calculates, logs and writes a Method sentence", {
  rv <- shiny::reactiveValues(decision_log = list(), specs = list(), sem_fit = NULL, cfa_fit = NULL, med_result = NULL)
  shiny::testServer(server_power, args = list(rv = rv), {
    session$setInputs(rmsea_test = "close", rmsea_df = 40, rmsea_alt = .08, rmsea_find = "n", rmsea_power = .8, rmsea_alpha = .05, run_rmsea_btn = 1)
    expect_equal(rv$power_rmsea$n, 252)
    session$setInputs(pop_syntax = paste(POWER_EXAMPLE, collapse = "\n"), power_params = "F2 ~ F1", power_method = "analytic",
                      param_find = "n", param_power = .8, param_alpha = .05, run_param_btn = 1)
    expect_equal(rv$power_params$method, "analytic")
  })
  text <- methods_text(methods_sections(shiny::isolate(shiny::reactiveValuesToList(rv))))
  expect_match(text, "RMSEA-based power analysis (MacCallum et al., 1996) for the test of close fit", fixed = TRUE)
  expect_match(text, "with semPower (Moshagen & Bader, 2024)", fixed = TRUE)
})

test_that("the replication script reproduces the power analyses", {
  pop <- POWER_EXAMPLE
  rv <- list(power_rmsea = list(test = "close", df = 40L, rmsea0 = .05, rmsea1 = .08, alpha = .05, find = "n", power = .8, n = 252L),
             power_params = list(method = "analytic", pop = pop, ids = "F2 ~ F1", alpha = .05, target = .8, n = NULL))
  s <- generate_replication_script(rv)
  expect_match(s, "Power and sample size", fixed = TRUE)
  expect_match(s, "semPower.powerLav(type = \"a-priori\"", fixed = TRUE)
  expect_match(s, "F2 ~ 0*F1", fixed = TRUE)
  # The RMSEA part, run on its own, finds the app's N (MacCallum et al., 1996, Table 4: 252).
  part <- sub("(?s).*(power_rmsea <- function.*?hi   # the smallest N[^\n]*).*", "\\1", s, perl = TRUE)
  e <- new.env(); eval(parse(text = part), envir = e)
  expect_equal(e$hi, 252)
  rv$power_params$method <- "montecarlo"; rv$power_params$ns <- c(80L, 120L); rv$power_params$reps <- 20L
  s <- generate_replication_script(rv)
  expect_match(s, "lavaan::simulateData(pop_data_model", fixed = TRUE)
  expect_match(s, "seq_len(20)", fixed = TRUE)
})

test_that("RMSEA power reproduces the published examples (Jak et al., 2021; Moshagen & Bader, 2024)", {
  expect_equal(round(power_rmsea(200, 15, .05, .08), 3), .378)   # close fit, Jak et al. Example 3
  expect_equal(n_rmsea(15, .05, .08), 551)
  expect_equal(round(power_rmsea(200, 85, .05, .01), 3), .816)   # not-close fit, Example 4
  expect_equal(n_rmsea(85, .05, .01), 195)
  expect_equal(round(power_rmsea(200, 7, 0, .08), 3), .555)      # exact fit
  expect_equal(n_rmsea(50, 0, .05), 243)                          # semPower paper, df = 50
})

test_that("the Monte Carlo reports bias, standard-error bias and coverage", {
  mc <- power_monte_carlo(POWER_EXAMPLE, 300, reps = 60)
  row <- mc[mc$id == "F2 ~ F1", ]
  expect_true(all(c("bias", "se_bias", "coverage") %in% names(mc)))
  expect_lt(abs(row$bias), .15); expect_gt(row$coverage, .8)
  expect_s3_class(mc_problems(mc, "F2 ~ F1"), "data.frame")
})

test_that("coverage above .98 is flagged and the chosen N is rerun with a second seed (Muthen & Muthen, 2002)", {
  fake <- data.frame(n = 100, id = "a", op = "~", population = .3, power = .9, mean_estimate = .3,
                     bias = 0, se_bias = 0, coverage = .995, converged = 1, reps = 100)
  expect_equal(nrow(mc_problems(fake, "a")), 1)
  fake$coverage <- .95
  expect_equal(nrow(mc_problems(fake, "a")), 0)
  s <- mc_second_seed(POWER_EXAMPLE, 300, "F2 ~ F1", reps = 40, alpha = .05, target = .5)
  expect_equal(s$seed, MC_SECOND_SEED); expect_equal(s$n, 300)
  expect_type(s$holds, "logical")
  first <- power_monte_carlo(POWER_EXAMPLE, 300, reps = 40)
  expect_false(identical(first$mean_estimate, s$mc$mean_estimate))
})
