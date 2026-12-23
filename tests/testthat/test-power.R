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
