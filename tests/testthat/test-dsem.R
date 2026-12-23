# A real DSEM on the practice diary, run exactly as the app runs it: in a separate R process
# through callr, with the job function detached from SEMpathy (the child does not load it).
# About a minute with the fastest settings; the planted values are recovered.

test_that("DSEM recovers the diary's carry-over and spill-over, run as a background job", {
  skip_if_not_installed("mlts")
  skip_if_not_installed("callr")
  spec <- dsem_job_spec(load_example("diary")$df, "person", "day", c("mood", "rumination"), preset = "means", run = "quick")
  spec$iter <- 800
  runner <- run_dsem_job
  environment(runner) <- globalenv()
  log <- tempfile(fileext = ".log")
  job <- callr::r_bg(runner, args = list(spec = spec), stdout = log, stderr = "2>&1")
  job$wait(timeout = 600000)
  expect_false(job$is_alive())
  result <- job$get_result()
  expect_gt(dsem_progress(readLines(log, warn = FALSE), spec$chains, spec$iter), .9)

  e <- dsem_effects(result)
  estimate <- function(label) e$Estimate[e$Effect == label]
  expect_lt(abs(estimate("Autoregression mood") - .35), .07)
  expect_lt(abs(estimate("Cross-lag rumination \u2192 mood") - .20), .07)
  expect_lt(abs(estimate("Cross-lag mood \u2192 rumination") - 0), .07)
  expect_true(dsem_convergence(result)$rhat < 1.05)
  key <- example_answer_key(list(example_key = "diary", dsem_result = result))
  expect_true(all(abs(key$Yours - key$Planted) < .1))
  expect_match(paste(longitudinal_script(list(dsem_result = result, lon = list(id = "person", time = "day"))), collapse = "\n"),
               "mlts::mlts_fit", fixed = TRUE)
})

test_that("DSEM recovers the help-seeking reversal: more reaching out between people, less distress the next day within", {
  skip_if_not_installed("mlts")
  skip_if_not_installed("callr")
  d <- load_example("helpseeking")$df
  means <- stats::aggregate(cbind(distress, help_seeking) ~ person, d, mean)
  expect_gt(stats::cor(means$distress, means$help_seeking), .4)      # between people: positive
  spec <- dsem_job_spec(d, "person", "day", c("distress", "help_seeking"), preset = "means", run = "quick")
  spec$iter <- 800
  runner <- run_dsem_job
  environment(runner) <- globalenv()
  job <- callr::r_bg(runner, args = list(spec = spec))
  job$wait(timeout = 900000)
  expect_false(job$is_alive())
  result <- job$get_result()
  expect_true(dsem_convergence(result)$rhat < 1.05)
  key <- example_answer_key(list(example_key = "helpseeking", dsem_result = result))
  expect_true(all(abs(key$Yours - key$Planted) < .1), info = paste(round(key$Yours, 2), collapse = " "))
  e <- dsem_effects(result)
  expect_lt(e$Estimate[e$Effect == "Cross-lag help_seeking \u2192 distress"], 0)     # within: negative
  # Standardised within persons (mlts), the two cross-lags come out about the same size.
  std <- dsem_standardised(result)
  expect_equal(nrow(std), 2)
  expect_true(all(abs(std$Estimate) > .15 & abs(std$Estimate) < .35), info = paste(round(std$Estimate, 3), collapse = " "))
  expect_equal(result$tinterval, 1)
})

test_that("the within-person R\u00b2 matches the stationary VAR(1) it is computed from", {
  skip_if_not_installed("mlts")
  # One person-free check of the formula: for a univariate AR(1), R² = φ².
  set.seed(1)
  d <- do.call(rbind, lapply(1:30, function(i) { y <- as.numeric(stats::arima.sim(list(ar = .5), 60)); data.frame(id = i, t = 1:60, y = y) }))
  spec <- dsem_job_spec(d, "id", "t", "y", "means", list(chains = 2, iter = 600))
  result <- run_dsem_job(spec, r2 = dsem_within_r2)
  phi <- dsem_effects(result)$Estimate[dsem_effects(result)$Param == "phi(1)_11"]
  expect_lt(abs(result$r2_within$Estimate - phi^2), .03)
  expect_equal(dim(result$trace)[2], 2)
  expect_true("phi(1)_11" %in% dimnames(result$trace)[[3]])
})
