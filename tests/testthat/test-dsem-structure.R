# A real DSEM with a parameter-level structure the user chose, run as the app runs it.
# Checks that the choices reach mlts: the omitted cross-lag and the innovation correlation are
# absent, the fixed innovation SDs are reported, and the kept effects are still recovered.

test_that("a custom DSEM structure is estimated as chosen", {
  skip_if_not_installed("mlts")
  skip_if_not_installed("callr")
  s <- dsem_structure_clean(2, random = character(0), zero = "phi(1)_21", independent = TRUE)
  spec <- dsem_job_spec(load_example("diary")$df, "person", "day", c("mood", "rumination"), "custom", "quick", s)
  spec$iter <- 800
  runner <- run_dsem_job
  environment(runner) <- globalenv()
  job <- callr::r_bg(runner, args = list(spec = spec), stdout = tempfile(), stderr = "2>&1")
  job$wait(timeout = 600000)
  result <- job$get_result()
  e <- dsem_effects(result)
  expect_false("phi(1)_21" %in% e$Param)
  expect_false(any(e$Type == "r_zeta"))
  expect_equal(sort(e$Param[e$Type == "sigma"]), c("sigma_1", "sigma_2"))
  expect_lt(abs(e$Estimate[e$Param == "phi(1)_12"] - .20), .07)      # rumination -> mood, planted .20
  expect_lt(abs(e$Estimate[e$Param == "phi(1)_11"] - .35), .07)
  expect_match(dsem_structure_label(result), "\u03c6\u2082\u2081 = 0; uncorrelated innovations", fixed = TRUE)
})
