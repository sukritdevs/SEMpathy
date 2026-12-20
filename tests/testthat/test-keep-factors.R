# Defect found 2026-12-21: factors that take no part in a mediation chain or a moderated path
# stayed in the model with no paths, so they could relate to the outcome only through the
# predictors. On the campus practice data, adding the unused Stress factor moved the total
# effect of Support on Wellbeing from .60 to .76 and the indirect effect from .159 to .126.

campus <- function() {
  d <- load_example("campus")$df
  d$WEL4r <- reverse_item(d$WEL4r, 1, 5)
  d
}
FACTORS <- c("Support =~ SUP1 + SUP2 + SUP3 + SUP4", "Efficacy =~ EFF1 + EFF2 + EFF3 + EFF4",
             "Wellbeing =~ WEL1 + WEL2 + WEL3 + WEL4r", "Stress =~ STR1 + STR2 + STR3 + STR4")
CHAIN <- list(list(type = "simple", x = "Support", m = "Efficacy", y = "Wellbeing"))

test_that("mediation estimates do not change when an unrelated factor is in the CFA", {
  d <- campus()
  run <- function(model) suppressWarnings(run_mediation_sem(model, d, names(d)[1:16], "WLSMV", "pairwise", CHAIN, use_bootstrap = FALSE))
  alone <- run(paste(FACTORS[1:3], collapse = "\n"))
  with_stress <- run(paste(FACTORS, collapse = "\n"))
  expect_equal(with_stress$table$Estimate, alone$table$Estimate)
  expect_equal(with_stress$left_out, "Stress")
  expect_length(alone$left_out, 0)
})

test_that("keep_factors() keeps only the named factors and what belongs to them", {
  model <- paste(c(FACTORS, "SUP1 ~~ SUP2", "STR1 ~~ STR2", "Support ~~ 0*Stress"), collapse = "\n")
  out <- keep_factors(model, c("Support", "Efficacy"))
  expect_equal(strsplit(out, "\n")[[1]], c(FACTORS[1:2], "SUP1 ~~ SUP2"))
})

test_that("keep_factors() keeps the factors under a kept higher-order factor", {
  model <- paste(c(FACTORS, "Thriving =~ Efficacy + Wellbeing"), collapse = "\n")
  out <- strsplit(keep_factors(model, c("Thriving", "Support")), "\n")[[1]]
  expect_setequal(out, c(FACTORS[1:3], "Thriving =~ Efficacy + Wellbeing"))
})

test_that("keep_factors() copes with comments, semicolons and statements over two lines", {
  model <- "# my model\nSupport =~ SUP1 + SUP2 +\n  SUP3 + SUP4; Stress =~ STR1 + STR2 + STR3"
  expect_equal(keep_factors(model, "Support"), "Support =~ SUP1 + SUP2 + SUP3 + SUP4")
})

test_that("keep_factors() leaves the model alone when nothing can be dropped or it cannot parse", {
  model <- paste(FACTORS[1:2], collapse = "\n")
  expect_identical(keep_factors(model, c("Support", "Efficacy")), model)
  expect_identical(keep_factors("Support =~ (", "Support"), "Support =~ (")
})
