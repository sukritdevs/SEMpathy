# The practice datasets: they load through the same path as an upload, and the effects
# planted in data-raw/generate_examples.R come back out of the app's own functions.

test_that("every practice dataset loads with readable labels and detected scales", {
  for (key in names(Filter(function(e) is.null(e$track), EXAMPLES))) {
    imported <- load_example(key)
    expect_gt(nrow(imported$df), 300)
    expect_true(all(names(EXAMPLES[[key]]$labels) %in% names(imported$df)), info = key)
    expect_equal(unname(imported$labels[names(EXAMPLES[[key]]$labels)]), unname(EXAMPLES[[key]]$labels), info = key)
    groups <- get_prefix_groups(imported$df)$scale_groups
    expect_setequal(names(groups), names(EXAMPLES[[key]]$scales))
    # Scale names are used in lavaan syntax as they are.
    expect_equal(unname(lavaan_safe_name(EXAMPLES[[key]]$scales)), unname(EXAMPLES[[key]]$scales), info = key)
  }
  expect_error(load_example("nope"), "Unknown example")
})

test_that("the campus data flags its reverse-worded item and recovers its planted paths", {
  d <- load_example("campus")$df
  flagged <- check_reverse_coding(d, get_prefix_groups(d)$scale_groups)
  expect_equal(flagged$Item, "WEL4r")
  d$WEL4r <- reverse_item(d$WEL4r, 1, 5)
  scales <- list(Support = paste0("SUP", 1:4), Efficacy = paste0("EFF", 1:4),
                 Stress = paste0("STR", 1:4), Wellbeing = c(paste0("WEL", 1:3), "WEL4r"))
  model <- paste(build_model_string(scales), "Efficacy ~ Support", "Wellbeing ~ Support + Efficacy + Stress", sep = "\n")
  fit <- suppressWarnings(fit_sem_model(model, d, unlist(scales), "WLSMV"))
  key <- example_answer_key(list(example_key = "campus", sem_fit = fit))
  expect_true(all(abs(key$Yours - key$Planted) < .12), info = paste(round(key$Yours, 2), collapse = " "))
  expect_true(all(is.na(example_answer_key(list(example_key = "campus"))$Yours)))
  expect_null(example_answer_key(list()))
})

test_that("the motivation data hides one empty item and one near-duplicate pair", {
  d <- load_example("motivation")$df
  scales <- split(names(d), sub("[0-9]+$", "", names(d)))
  fit <- suppressWarnings(fit_cfa(build_model_string(scales), d, names(d), "WLSMV", "pairwise"))
  expect_match(explain_measurement(fit)$weak$detail, "INT4")
  expect_equal(get_within_factor_mi(fit, scales)$Parameter[1], "VAL3 ~~ VAL4")
})

test_that("the workload data is continuous, so MLR is recommended", {
  d <- load_example("workload")$df
  scales <- split(names(d), sub("[0-9]+$", "", names(d)))
  expect_length(intersect(names(d), names(detect_measurement_levels(d))[detect_measurement_levels(d) != "continuous"]), 0)
  expect_equal(recommend_settings(d, character(0), scales)$estimator, "MLR")
})
