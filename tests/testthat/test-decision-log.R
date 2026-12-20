# The method log and the reporting checklist (R/helpers_decision_log.R).

new_log <- function() shiny::reactiveValues(decision_log = list())
active <- function(rv) shiny::isolate(active_decisions(rv))

test_that("log_decision() records a choice once, and a new choice replaces the old one", {
  rv <- new_log()
  shiny::isolate({
    log_decision(rv, "CFA", "Estimator", "WLSMV")
    expect_false(log_decision(rv, "CFA", "Estimator", "WLSMV"))   # pressing Fit again is not a new decision
    expect_length(rv$decision_log, 1)
    log_decision(rv, "CFA", "Estimator", "MLR")
    expect_length(rv$decision_log, 2)
    expect_true(rv$decision_log[[1]]$superseded)
  })
  expect_equal(vapply(active(rv), `[[`, "", "choice"), "MLR")
})

test_that("a data-driven change needs a reason until one is written", {
  rv <- new_log()
  shiny::isolate({
    log_decision(rv, "CFA", "Added VAL3 ~~ VAL4", "Suggested by a modification index", needs_reason = TRUE)
    log_decision(rv, "Data", "Dataset", "file.csv")
    expect_length(unexplained_decisions(rv), 1)
    set_decision_reason(rv, rv$decision_log[[1]]$id, "  Both items mention employers  ")
    expect_length(unexplained_decisions(rv), 0)
    expect_equal(rv$decision_log[[1]]$reason, "Both items mention employers")
  })
})

test_that("an undone change leaves the method but stays in the trail", {
  rv <- new_log()
  shiny::isolate({
    log_decision(rv, "SEM", "Added A ~~ B", "MI", needs_reason = TRUE)
    retract_decision(rv, "SEM", "Added A ~~ B")
    expect_length(unexplained_decisions(rv), 0)
    expect_equal(decision_log_df(rv)$Status, "Replaced")
  })
})

test_that("decision_log_df() has one row per entry and works when empty", {
  expect_equal(nrow(shiny::isolate(decision_log_df(new_log()))), 0)
  rv <- new_log()
  shiny::isolate({ log_decision(rv, "Data", "Dataset", "x.csv"); log_decision(rv, "Scales", "Scales", "A (a1, a2)") })
  df <- shiny::isolate(decision_log_df(rv))
  expect_equal(df$Step, c("Data", "Scales"))
  expect_named(df, c("Time", "Step", "Decision", "Choice", "Reason", "Status"))
})

test_that("the checklist follows the analysis and points to where each item is done", {
  rv <- list(df = NULL, latent_vars = list(), decision_log = list(), model_registry = list(), specs = list())
  items <- reporting_checklist(rv)
  states <- setNames(vapply(items, `[[`, "", "state"), vapply(items, `[[`, "", "title"))
  expect_equal(states[["Sample size and missing answers"]], "todo")
  expect_equal(states[["Where the sample came from"]], "you")
  expect_true(all(vapply(Filter(function(i) i$state == "todo", items), function(i) i$page %in% names(NAV_PAGES), NA)))
  rv$df <- data.frame(a = c(1, NA)); rv$reliability_results <- data.frame(x = 1)
  rv$decision_log <- list(list(id = 1, step = "CFA", decision = "Added x", choice = "", reason = "", needs_reason = TRUE, superseded = FALSE))
  states <- setNames(vapply(reporting_checklist(rv), `[[`, "", "state"), vapply(reporting_checklist(rv), `[[`, "", "title"))
  expect_equal(states[["Sample size and missing answers"]], "done")
  expect_equal(states[["Changes made after seeing the data"]], "todo")
})
