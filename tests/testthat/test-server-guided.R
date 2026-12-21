# The new interactions, driven through the real module servers with shiny::testServer().

campus_rv <- function(...) {
  imported <- load_example("campus")
  d <- imported$df
  d$WEL4r <- reverse_item(d$WEL4r, 1, 5)
  scales <- list(Support = paste0("SUP", 1:4), Efficacy = paste0("EFF", 1:4),
                 Stress = paste0("STR", 1:4), Wellbeing = c(paste0("WEL", 1:3), "WEL4r"))
  rv <- shiny::reactiveValues(df = d, df_original = d, variable_labels = imported$labels, ordinal_cols = names(d)[1:16],
    latent_vars = scales, custom_lvs = list(), hidden_vars = character(0), lv_expanded = character(0),
    missing_choice = "pairwise", orthogonal = FALSE, higher_order = FALSE,
    factor_fits = list(), factor_extras = list(), cfa_fit = NULL, cfa_extra = character(0),
    cfa_model = build_model_string(scales), hof_definitions = list(), factor_corr_settings = list(),
    factor_pair_settings = list(), removed_items = list(), decision_log = list(), specs = list(),
    sem_model = "", sem_fit = NULL, sem_extra = character(0), sem_model_history = list(), gui_paths = character(0),
    med_paths = list(), model_registry = list(), estimator = "WLSMV")
  for (name in names(list(...))) rv[[name]] <- list(...)[[name]]
  rv
}
labels_of <- function(rv) vapply(shiny::isolate(rv$decision_log), `[[`, "", "decision")

test_that("Fit every factor fits each scale on its own", {
  rv <- campus_rv()
  suppressWarnings(shiny::testServer(server_cfa, args = list(rv = rv), {
    session$setInputs(fit_all_factors_btn = 1)
    expect_setequal(names(rv$factor_fits), names(rv$latent_vars))
    expect_true(all(vapply(rv$factor_fits, function(x) is_lav(x$fit), NA)))
  }))
})

test_that("a refused estimator stops the fit with a message, and the recommendation fixes it", {
  rv <- campus_rv(estimator = "MLR")
  suppressWarnings(shiny::testServer(server_cfa, args = list(rv = rv), {
    session$setInputs(cfa_syntax_edit = rv$cfa_model, fit_joint_btn = 1)
    expect_null(rv$cfa_fit)
    session$setInputs(use_recommended_btn = 1)
    expect_equal(c(rv$estimator, rv$missing_choice), c("WLSMV", "pairwise"))
    session$setInputs(fit_joint_btn = 2)
    expect_true(is_lav(rv$cfa_fit))
    expect_false(stale_analyses(rv)[["cfa"]])
    expect_true(all(c("Estimator and missing data", "Measurement model") %in% labels_of(rv)))
    # Changing the settings afterwards makes the fit stale.
    rv$estimator <- "ULSMV"
    expect_true(stale_analyses(rv)[["cfa"]])
  }))
})

test_that("a suggested change needs a reason, is logged, and can be undone", {
  rv <- shiny::reactiveValues()
  d <- load_example("motivation")$df
  scales <- split(names(d), sub("[0-9]+$", "", names(d)))
  rv <- campus_rv()
  rv$df <- d; rv$df_original <- d; rv$ordinal_cols <- names(d); rv$latent_vars <- scales
  rv$cfa_model <- build_model_string(scales); rv$variable_labels <- load_example("motivation")$labels
  suppressWarnings(shiny::testServer(server_cfa, args = list(rv = rv), {
    session$setInputs(cfa_syntax_edit = rv$cfa_model, fit_joint_btn = 1)
    session$setInputs(run_mi_joint_btn = 1)
    session$setInputs(confirm_joint_mi_btn = 1)          # no reason picked: nothing changes
    expect_length(rv$cfa_extra, 0)
    session$setInputs(mi_reason = MI_REASONS[[1]], mi_note = "Both mention employers", confirm_joint_mi_btn = 2)
    expect_equal(rv$cfa_extra, "VAL3 ~~ VAL4")
    expect_match(rv$cfa_model, "VAL3 ~~ VAL4")
    entry <- Filter(function(e) e$decision == "Added VAL3 ~~ VAL4", rv$decision_log)[[1]]
    expect_true(entry$needs_reason)
    expect_match(entry$reason, "employers")
    session$setInputs(undo_mi_joint_btn = 1)
    expect_length(rv$cfa_extra, 0)
    expect_false(grepl("VAL3 ~~ VAL4", rv$cfa_model))
    expect_length(Filter(function(e) e$decision == "Added VAL3 ~~ VAL4" && !e$superseded, rv$decision_log), 0)
  }))
})

test_that("describe_parameter() turns syntax into a sentence", {
  expect_match(describe_parameter("a ~~ b", c(a = "Item A")), "Let \u201cItem A\u201d and \u201cb\u201d share")
  expect_match(describe_parameter("Y ~ X"), "predicted by")
  expect_equal(describe_parameter("weird"), "weird")
})

test_that("a structural fit is recorded, and SEM says when a factor is left unconnected", {
  rv <- campus_rv()
  rv$cfa_fit <- suppressWarnings(fit_cfa(rv$cfa_model, rv$df, rv$ordinal_cols, "WLSMV"))
  suppressWarnings(shiny::testServer(server_sem, args = list(rv = rv), {
    session$setInputs(sem_paths = "Efficacy ~ Support\nWellbeing ~ Efficacy", fit_sem_btn = 1)
    expect_true(is_lav(rv$sem_fit))
    expect_true("Structural model" %in% labels_of(rv))
    html <- as.character(output$sem_findings_ui$html)
    expect_match(html, "Factor without structural paths: Stress")
  }))
})

test_that("practice data loads through the data module with readable scale names", {
  rv <- shiny::reactiveValues(df = NULL, decision_log = list(), latent_vars = list(), load_example = NULL)
  shiny::testServer(server_data, args = list(rv = rv), {
    rv$load_example <- "campus"
    session$flushReact()
    expect_equal(nrow(rv$df), 420)
    expect_equal(rv$example_key, "campus")
    expect_equal(rv$scale_cards$SUP$name, "Support")
    expect_equal(rv$goto_page, "tab_data")
    expect_match(rv$decision_log[[1]]$choice, "practice dataset")
  })
})

test_that("a reason typed in the method log is saved", {
  rv <- shiny::reactiveValues(decision_log = list())
  shiny::isolate(log_decision(rv, "CFA", "Added a ~~ b", "MI", needs_reason = TRUE))
  shiny::testServer(server_trail, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(reason_1 = "Same stem")
    expect_equal(rv$decision_log[[1]]$reason, "Same stem")
    expect_match(as.character(output$checklist_ui$html), "Changes made after seeing the data")
  })
})

test_that("the page footer says why the next step is not available yet", {
  rv <- list(df = data.frame(a = 1), latent_vars = list(), decision_log = list(), specs = list(), exported = FALSE)
  footer <- as.character(step_footer(rv, "tab_scales"))
  expect_match(footer, "Confirm your scales first")
  expect_match(footer, "disabled")
  expect_match(as.character(step_footer(rv, "tab_data")), "btn-primary")   # Data is done, so Next is the main action
  expect_null(step_footer(rv, "tab_learn"))
  expect_equal(nav_state(rv, "tab_cfa"), "locked")
  expect_equal(nav_state(rv, "tab_learn"), "none")
})

test_that("saving over a different project is caught, saving the open one is not", {
  dir <- withr::local_tempdir()
  save_project_snapshot(list(df = data.frame(a = 1)), "Wave 1", dir)
  expect_true(project_name_taken("Wave 1", NULL, dir))
  expect_true(project_name_taken("Wave 1", "Wave 2", dir))
  expect_false(project_name_taken("Wave 1", "Wave 1", dir))
  expect_false(project_name_taken("Wave 3", NULL, dir))
})

test_that("the whole app starts, and practice data needs confirmation only over the user's own data", {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  suppressWarnings(shiny::testServer(app_server, {
    session$flushReact()                           # start-up, as in a browser, before any click
    session$setInputs(load_example = "workload")
    session$flushReact()
    expect_equal(rv$example_key, "workload")
    expect_true(app_flags(rv)$open_tab_scales)
    rv$example_key <- NULL                         # now it counts as the user's own data
    session$setInputs(load_example = "campus")
    expect_equal(nrow(rv$df), 500)                 # nothing replaced until confirmed
    session$setInputs(confirm_load_example = 1)
    session$flushReact()
    expect_equal(rv$example_key, "campus")
  }))
})
