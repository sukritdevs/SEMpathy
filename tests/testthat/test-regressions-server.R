# One test per defect found in the 2026-12-14 testing pass. Each states what used to
# happen; all use simulated data with a known answer.
# Split over three files (with helper-regressions.R) only so that they can run side by side.

test_that("the normality table renders (styling used the pre-rename column names)", {
  set.seed(1)
  rv <- shiny::reactiveValues(df = data.frame(a = rnorm(100), b = rnorm(100)), variable_labels = character(0),
                              latent_vars = list(), custom_lvs = list(), hidden_vars = character(0),
                              lv_expanded = character(0), totals_added = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(desc_vars = c("a", "b"), run_desc_btn = 1)
    expect_no_error(output$normality_table)
  })
})

test_that("a second 'Confirm Scales' keeps reverse-coded items reversed", {
  set.seed(1); f <- rnorm(300)
  item <- function(s = 1) as.integer(cut(s * .8 * f + rnorm(300, sd = .6), c(-Inf, -1, -.3, .3, 1, Inf)))
  d <- data.frame(q1 = item(), q2 = item(), q3 = item(), q4 = item(-1), q5r = item(-1))
  rv <- shiny::reactiveValues(df = d, df_original = d, latent_vars = list(), custom_lvs = list(),
                              hidden_vars = character(0), lv_expanded = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(reverse_q = rv$reverse_flagged$Item, confirm_scales_btn = 1)
    session$setInputs(confirm_reverse_btn = 1)
    expect_gt(stats::cor(rv$df$q1, rv$df$q4), 0)
    session$setInputs(reverse_q = as.character(rv$reverse_flagged$Item), confirm_scales_btn = 2)
    session$setInputs(confirm_reverse_btn = 2)
    expect_gt(stats::cor(rv$df$q1, rv$df$q4), 0)
  })
})

test_that("typed SEM paths are saved, and rebuilt for projects that lack them", {
  set.seed(1); f <- rnorm(200); g <- .5 * f + rnorm(200)
  d <- data.frame(replicate(3, f + rnorm(200)), replicate(3, g + rnorm(200))); names(d) <- paste0("v", 1:6)
  lv <- list(A = names(d)[1:3], B = names(d)[4:6])
  state <- function(...) shiny::reactiveValues(df = d, latent_vars = lv, ordinal_cols = character(0),
    estimator = "ML", missing_choice = "listwise", cfa_model = build_model_string(lv),
    sem_fit = NULL, sem_model = "", gui_paths = character(0), ...)

  rv <- state()
  shiny::testServer(server_sem, args = list(rv = rv), {
    session$setInputs(sem_paths = "B ~ A", fit_sem_btn = 1)
    expect_equal(rv$gui_paths, "B ~ A")   # was empty, so a restored project lost the box
  })

  old <- state()   # what restoring a project saved before this fix sets
  shiny::testServer(server_sem, args = list(rv = old), {
    session$flushReact()
    old$sem_model <- paste(c(old$cfa_model, "B ~ A"), collapse = "\n")
    old$sem_fit <- fit_sem_model(old$sem_model, d, character(0), "ML", "listwise")
    session$flushReact()
    expect_equal(old$gui_paths, "B ~ A")
  })
})

test_that("opening another scale card does not reset the edits in the first", {
  rv <- scale_state()
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(lv_toggle_q = 1)
    session$setInputs(lv_name_1 = "Anxiety", lv_items_1 = c("q1", "q2"))
    session$setInputs(lv_toggle_w = 1)
    html <- cards_html(output)
    expect_match(html, 'value="Anxiety"', fixed = TRUE)                   # was back to "q"
    expect_false(grepl('value="q3" checked', html, fixed = TRUE))        # was ticked again
  })
})

test_that("scale cards still open after a second upload (observers were registered twice)", {
  rv <- scale_state()
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    d <- rv$df; d$total <- 1; rv$df <- d; rv$df_original <- d
    session$flushReact()
    session$setInputs(lv_toggle_q = 1)
    expect_equal(rv$lv_expanded, "q")             # was empty: opened and closed at once
  })
})

test_that("computed scores are not detected as scales, so cards keep their own edits", {
  rv <- scale_state(totals_added = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(confirm_scales_btn = 1)
    session$setInputs(totals_type = "mean", compute_totals_btn = 1)
    session$setInputs(compute_totals_btn = 2)      # adds q_mean_1 beside q_mean
    session$setInputs(lv_name_2 = "Worry", confirm_scales_btn = 2)
    expect_equal(names(rv$latent_vars), c("q", "Worry"))
  })
})

test_that("reverse-coding ticks do not carry over to the next dataset", {
  rv <- scale_state()
  first <- shiny::isolate(rv$df); first$q3 <- 5L - first$q3    # q3 gets flagged
  shiny::isolate({ rv$df <- first; rv$df_original <- first })
  second <- shiny::isolate(rv$df); second$q3 <- 5L - second$q3  # same columns, nothing to flag
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(reverse_q = "q3")
    rv$df <- second; rv$df_original <- second; rv$reverse_flagged <- NULL   # a new upload
    session$flushReact()
    session$setInputs(confirm_scales_btn = 1)
    expect_length(rv$reversed_items, 0)     # q3 was reversed with no checkbox on screen
    expect_equal(rv$df$q3, second$q3)
  })
})

test_that("a second 'Confirm Scales' keeps computed scores that still hold", {
  rv <- scale_state(totals_added = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(confirm_scales_btn = 1)
    session$setInputs(totals_type = "mean", compute_totals_btn = 1)
    session$setInputs(confirm_scales_btn = 2)
    expect_true(all(c("q_mean", "w_mean") %in% names(rv$df)))   # were silently dropped
    session$setInputs(lv_name_1 = "Anxiety", confirm_scales_btn = 3)
    expect_false(any(c("q_mean", "w_mean") %in% names(rv$df)))  # stale: removed, and said so
    expect_length(rv$totals_added, 0)
  })
})

test_that("confirmed scale choices come back with a restored project", {
  rv <- scale_state()
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(lv_name_1 = "Anxiety", lv_items_1 = c("q1", "q2"), lv_include_2 = FALSE,
                      confirm_scales_btn = 1)
  })
  saved <- shiny::isolate(shiny::reactiveValuesToList(rv))
  restored <- do.call(shiny::reactiveValues, saved)   # new session, no card inputs yet
  shiny::testServer(server_scales, args = list(rv = restored), {
    session$setInputs(confirm_scales_btn = 1)
    expect_equal(restored$latent_vars, list(Anxiety = c("q1", "q2")))   # was q and w, all items
  })
})

test_that("a project saved without card choices keeps its factors on 'Confirm Scales'", {
  rv <- scale_state()
  shiny::isolate(rv$latent_vars <- list(Anxiety = c("q1", "q2")))   # w was excluded
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(confirm_scales_btn = 1)
    expect_equal(rv$latent_vars, list(Anxiety = c("q1", "q2")))
  })
})

test_that("Confirm Scales makes factor names valid and unique, and drops stale results", {
  set.seed(1)
  d <- as.data.frame(replicate(6, sample(1:5, 100, TRUE))); names(d) <- c(paste0("q", 1:3), paste0("w", 1:3))
  rv <- shiny::reactiveValues(df = d, df_original = d, latent_vars = list(), custom_lvs = list(),
                              hidden_vars = character(0), lv_expanded = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    rv$sem_fit <- "old"; rv$dim_compare <- list(1)
    session$setInputs(lv_name_1 = "My Anxiety", lv_name_2 = "My_Anxiety", confirm_scales_btn = 1)
    expect_equal(names(rv$latent_vars), c("My_Anxiety", "My_Anxiety_1"))
    expect_null(rv$sem_fit)
    expect_null(rv$dim_compare)
    rv$sem_fit <- "new"
    session$setInputs(confirm_scales_btn = 2)   # nothing changed, so results are kept
    expect_equal(rv$sem_fit, "new")
  })
})

test_that("the estimator chosen on Configure is the one the joint model is fitted with", {
  set.seed(1); f <- rnorm(200); g <- .5 * f + rnorm(200)
  d <- data.frame(replicate(3, f + rnorm(200)), replicate(3, g + rnorm(200))); names(d) <- paste0("v", 1:6)
  rv <- shiny::reactiveValues(df = d, latent_vars = list(A = names(d)[1:3], B = names(d)[4:6]),
                              ordinal_cols = character(0), estimator = "WLSMV", missing_choice = "pairwise",
                              factor_fits = list(), factor_extras = list(), cfa_model = "", cfa_extra = character(0),
                              hof_definitions = list(), factor_corr_settings = list(), factor_pair_settings = list())
  shiny::testServer(server_cfa, args = list(rv = rv), {
    session$setInputs(estimator_choice = "WLSMV", missing_choice = "pairwise", factor_structure = "correlated",
                      carry_to_joint_btn = 1)
    session$setInputs(estimator_choice = "ML")
    session$setInputs(cfa_syntax_edit = rv$cfa_model, fit_joint_btn = 1)
    expect_equal(lavaan::lavInspect(rv$cfa_fit, "options")$estimator, "ML")
  })
})
