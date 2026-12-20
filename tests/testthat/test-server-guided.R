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