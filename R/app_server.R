#' @include projects_server.R
NULL

app_server <- function(input, output, session) {

  rv <- reactiveValues(
    df                  = NULL,
    variable_labels     = character(0),
    ordinal_cols        = character(0),
    latent_vars         = list(),
    lv_parents          = list(),
    estimator           = "WLSMV",
    missing_choice      = "pairwise",
    orthogonal          = FALSE,
    higher_order        = FALSE,
    factor_fits         = list(),
    factor_extras       = list(),
    cfa_fit             = NULL,
    cfa_extra           = character(0),
    cfa_model           = "",
    sem_fit             = NULL,
    sem_model           = "",
    sem_extra           = character(0),
    sem_model_history   = list(),
    modsem_result       = NULL,
    reliability_results = NULL,
    simple_slopes       = NULL,
    jn_result           = NULL,
    gui_paths           = character(0),
    reverse_flagged     = NULL,
    # TRUE once 'Confirm Scales' has run, so the reverse-coding boxes keep the user's picks
    reverse_confirmed   = NULL,
    # Confirmed lowest/highest answer option of each reversed item
    reverse_ranges      = NULL,
    # What is missing from computed scale scores, shown under them
    totals_notes        = character(0),
    med_paths           = list(),
    med_result          = NULL,
    totals_added        = character(0),
    desc_result         = NULL,
    pearson_result      = NULL,
    spearman_result     = NULL,
    normality_result    = NULL,
    model_registry      = list(),
    multipath_result    = NULL,
    multipath_fits      = list(),
    mp_slopes           = NULL,
    mp_jn               = NULL,
    mp_diff_test        = NULL,
    mp_slope_path_obj   = NULL,
    removed_items       = list(),
    invariance_result   = NULL,
    # Feature 1: hidden variables in Scales tab
    hidden_vars         = character(0),
    # Manually-added custom latent variables (not derived from column-prefix scale
    # groups). Tracked separately so 'Confirm Scales' can preserve them instead of
    # wiping them out when it rebuilds latent_vars from auto-detected groups.
    custom_lvs          = list(),
    # Feature 2: multiple higher-order factors
    hof_definitions     = list(),
    # Feature 3: per-factor correlation settings
    factor_corr_settings = list(),
    # Feature 5: correlation hypotheses (kept for session restore compatibility)
    cor_hypotheses      = list(),
    # Accordion state: character vector of currently expanded factor names
    lv_expanded         = character(0),
    # What each scale card held at the last 'Confirm Scales', so a reopened project shows it
    scale_cards         = NULL,
    # Original unmodified data frame (for idempotent reverse coding)
    df_original         = NULL,
    # Dimensionality / model comparison (unidimensional vs correlated vs
    # second-order vs bifactor) results — see cfa_dimensionality tab
    dim_compare         = NULL,
    # Items reverse-coded on last 'Confirm Scales' (for the replication script export)
    reversed_items      = character(0),
    # Pairwise "do NOT correlate with" overrides for Per-Factor CFA (Feature 3
    # extension) — named list: factor name -> character vector of other factor
    # names it should be constrained orthogonal to
    factor_pair_settings = list(),
    project_name = NULL,
    last_autosaved = NULL,
    # One-shot cross-module page-navigation signal — see goto_page() in app_init.R.
    goto_page = NULL,
    # Method log (helpers_decision_log.R) and what each result was computed from
    # (record_spec() / stale_analyses() in helpers_guidance.R)
    decision_log = list(),
    specs = list(),
    # Key into EXAMPLES while a practice dataset is open; load_example is the one-shot request
    example_key = NULL,
    load_example = NULL,
    exported = FALSE,
    diagram_settings = list(),
    # Change over time (helpers_longitudinal.R): the confirmed data shape and its results
    lon = NULL,
    panel_result = NULL,
    panel_net = NULL,
    dsem_result = NULL,
    dsem_running = FALSE,
    latent_network = NULL
  )


  server_env <- environment()
  projects_version <- reactiveVal(0L)
  registered_project_downloads <- character(0)

  app_shell_server(server_env)
  home_server(server_env)
  projects_server(server_env)

  server_data("data", rv)
  server_scales("scales", rv)
  server_cfa("cfa", rv)  # also nests server_dimensionality("dim", rv) internally
  server_sem("sem", rv)
  server_moderation("moderation", rv)
  server_export("export", rv)
  server_trail("trail", rv)
  server_longitudinal("longitudinal", rv)
  server_power("power", rv)

  # Consumes goto_page(rv, "tab_x") signals from any module — the one place
  # allowed to touch the true top-level "main_tabs" tabsetPanel directly. See
  # the Phase C cross-module reference audit (Finding 1).
  observeEvent(rv$goto_page, {
    req(rv$goto_page)
    updateTabsetPanel(session, "main_tabs", selected = isolate(rv$goto_page))
    session$sendCustomMessage("scrollTop", list())
    rv$goto_page <- NULL
  }, ignoreInit = TRUE)
}
