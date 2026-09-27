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
    last_autosaved = NULL
  )


  server_env <- environment()
  projects_version <- reactiveVal(0L)
  registered_project_downloads <- character(0)

  app_shell_server(server_env)
  home_server(server_env)
  projects_server(server_env)

  server_data(server_env)
  server_scales(server_env)
  server_cfa(server_env)
  server_sem(server_env)
  server_moderation(server_env)
  server_dimensionality(server_env)
  server_export(server_env)
}
