# Runtime constants shared by the SEMpathy app and its page modules.
is_lav <- function(x) inherits(x, "lavaan")
`%||%`  <- function(a, b) if (!is.null(a)) a else b

# Add a row-number column so users can always sort back to original order
add_row_order <- function(df) cbind(`#` = seq_len(nrow(df)), df)

# Standard DT options with original-order column
dt_with_order <- function(df, ...) {
  datatable(add_row_order(df),
    options = list(dom = if (nrow(df) > 25) "ftip" else "t", pageLength = 25,
                   order = list(list(0, "asc"))),  # sort by # col by default
    rownames = FALSE, ...)
}

style_sig <- function(dt_obj, col_name = "Sig") {
  formatStyle(dt_obj, col_name,
    color      = styleEqual(c("***","**","*","✗","—"),
                             c("#1b5e20","#1b5e20","#1b5e20","#c62828","#aaaaaa")),
    fontWeight = "bold"
  )
}

diagram_settings_inputs <- function(ns, prefix) {
  id <- function(suffix) ns(paste0(prefix, "_diagram_", suffix))
  div(class = "diagram-settings-grid",
    selectInput(id("layout"), "Layout", choices = c("Tree" = "tree2", "Tree (classic)" = "tree",
      "Circle" = "circle", "Spring" = "spring"), selected = "tree2"),
    selectInput(id("style"), "Diagram style", choices = c("LISREL" = "lisrel", "RAM" = "ram"), selected = "lisrel"),
    selectInput(id("labels"), "Edge labels", choices = c("Standardized" = "std", "Unstandardized" = "est",
      "Parameter names" = "name", "None" = "no"), selected = "std"),
    sliderInput(id("edge_size"), "Edge label size", min = 0.4, max = 1.4, value = 0.72, step = 0.05),
    sliderInput(id("edge_label_position"), "Edge label position (source → target)", min = 0, max = 1, value = 0.5, step = 0.05),
    sliderInput(id("edge_width"), "Edge/arrow thickness", min = 0.5, max = 3, value = 1, step = 0.1),
    sliderInput(id("arrow_size"), "Arrowhead size", min = 1, max = 5, value = 2, step = 0.5),
    sliderInput(id("curve"), "Path curvature", min = 0, max = 3, value = 1.5, step = 0.1),
    sliderInput(id("node_size"), "Observed node size", min = 2, max = 10, value = 5, step = 0.5),
    sliderInput(id("latent_size"), "Latent node size", min = 4, max = 14, value = 9, step = 0.5),
    selectInput(id("shape_man"), "Observed node shape", choices = c("Square" = "square", "Circle" = "circle",
      "Rectangle" = "rectangle", "Triangle" = "triangle"), selected = "square"),
    selectInput(id("shape_lat"), "Latent node shape", choices = c("Circle" = "circle", "Square" = "square",
      "Rectangle" = "rectangle", "Triangle" = "triangle"), selected = "circle"),
    sliderInput(id("label_length"), "Node label limit (0 = full)", min = 0, max = 40, value = 24, step = 2),
    checkboxInput(id("residuals"), "Show residuals", FALSE),
    checkboxInput(id("intercepts"), "Show intercepts", FALSE),
    checkboxInput(id("fade"), "Fade weaker paths", FALSE)
  )
}

# One-shot cross-module page navigation signal: any module calls goto_page(rv, "tab_x")
# instead of reaching into the top-level session directly (which real Shiny modules
# can't do safely once namespaced). A single observer in app_server() consumes it.
goto_page <- function(rv, page) rv$goto_page <- page

# Pop up the reason when a fit came back but cannot be used.
warn_if_unusable <- function(fit) {
  problem <- fit_problem(fit)
  if (!is.null(problem)) showNotification(problem, type = "warning", duration = 30)
}

# Drop every fitted result that depends on the data or on the scale definitions.
reset_model_results <- function(rv, latent_vars) {
  for (nm in c("sem_fit", "med_result", "modsem_result", "simple_slopes", "jn_result",
               "multipath_result", "mp_slopes", "mp_jn", "mp_diff_test", "mp_slope_path_obj",
               "invariance_result", "dim_compare", "lrt_result")) rv[[nm]] <- NULL
  rv$sem_model <- ""; rv$sem_extra <- character(0); rv$sem_model_history <- list()
  rv$gui_paths <- character(0); rv$med_paths <- list(); rv$model_registry <- list()
  rv$multipath_fits <- list(); rv$cfa_extra <- character(0)
  rv$cfa_model <- build_model_string(latent_vars)
}

robust_zip <- function(file, out_dir) {
  all_files <- list.files(out_dir, full.names = TRUE)
  if (length(all_files) == 0) { writeLines("No files generated.", file); return() }
  zip_res <- tryCatch(utils::zip(file, files = all_files, flags = "-j"), error = function(e) e)
  failed <- inherits(zip_res, "error") || (is.numeric(zip_res) && length(zip_res) && any(zip_res != 0))
  if (failed) {
    if (requireNamespace("zip", quietly = TRUE)) zip::zipr(file, files = all_files)
    else stop(if (inherits(zip_res, "error")) zip_res$message else "ZIP creation failed.")
  }
}

fit_row_ui <- function(fi, label = "") {
  status <- evaluate_fit(fi)
  badge_col <- switch(status, GOOD = "#2e7d32", ACCEPTABLE = "#e65100", "#c62828")
  s <- function(v, f = "%.3f") if (is.na(v)) "—" else sprintf(f, v)
  rmsea_str <- if (!is.na(fi$rmsea_lower))
    sprintf("%.3f [%.3f-%.3f]", fi$rmsea, fi$rmsea_lower, fi$rmsea_upper) else s(fi$rmsea)
  chi_str <- if (!is.na(fi$chisq))
    sprintf("chi2(%.0f) = %.2f, p = %s", fi$df, fi$chisq,
            if (!is.na(fi$pvalue) && fi$pvalue < .001) "< .001" else s(fi$pvalue)) else "—"
  metric_col <- function(val, good_thresh, acc_thresh, higher_is_better = TRUE) {
    if (is.na(val)) return("#888888")
    if (higher_is_better) {
      if (val >= good_thresh) "#2e7d32" else if (val >= acc_thresh) "#e65100" else "#c62828"
    } else {
      if (val <= good_thresh) "#2e7d32" else if (val <= acc_thresh) "#e65100" else "#c62828"
    }
  }
  metric_span <- function(label, val_str, col) div(class = "fit-metric",
    style = sprintf("border-left:4px solid %s; padding:6px 10px; margin:2px 0;", col),
    tags$b(label), br(), span(style = sprintf("color:%s; font-weight:bold;", col), val_str))
  cfi_col <- metric_col(fi$cfi, .95, .90, TRUE)
  tli_col <- metric_col(fi$tli, .95, .90, TRUE)
  rmsea_col <- metric_col(fi$rmsea, .06, .08, FALSE)
  srmr_col <- metric_col(fi$srmr, .08, .10, FALSE)
  div(class = "sem-fit-summary",
    div(class = "sem-fit-summary-head",
      span(class = paste("sem-fit-badge", tolower(status)), status),
      if (nzchar(label)) tags$strong(label) else NULL,
      tags$small("Green = good · amber = acceptable · red = poor")),
    div(class = "sem-fit-metrics",
      metric_span("CFI", s(fi$cfi), cfi_col),
      metric_span("TLI", s(fi$tli), tli_col),
      metric_span("RMSEA · 90% CI", rmsea_str, rmsea_col),
      metric_span(fi$srmr_label, s(fi$srmr), srmr_col)),
    div(class = "sem-fit-detail", tags$b("Chi-square: "), chi_str),
    em(class = "hint", interpret_fit(fi))
  )
}

# Session-state snapshot shared by the Export tab's session-save buttons and by
# projects_server.R's named-project save/autosave. Takes rv explicitly (rather than
# closing over one module's own copy of it) so every caller gets identical behavior.
make_session_list <- function(rv, include_data = TRUE) {
  saved <- reactiveValuesToList(rv)
  if (!include_data) {
    saved$df <- NULL
    saved$df_original <- NULL
  }
  if (!is.null(saved$model_registry)) {
    saved$model_registry <- lapply(saved$model_registry, function(e) { e$fit <- NULL; e })
  }
  if (!is.null(saved$dim_compare)) saved$dim_compare$fits <- NULL
  saved
}

# Single source of truth for the sidebar nav (label/icon/group/description) and
# the topbar context title, previously two separately hand-maintained
# structures inside app_shell_server.R's renderUI blocks (a nav_button() call
# per page, plus an entirely separate switch() for the context-bar title) that
# had to be kept in sync by hand whenever a page's identity changed.
NAV_PAGE_ORDER <- c("tab_home", "tab_data", "tab_scales", "tab_cfa", "tab_sem", "tab_moderation", "tab_export", "tab_trail", "tab_learn")
NAV_PAGES <- list(
  tab_home = list(
    group = NULL, label = "Overview", icon = "⌂",
    description = "Your project status and next steps",
    context_title = "Project overview",
    is_done = function(rv) TRUE
  ),
  tab_data = list(
    group = "PREPARE", label = "Data", icon = "01",
    description = "Import, inspect and confirm your data",
    context_title = "Prepare your data",
    is_done = function(rv) !is.null(rv$df)
  ),
  tab_scales = list(
    group = "PREPARE", label = "Scales & reliability", icon = "02",
    description = "Define latent variables and review reliability",
    context_title = "Define measures",
    is_done = function(rv) length(rv$latent_vars) > 0
  ),
  tab_cfa = list(
    group = "MODEL", label = "Confirmatory factor analysis", icon = "03",
    description = "Build and assess the measurement model",
    context_title = "Measurement model",
    is_done = function(rv) !is.null(rv$cfa_fit)
  ),
  tab_sem = list(
    group = "MODEL", label = "Structural model", icon = "04",
    description = "Specify direct paths and estimate mediation models",
    context_title = "Structural model",
    is_done = function(rv) !is.null(rv$sem_fit)
  ),
  tab_moderation = list(
    group = "FOLLOW-UP", label = "Latent Moderation", icon = "05",
    description = "Estimate latent and observed interaction effects",
    context_title = "Follow-up analyses",
    is_done = function(rv) !is.null(rv$modsem_result) || !is.null(rv$med_result) || !is.null(rv$invariance_result)
  ),
  tab_export = list(
    group = "DELIVER", label = "Reports & export", icon = "06",
    description = "Write up results and save analysis files",
    context_title = "Reports & export",
    is_done = function(rv) !is.null(rv$sem_fit) || !is.null(rv$cfa_fit)
  )
)

MODSEM_DESC <- list(
  qml     = "Quasi-Maximum Likelihood: approximates the interaction distribution. Fast and suitable for most models.",
  lms     = "Latent Moderated Structural Equations: exact distribution-analytic estimation via Gauss-Hermite integration. More accurate than QML but notably slower.",
  ca      = "Constrained Approach: uses reliability-based equality constraints on product indicators. Assumes multivariate normality.",
  dblcent = "Double Mean-Centering: mean-centers both item indicators and their products, reducing multicollinearity with main effects.",
  uca     = "Unconstrained Approach: product indicator variances estimated freely; more flexible than CA but potentially less efficient.",
  rca     = "Reliability-Corrected Approach: corrects for measurement error using supplied reliability coefficients.",
  pind    = "Product Indicators (raw): simplest PI method using uncentered cross-products. Sensitive to multicollinearity."
)
