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
    selectInput(id("item_names"), "Item names", choices = c("Short names" = "id", "Full labels" = "label"), selected = "id"),
    selectInput(id("labels"), "Edge labels", choices = c("Standardized" = "std", "Unstandardized" = "est",
      "Parameter names" = "name", "None" = "no"), selected = "std"),
    sliderInput(id("edge_size"), "Edge label size", min = 0.4, max = 1.4, value = 0.72, step = 0.05),
    sliderInput(id("edge_label_position"), "Edge label position (source → target)", min = 0, max = 1, value = 0.5, step = 0.05),
    sliderInput(id("edge_width"), "Edge/arrow thickness", min = 0.5, max = 3, value = 1, step = 0.1),
    sliderInput(id("arrow_size"), "Arrowhead size", min = 1, max = 5, value = 2, step = 0.5),
    sliderInput(id("curve"), "Path curvature", min = 0, max = 3, value = 1.5, step = 0.1),
    sliderInput(id("node_size"), "Observed node size", min = 2, max = 10, value = 6, step = 0.5),
    sliderInput(id("latent_size"), "Latent node size", min = 4, max = 14, value = 9, step = 0.5),
    selectInput(id("shape_man"), "Observed node shape", choices = c("Square" = "square", "Circle" = "circle",
      "Rectangle" = "rectangle", "Triangle" = "triangle"), selected = "square"),
    selectInput(id("shape_lat"), "Latent node shape", choices = c("Circle" = "circle", "Square" = "square",
      "Rectangle" = "rectangle", "Triangle" = "triangle"), selected = "circle"),
    sliderInput(id("label_length"), "Node label limit (0 = full)", min = 0, max = 60, value = 40, step = 2),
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
  rv$specs <- list()
}

# ── Changing a model because of a modification index ──────────────────────────
# The reason is asked for before anything changes, and goes into the method log.

describe_parameter <- function(parameter, labels = NULL) {
  parts <- strsplit(trimws(parameter), "\\s+")[[1]]
  if (length(parts) != 3) return(parameter)
  name <- function(x) paste0("\u201c", display_variable_labels(x, labels), "\u201d")
  if (parts[2] == "~~") sprintf("Let %s and %s share something that the model does not explain.", name(parts[1]), name(parts[3]))
  else sprintf("Let %s be predicted by %s.", name(parts[1]), name(parts[3]))
}

MI_REASONS <- c(
  "The wording or topic overlaps"                  = "Overlapping wording or topic",
  "Theory or earlier research predicts it"         = "Predicted by theory or earlier research",
  "Same method, format or position in the survey"  = "Shared method",
  "I have no reason, and will report it as exploratory" = "No prior reason; exploratory")

show_mi_modal <- function(session, mi, confirm_id, labels = NULL) {
  top <- mi[1, ]
  showModal(modalDialog(
    title = "Can you defend this change?",
    p(tags$strong(describe_parameter(top$Parameter, labels))),
    p(class = "hint", sprintf("In the model: %s. Expected improvement in chi-square: about %.1f.", top$Parameter, top$MI)),
    radioButtons(session$ns("mi_reason"), "What is your reason?", choices = MI_REASONS, selected = character(0), width = "100%"),
    textInput(session$ns("mi_note"), "Details for your write-up (optional)", width = "100%",
              placeholder = "e.g. Both items ask about employers"),
    footer = tagList(modalButton("Leave the model as it is"),
                     actionButton(session$ns(confirm_id), "Add it and refit", class = "btn-primary")),
    easyClose = TRUE))
}

# NULL (and a message) until a reason has been picked.
read_mi_reason <- function(input) {
  if (!length(input$mi_reason) || !nzchar(input$mi_reason)) {
    showNotification("Pick a reason first. \u201cI have no reason\u201d is an honest answer too.", type = "warning")
    return(NULL)
  }
  paste(c(input$mi_reason, if (nzchar(trimws(input$mi_note %||% ""))) trimws(input$mi_note)), collapse = ": ")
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

fit_row_ui <- function(fi, label = "", n = NA, modifications = 0L) {
  reading <- explain_fit(fi, n)
  num <- function(v) if (is.null(v) || is.na(v)) "\u2014" else sprintf("%.3f", v)
  level <- function(val, good, acceptable, higher = TRUE) {
    if (is.null(val) || is.na(val) || reading$status %in% c("SATURATED", "NOT CONVERGED")) return("none")
    if (!higher) { val <- -val; good <- -good; acceptable <- -acceptable }
    if (val >= good) "good" else if (val >= acceptable) "acceptable" else "poor"
  }
  metric <- function(name, value, target, lvl) div(class = paste0("fit-metric is-", lvl),
    span(class = "fit-metric-name", name), tags$strong(value), span(class = "fit-metric-target", target))
  th <- FIT_THRESHOLDS
  interval <- if (!is.null(fi$rmsea_lower) && !is.na(fi$rmsea_lower))
    sprintf("90%% CI %.3f to %.3f; ", fi$rmsea_lower, fi$rmsea_upper) else ""
  badge <- c(GOOD = "Good fit", ACCEPTABLE = "Acceptable fit", POOR = "Poor fit",
             SATURATED = "Saturated (df = 0)", `NOT CONVERGED` = "Not converged")[[reading$status]]
  div(class = "sem-fit-summary",
    div(class = "sem-fit-summary-head",
      span(class = paste("sem-fit-badge", gsub(" ", "-", tolower(reading$status))), badge),
      span(class = "sem-fit-headline", reading$headline),
      if (nzchar(label)) span(class = "sem-fit-label", label)),
    p(class = "sem-plain", reading$plain),
    div(class = "sem-fit-metrics",
      metric("CFI", num(fi$cfi), "aim for .95 or more", level(fi$cfi, th$cfi_good, th$cfi_acceptable)),
      metric("TLI", num(fi$tli), "aim for .95 or more", level(fi$tli, th$cfi_good, th$cfi_acceptable)),
      metric("RMSEA", num(fi$rmsea), paste0(interval, "aim for .06 or less"), level(fi$rmsea, th$rmsea_good, th$rmsea_acceptable, FALSE)),
      metric(fi$srmr_label %||% "SRMR", num(fi$srmr), "aim for .08 or less", level(fi$srmr, th$srmr_good, th$srmr_acceptable, FALSE))),
    apa_line(apa_fit(fi)),
    p(class = "sem-fit-action", reading$action),
    finding_list(Filter(Negate(is.null), list(overfit_check(fi, modifications)))),
    guide("What these indices mean",
      tags$ul(lapply(reading$points, tags$li)),
      p("The cutoffs come from simulations of particular models ", cite("hu_bentler", end = ""), " and do not generalise to every model ",
        cite("marsh", end = ";"), " model-specific dynamic cutoffs are an alternative ", cite("mcneish_dfi", end = "."),
        " RMSEA is unreliable when df is small ", cite("kenny_rmsea", end = ".")))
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
  saved$dsem_running <- NULL   # a background run does not survive a restart
  saved
}

# Single source of truth for the sidebar nav (label/icon/group/description) and
# the topbar context title, previously two separately hand-maintained
# structures inside app_shell_server.R's renderUI blocks (a nav_button() call
# per page, plus an entirely separate switch() for the context-bar title) that
# had to be kept in sync by hand whenever a page's identity changed.
NAV_PAGE_ORDER <- c("tab_home", "tab_power", "tab_data", "tab_scales", "tab_cfa", "tab_sem", "tab_moderation", "tab_longitudinal", "tab_export", "tab_trail", "tab_learn")
NAV_PAGES <- list(
  tab_home = list(
    group = NULL, label = "Overview", icon = "⌂",
    description = "Your project status and next steps",
    context_title = "Project overview",
    is_done = function(rv) TRUE
  ),
  tab_power = list(
    group = "PLAN", label = "Power & sample size", icon = "N",
    description = "How many people you need, for the model's fit and for particular paths",
    context_title = "Power and sample size",
    is_done = function(rv) !is.null(rv$power_rmsea) || !is.null(rv$power_params)
  ),
  tab_data = list(
    group = "PREPARE", label = "Data", icon = "1",
    description = "Import, inspect and confirm your data",
    context_title = "Prepare your data",
    is_done = function(rv) !is.null(rv$df)
  ),
  tab_scales = list(
    group = "PREPARE", label = "Scales", icon = "2",
    description = "Define latent variables and review reliability",
    context_title = "Define measures",
    is_done = function(rv) length(rv$latent_vars) > 0
  ),
  tab_cfa = list(
    group = "MODEL", label = "Measurement (CFA)", icon = "3",
    description = "Build and assess the measurement model",
    context_title = "Measurement model",
    is_done = function(rv) !is.null(rv$cfa_fit)
  ),
  tab_sem = list(
    group = "MODEL", label = "Structure (SEM)", icon = "4",
    description = "Specify direct paths and estimate mediation models",
    context_title = "Structural model",
    is_done = function(rv) !is.null(rv$sem_fit)
  ),
  tab_moderation = list(
    group = "MODEL", label = "Moderation", icon = "5",
    description = "Estimate latent and observed interaction effects",
    context_title = "Follow-up analyses",
    optional = TRUE,
    is_done = function(rv) !is.null(rv$modsem_result) || !is.null(rv$multipath_result)
  ),
  tab_longitudinal = list(
    group = "LONGITUDINAL", label = "Longitudinal models", icon = "\u21bb",
    description = "Panel data (RI-CLPM, panel networks) and diary data (DSEM)",
    context_title = "Longitudinal models", optional = TRUE,
    is_done = function(rv) !is.null(rv$panel_result) || !is.null(rv$growth_result) || !is.null(rv$panel_net) || !is.null(rv$dsem_result)
  ),
  tab_export = list(
    group = "WRITE UP", label = "Report", icon = "6",
    description = "Write up results and save analysis files",
    context_title = "Reports & export",
    is_done = function(rv) isTRUE(rv$exported)
  ),
  tab_trail = list(
    group = "WRITE UP", label = "Method log", icon = "\u2261",
    description = "Every choice you made, your reasons, and a reporting checklist",
    context_title = "Method log", reference = TRUE,
    is_done = function(rv) FALSE
  ),
  tab_learn = list(
    group = "LEARN", label = "Glossary & reading", icon = "?",
    description = "SEM terms in plain language, and what to read",
    context_title = "Learn", reference = TRUE,
    is_done = function(rv) FALSE
  )
)

# "done" | "stale" | "ready" | "locked", or "none" for reference pages.
nav_state <- function(rv, page) {
  entry <- NAV_PAGES[[page]]
  if (page == "tab_home" || isTRUE(entry$reference)) return("none")
  if (!isTRUE(app_flags(rv)[[paste0("open_", page)]])) return("locked")
  key <- c(tab_cfa = "cfa", tab_sem = "sem", tab_moderation = "moderation")[page]
  if (page == "tab_longitudinal" && isTRUE(rv$dsem_running)) return("ready")
  if (!is.na(key) && stale_analyses(rv)[[key]]) return("stale")
  if (isTRUE(entry$is_done(rv))) "done" else "ready"
}

MODSEM_DESC <- list(
  qml     = "Quasi-Maximum Likelihood: approximates the interaction distribution. Fast and suitable for most models.",
  lms     = "Latent Moderated Structural Equations: exact distribution-analytic estimation via Gauss-Hermite integration. More accurate than QML but notably slower.",
  ca      = "Constrained Approach: uses reliability-based equality constraints on product indicators. Assumes multivariate normality.",
  dblcent = "Double Mean-Centering: mean-centers both item indicators and their products, reducing multicollinearity with main effects.",
  uca     = "Unconstrained Approach: product indicator variances estimated freely; more flexible than CA but potentially less efficient.",
  rca     = "Reliability-Corrected Approach: corrects for measurement error using supplied reliability coefficients.",
  pind    = "Product Indicators (raw): simplest PI method using uncentered cross-products. Sensitive to multicollinearity."
)
