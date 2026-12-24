#' @include app_init.R
#' @include server_dimensionality.R
NULL

server_cfa <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  # ── Tab 3 ─────────────────────────────────────────────────────────────────
  # NOTE ON DYNAMIC IDS: see the identical comment in server_scales.R — any id
  # built with paste0(...)/a literal string and passed to a NEW UI-generating
  # call inside a renderUI (or a conditionalPanel JS condition) is wrapped in
  # session$ns() here; every input[[...]]/input$... READ is left bare.

  output$hof_indicators_new_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput(session$ns("hof_indicators_new"), "First-order factors under HOF:",
                       choices = names(rv$latent_vars), selected = NULL)
  })

  observeEvent(input$add_hof_btn, {
    typed_nm <- trimws(input$hof_name_new %||% "")
    nm   <- lavaan_safe_name(typed_nm)
    inds <- input$hof_indicators_new %||% character(0)
    if (!nzchar(typed_nm)) { showNotification("Enter HOF name.", type = "warning"); return() }
    if (length(inds) < 2) { showNotification("Select >= 2 indicators.", type = "warning"); return() }
    if (!identical(nm, typed_nm)) showNotification(paste("Stored the factor as", nm, "for lavaan syntax."), type = "message")
    rv$hof_definitions <- Filter(function(h) h$name != nm, rv$hof_definitions)
    rv$hof_definitions <- c(rv$hof_definitions, list(list(name = nm, indicators = inds)))
    showNotification(paste("HOF added:", nm), type = "message")
  })

  output$hof_list_ui <- renderUI({
    hofs <- rv$hof_definitions
    if (length(hofs) == 0) return(p(class = "hint", "No HOFs defined yet."))
    tagList(lapply(seq_along(hofs), function(i) {
      h <- hofs[[i]]
      div(class = "result-card",
        fluidRow(
          column(8, tags$b(h$name), ": ",
                 tags$small(paste(display_variable_labels(h$indicators, rv$variable_labels), collapse = " + "))),
          column(4, actionButton(session$ns(paste0("remove_hof_", i)), "Remove",
                                 class = "btn-sm btn-outline-danger"))
        )
      )
    }))
  })

  observe({
    hofs <- rv$hof_definitions
    for (i in seq_along(hofs)) {
      local({
        idx <- i
        observeEvent(input[[paste0("remove_hof_", idx)]], {
          rv$hof_definitions <- rv$hof_definitions[-idx]
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
      })
    }
  })

  output$combine_scales_from_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput(session$ns("combine_from"), "Scales to merge:", names(rv$latent_vars), inline = TRUE)
  })

  observeEvent(input$combine_scales_btn, {
    from <- input$combine_from; typed_nm <- trimws(input$combined_factor_name)
    nm <- lavaan_safe_name(typed_nm)
    if (length(from) < 2 || nchar(typed_nm) == 0) {
      showNotification("Select >= 2 scales and provide a name.", type = "warning"); return()
    }
    if (!identical(nm, typed_nm)) showNotification(paste("Stored the factor as", nm, "for lavaan syntax."), type = "message")
    merged <- unique(unlist(rv$latent_vars[from]))
    lv     <- rv$latent_vars[!names(rv$latent_vars) %in% from]
    lv[[nm]] <- merged
    rv$latent_vars <- lv
    # If any merged-away scale was a manually-added custom LV, drop it from custom_lvs
    # too (and register the merged result there if it's not an auto-detected prefix)
    # so a later 'Confirm Scales' doesn't resurrect the old, now-merged-away variable.
    for (old_nm in from) rv$custom_lvs[[old_nm]] <- NULL
    if (!nm %in% names(scale_groups_r())) rv$custom_lvs[[nm]] <- merged
    showNotification(paste("Merged into", nm), type = "message")
  })

  output$per_factor_select_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("per_factor_choice"), NULL, choices = names(rv$latent_vars),
                selected = isolate(input$per_factor_choice))
  })

  output$per_factor_corr_ui <- renderUI({
    fac <- input$per_factor_choice
    req(fac)
    safe_id <- make.names(fac)
    cur     <- rv$factor_corr_settings[[fac]] %||% "correlated"
    other_factors <- setdiff(names(rv$latent_vars), fac)
    dont_correlate <- intersect(rv$factor_pair_settings[[fac]] %||% character(0), other_factors)
    correlate_with_default <- setdiff(other_factors, dont_correlate)

    tagList(
      radioButtons(session$ns(paste0("fcorr_", safe_id)),
        label = NULL,
        choices = c("Correlated (default)" = "correlated",
                    "Orthogonal to ALL other factors" = "orthogonal"),
        selected = cur, inline = TRUE),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'correlated'", session$ns(paste0("fcorr_", safe_id))),
        if (length(other_factors) > 0) tagList(
          tags$small(class = "hint",
            "Fine-tune: uncheck any factor this one should NOT correlate with — that pair will be",
            " constrained to 0 (unchecking on either factor's panel is enough)."),
          checkboxGroupInput(session$ns(paste0("fcorr_pairs_", safe_id)), NULL,
                             choices = other_factors, selected = correlate_with_default, inline = TRUE)
        ) else tags$small(class = "hint", "No other factors defined yet.")
      ),
      actionButton(session$ns("save_factor_corr_btn"), "Save correlation settings", class = "btn-sm btn-outline-secondary"),
      tags$p(class = "hint", style = "margin-top:4px;",
        "Only applies when the global Factor structure (Configure tab) is not set to 'Orthogonal' —",
        " that setting forces every factor orthogonal regardless of settings here.")
    )
  })

  observeEvent(input$save_factor_corr_btn, {
    fac <- input$per_factor_choice
    req(fac)
    safe_id <- make.names(fac)
    val <- input[[paste0("fcorr_", safe_id)]] %||% "correlated"
    rv$factor_corr_settings[[fac]] <- val

    if (val == "correlated") {
      other_factors  <- setdiff(names(rv$latent_vars), fac)
      checked        <- input[[paste0("fcorr_pairs_", safe_id)]] %||% character(0)
      dont_correlate <- setdiff(other_factors, checked)
      if (length(dont_correlate) > 0) rv$factor_pair_settings[[fac]] <- dont_correlate
      else rv$factor_pair_settings[[fac]] <- NULL
    } else {
      # Blanket orthogonal already covers every pair for this factor.
      rv$factor_pair_settings[[fac]] <- NULL
    }
    # If the joint CFA syntax has already been built at least once, re-sync it
    # immediately so this setting takes effect right away instead of silently
    # going stale until the user separately clicks "Sync from scales" / "Carry
    # to Joint CFA" (see build_full_cfa_model(), defined below).
    if (nzchar(rv$cfa_model %||% "")) {
      rv$cfa_model <- build_full_cfa_model()
      showNotification(paste(fac, "correlation settings saved — joint CFA syntax updated."), type = "message")
    } else {
      showNotification(paste(fac, "correlation settings saved. Click 'Sync from scales' or 'Carry to Joint CFA' to apply it to the model."), type = "message")
    }
  })

  output$remove_item_ui <- renderUI({
    fac <- input$per_factor_choice; req(fac)
    items   <- rv$latent_vars[[fac]]
    removed <- rv$removed_items[[fac]] %||% character(0)
    tagList(
      if (length(items) > 2) tagList(
        h6("Remove item:"),
        selectInput(session$ns("remove_item_choice"), NULL,
                    choices = variable_choice_map(items, rv$variable_labels)),
        actionButton(session$ns("remove_item_btn"), "Remove & Refit", class = "btn-outline-danger btn-sm btn-block")
      ) else tags$small(class = "hint", "Need > 2 items to allow removal."),
      if (length(removed) > 0) tagList(
        br(),
        h6("Re-add removed item:"),
        selectInput(session$ns("readd_item_choice"), NULL,
                    choices = variable_choice_map(removed, rv$variable_labels)),
        actionButton(session$ns("readd_item_btn"), "Re-add & Refit", class = "btn-outline-primary btn-sm btn-block")
      )
    )
  })

  observeEvent(input$readd_item_btn, {
    fac  <- input$per_factor_choice; req(fac)
    item <- input$readd_item_choice; req(item)
    rv$removed_items[[fac]] <- setdiff(rv$removed_items[[fac]] %||% character(0), item)
    rv$latent_vars[[fac]]   <- c(rv$latent_vars[[fac]], item)
    if (fac %in% names(rv$custom_lvs)) rv$custom_lvs[[fac]] <- rv$latent_vars[[fac]]
    items <- rv$latent_vars[[fac]]
    extra <- rv$factor_extras[[fac]] %||% character(0)
    mdl   <- paste(c(paste0(fac, " =~ ", paste(items, collapse = " + ")), extra), collapse = "\n")
    result <- fit_cfa(mdl, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice,
                      isTRUE(input$factor_structure == "orthogonal"))
    rv$factor_fits[[fac]] <- if (is_lav(result)) list(fit = result, model = mdl)
                             else list(error = result$error)
    retract_decision(rv, "CFA", paste("Removed item", item))
    showNotification(paste("Re-added", item, "to", fac), type = "message")
  })

  observeEvent(input$remove_item_btn, {
    fac  <- input$per_factor_choice; req(fac)
    item <- input$remove_item_choice; req(item)
    cur  <- rv$latent_vars[[fac]]
    if (length(cur) <= 2) {
      showNotification("Cannot remove: factor needs at least 2 items.", type = "warning"); return()
    }
    rv$removed_items[[fac]] <- c(rv$removed_items[[fac]] %||% character(0), item)
    rv$latent_vars[[fac]] <- setdiff(cur, item)
    if (fac %in% names(rv$custom_lvs)) rv$custom_lvs[[fac]] <- rv$latent_vars[[fac]]
    extra <- rv$factor_extras[[fac]] %||% character(0)
    extra <- extra[!grepl(paste0("\\b", item, "\\b"), extra)]
    rv$factor_extras[[fac]] <- extra
    items <- rv$latent_vars[[fac]]
    mdl   <- paste(c(paste0(fac, " =~ ", paste(items, collapse = " + ")), extra), collapse = "\n")
    result <- fit_cfa(mdl, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice,
                      isTRUE(input$factor_structure == "orthogonal"))
    rv$factor_fits[[fac]] <- if (is_lav(result)) list(fit = result, model = mdl)
                             else list(error = result$error)
    log_decision(rv, "CFA", paste("Removed item", item), paste("Taken out of", fac), needs_reason = TRUE)
    showNotification(paste("Removed", item, "and refitted", fac, "\u2013 note your reason in the method log."), type = "message", duration = 8)
  })

  observeEvent(input$fit_per_factor_btn, {
    req(rv$df, rv$latent_vars, input$per_factor_choice)
    if (!settings_ok()) return()
    result <- fit_factor(input$per_factor_choice)
    if (is_lav(result)) warn_if_unusable(result)
  })

  # ── Advice on settings ────────────────────────────────────────────────────
  output$settings_advice_ui <- renderUI({
    advice <- recommend_settings(rv$df, rv$ordinal_cols, rv$latent_vars)
    req(advice)
    using <- identical(rv$estimator, advice$estimator) && identical(rv$missing_choice, advice$missing)
    missing_name <- c(pairwise = "pairwise deletion", listwise = "listwise deletion", fiml = "FIML")[[advice$missing]]
    tagList(
      div(class = paste("sem-advice", if (using) "is-applied"),
        div(
          tags$strong(sprintf("Recommended: %s, %s%s", advice$estimator, missing_name, if (using) " (in use)" else "")),
          p(advice$reason, " ", cite(advice$refs)),
          if (!is.null(advice$plain)) p(class = "sem-plain", advice$plain),
          if (!is.null(advice$alternative)) p(class = "hint", advice$alternative)),
        if (!using) actionButton(session$ns("use_recommended_btn"), "Apply", class = "btn-outline-primary")),
      finding_list(list(settings_conflict(rv$estimator, rv$missing_choice, rv$df, rv$ordinal_cols, rv$latent_vars))))
  })
  observeEvent(input$use_recommended_btn, {
    advice <- recommend_settings(rv$df, rv$ordinal_cols, rv$latent_vars)
    req(advice)
    rv$estimator <- advice$estimator
    rv$missing_choice <- advice$missing
  })

  # Stops a fit that is bound to fail, and says why. TRUE when it is fine to go on.
  settings_ok <- function() {
    conflict <- settings_conflict(rv$estimator, rv$missing_choice, rv$df, rv$ordinal_cols, rv$latent_vars)
    if (is.null(conflict) || conflict$status != "attention") return(TRUE)
    showNotification(paste0(conflict$title, ". ", conflict$action), type = "error", duration = 15)
    updateTabsetPanel(session, "cfa_phase_tabs", selected = "cfa_configure")
    FALSE
  }

  # One factor on its own, with the changes made to it so far.
  fit_factor <- function(fac) {
    mdl <- paste(c(paste0(fac, " =~ ", paste(rv$latent_vars[[fac]], collapse = " + ")),
                   rv$factor_extras[[fac]] %||% character(0)), collapse = "\n")
    result <- fit_cfa(mdl, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice, isTRUE(rv$orthogonal))
    rv$factor_fits[[fac]] <- if (is_lav(result)) list(fit = result, model = mdl) else list(error = result$error)
    result
  }
  observeEvent(input$fit_all_factors_btn, {
    req(rv$df, length(rv$latent_vars) > 0)
    if (!settings_ok()) return()
    withProgress(message = "Fitting each factor", value = 0, for (fac in names(rv$latent_vars)) {
      incProgress(1 / length(rv$latent_vars), detail = fac)
      fit_factor(fac)
    })
  })

  output$per_factor_findings_ui <- renderUI({
    fac <- input$per_factor_choice; req(fac)
    fit <- rv$factor_fits[[fac]]$fit
    req(fit)
    finding_list(explain_measurement(fit, rv$variable_labels), "What to look at")
  })

  output$cfa_stale_ui <- renderUI(if (stale_analyses(rv)[["cfa"]]) stale_banner("the joint CFA"))

  output$per_factor_fit_ui <- renderUI({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data))        return(p(class = "hint", sprintf("%s has not been fitted yet.", fac)))
    if (!is.null(fi_data$error)) return(div(class = "alert alert-danger", fi_data$error))
    fit_row_ui(get_fit_indices(fi_data$fit), fac, lavaan::lavInspect(fi_data$fit, "nobs") |> sum(), length(rv$factor_extras[[fac]] %||% character(0)))
  })

  output$per_factor_loadings_table <- renderDT({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    req(fi_data$fit)
    param_dt(param_table(fi_data$fit, "=~", rv$variable_labels))
  })

  output$per_factor_rel_table <- renderDT({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data) || !is.null(fi_data$error))
      return(datatable(data.frame(Note = "Fit this factor first."), options = list(dom = "t"), rownames = FALSE))
    res <- get_model_implied_reliability(fi_data$fit)
    if (!is.null(res$error))
      return(datatable(data.frame(Note = res$error), options = list(dom = "t"), rownames = FALSE))
    note <- attr(res, "note")
    datatable(res, options = list(dom = "t", pageLength = 10), rownames = FALSE,
              caption = if (!is.null(note)) tags$caption(style = "caption-side: bottom;", note))
  })

  output$per_factor_mi_table <- renderDT({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data) || !is.null(fi_data$error)) return(datatable(data.frame()))
    lv_single <- list(); lv_single[[fac]] <- rv$latent_vars[[fac]]
    mi <- get_within_factor_mi(fi_data$fit, lv_single, rv$factor_extras[[fac]] %||% character(0))
    if (is.null(mi)) return(datatable(data.frame(Info = "No MI > threshold.")))
    dt_with_order(mi)
  })

  output$per_factor_mi_carry_ui <- renderUI({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data) || !is.null(fi_data$error)) return(NULL)
    lv_single <- list(); lv_single[[fac]] <- rv$latent_vars[[fac]]
    mi <- get_within_factor_mi(fi_data$fit, lv_single, rv$factor_extras[[fac]] %||% character(0))
    if (is.null(mi)) return(NULL)
    actionButton(session$ns("add_top_per_factor_mi"),
                 "Review the top suggestion", class = "btn-outline-primary")
  })

  top_factor_mi <- function(fac) {
    fit <- rv$factor_fits[[fac]]$fit
    if (is.null(fit)) return(NULL)
    get_within_factor_mi(fit, rv$latent_vars[fac], rv$factor_extras[[fac]] %||% character(0))
  }
  observeEvent(input$add_top_per_factor_mi, {
    fac <- input$per_factor_choice; req(fac)
    mi <- top_factor_mi(fac)
    req(mi)
    show_mi_modal(session, mi, "confirm_factor_mi_btn", rv$variable_labels)
  })
  observeEvent(input$confirm_factor_mi_btn, {
    fac <- input$per_factor_choice; req(fac)
    mi <- top_factor_mi(fac)
    reason <- read_mi_reason(input)
    req(mi, reason)
    removeModal()
    new_p <- mi$Parameter[1]
    rv$factor_extras[[fac]] <- c(rv$factor_extras[[fac]] %||% character(0), new_p)
    fit_factor(fac)
    log_decision(rv, "CFA", paste("Added", new_p), "Suggested by a modification index", reason, needs_reason = TRUE)
  })

  output$factor_overview_table <- renderDT({
    # req(rv$latent_vars) alone does NOT stop here for an empty list — isTruthy()
    # treats list() as truthy (any non-NULL list passes), so a confirmed-but-empty
    # latent_vars fell through to do.call(rbind, list()) -> NULL -> nrow(NULL) ->
    # seq_len(NULL), crashing with "argument must be coercible to non-negative
    # integer". Real bug, not a Phase C regression (this code was untouched by
    # the module conversion) — found via an automated end-to-end click-through.
    req(length(rv$latent_vars) > 0)
    rows <- lapply(names(rv$latent_vars), function(nm) {
      fi_data <- rv$factor_fits[[nm]]
      if (!is.null(fi_data) && is.null(fi_data$error)) {
        fi <- get_fit_indices(fi_data$fit)
        data.frame(Factor = nm, Items = length(rv$latent_vars[[nm]]),
                   CFI = round(fi$cfi, 3), RMSEA = round(fi$rmsea, 3),
                   Fit = c(GOOD = "Good", ACCEPTABLE = "Acceptable", POOR = "Poor", SATURATED = "Cannot be tested (3 items)",
                           `NOT CONVERGED` = "No solution")[[evaluate_fit(fi)]],
                   Changes = length(rv$factor_extras[[nm]] %||% character(0)),
                   stringsAsFactors = FALSE)
      } else {
        data.frame(Factor = nm, Items = length(rv$latent_vars[[nm]]),
                   CFI = NA, RMSEA = NA,
                   Fit = if (is.null(fi_data)) "Not fitted yet" else "Failed", Changes = length(rv$factor_extras[[nm]] %||% character(0)),
                   stringsAsFactors = FALSE)
      }
    })
    dt_with_order(do.call(rbind, rows))
  })

  # Shared by carry_to_joint_btn/sync_cfa_syntax_btn/run_mi_joint_btn — previously
  # each of the three duplicated this exact model-string assembly (measurement
  # lines + HOF lines + orthogonal constraints), and run_mi_joint_btn compounded
  # it into a real papercut: it re-appended every HOF line onto rv$cfa_model
  # (which already had them from a prior carry/sync), so each "Add Top MI
  # Suggestion" click left one more duplicate "HOF =~ ..." line in the syntax
  # shown to the user and included in exports. lavaan tolerates an exact
  # duplicate =~ line without erroring (verified empirically), so this was
  # never a crash — just visibly cluttered, growing syntax. One rebuild-from-
  # scratch helper means HOF/orthogonal lines appear exactly once regardless
  # of how many times any of the three buttons is clicked.
  build_full_cfa_model <- function() {
    mdl <- build_model_string(rv$latent_vars, rv$cfa_extra)
    for (hof_def in rv$hof_definitions) {
      mdl <- paste0(mdl, "\n", hof_def$name, " =~ ",
                    paste(hof_def$indicators, collapse = " + "))
    }
    # Feature 3: blanket + pairwise orthogonal constraints for per-factor settings
    orth_pairs <- get_orthogonal_pairs(names(rv$latent_vars), rv$factor_corr_settings,
                                       rv$factor_pair_settings)
    orth_lines <- build_orthogonal_lines(orth_pairs)
    if (length(orth_lines) > 0) mdl <- paste(c(mdl, orth_lines), collapse = "\n")
    mdl
  }

  # rv holds the Configure-tab choices for every later fit. Without this, changing the
  # estimator or missing-data option and clicking "Fit" silently used the previous one.
  observeEvent(input$estimator_choice, { rv$estimator <- input$estimator_choice }, ignoreInit = TRUE)
  observeEvent(input$missing_choice,   { rv$missing_choice <- input$missing_choice }, ignoreInit = TRUE)
  observeEvent(input$factor_structure, {
    rv$orthogonal   <- identical(input$factor_structure, "orthogonal")
    rv$higher_order <- identical(input$factor_structure, "higher_order")
  }, ignoreInit = TRUE)
  # ...and the reverse direction, for a restored project or session.
  observeEvent(rv$estimator, updateRadioButtons(session, "estimator_choice", selected = rv$estimator))
  observeEvent(rv$missing_choice, updateRadioButtons(session, "missing_choice", selected = rv$missing_choice))
  observeEvent(list(rv$orthogonal, rv$higher_order), {
    updateRadioButtons(session, "factor_structure", selected = if (isTRUE(rv$orthogonal)) "orthogonal"
                       else if (isTRUE(rv$higher_order)) "higher_order" else "correlated")
  }, ignoreInit = TRUE)

  observeEvent(input$carry_to_joint_btn, {
    req(rv$latent_vars)
    rv$estimator      <- input$estimator_choice %||% "WLSMV"
    rv$missing_choice <- input$missing_choice   %||% "pairwise"
    rv$orthogonal     <- isTRUE(input$factor_structure == "orthogonal")
    rv$higher_order   <- isTRUE(input$factor_structure == "higher_order")
    rv$cfa_extra      <- unlist(rv$factor_extras, use.names = FALSE) %||% character(0)
    rv$cfa_model      <- build_full_cfa_model()
    updateTabsetPanel(session, "cfa_phase_tabs", selected = "cfa_joint")
    showNotification("Modifications carried to joint model.", type = "message")
  })

  observeEvent(input$sync_cfa_syntax_btn, {
    req(rv$latent_vars)
    rv$cfa_model <- build_full_cfa_model()
    showNotification("Syntax synced from scale definitions.", type = "message")
  })

  record_cfa <- function() {
    record_spec(rv, "cfa")
    log_decision(rv, "CFA", "Estimator and missing data", paste(rv$estimator, "with", c(pairwise = "pairwise deletion", listwise = "listwise deletion", fiml = "FIML")[[rv$missing_choice]]))
    log_decision(rv, "CFA", "Measurement model", gsub("\n+", "; ", rv$cfa_model))
  }

  observeEvent(input$fit_joint_btn, {
    req(rv$df)
    if (!settings_ok()) return()
    mdl_txt <- trimws(input$cfa_syntax_edit %||% "")
    if (!nzchar(mdl_txt)) mdl_txt <- build_full_cfa_model()
    rv$cfa_model <- mdl_txt
    result <- fit_cfa(mdl_txt, rv$df, rv$ordinal_cols,
                      rv$estimator %||% "WLSMV", rv$missing_choice %||% "pairwise",
                      rv$orthogonal %||% FALSE)
    if (is_lav(result)) {
      rv$cfa_fit <- result
      record_cfa()
      warn_if_unusable(result)
    } else showNotification(paste("CFA error:", result$error), type = "error", duration = 20)
  })

  output$joint_fit_ui <- renderUI({
    req(rv$cfa_fit)
    fit_row_ui(get_fit_indices(rv$cfa_fit), "", sum(lavaan::lavInspect(rv$cfa_fit, "nobs")), length(rv$cfa_extra %||% character(0)))
  })
  observeEvent(input$latent_network_btn, {
    req(rv$cfa_fit)
    rv$latent_network <- withProgress(message = "Estimating the latent network", value = .4,
      latent_network(rv$cfa_fit, rv$df, rv$latent_vars, rv$ordinal_cols))
    log_decision(rv, "CFA", "Latent network", rv$latent_network$method)
  })
  # A new CFA makes the old network meaningless.
  observeEvent(rv$cfa_fit, rv$latent_network <- NULL, ignoreInit = TRUE)
  output$latent_network_plot <- renderPlot({
    req(rv$latent_network)
    m <- rv$latent_network$matrix
    qgraph::qgraph(m, layout = "circle", labels = rownames(m), posCol = "#33526B", negCol = "#A65A34",
                   edge.labels = TRUE, edge.label.cex = 1.2, vsize = 14, label.cex = 1.1, color = "#EFECF6",
                   border.color = "#5B6472", fade = FALSE, theme = "classic", maximum = max(.3, max(abs(m))))
  }, res = 100)
  output$latent_network_ui <- renderUI({
    req(rv$latent_network)
    tagList(p(class = "hint", rv$latent_network$method), finding_list(explain_latent_network(rv$latent_network)))
  })

  htmt_now <- reactive({ req(rv$cfa_fit, rv$df); htmt_matrix(rv$df, rv$latent_vars, rv$ordinal_cols) })
  output$htmt_table <- renderDT({
    m <- htmt_now(); req(m)
    shown <- round(m, 3); shown <- as.data.frame(shown); shown <- cbind(Factor = rownames(m), shown)
    datatable(shown, rownames = FALSE, options = list(dom = "t", ordering = FALSE), class = "display compact sem-param-table") |>
      formatStyle(colnames(m), color = styleInterval(c(.85, .90), c("inherit", "#8a4726", "#a3443f")))
  })
  output$htmt_findings_ui <- renderUI(finding_list(explain_htmt(htmt_now())))

  output$joint_findings_ui <- renderUI({
    req(rv$cfa_fit)
    finding_list(explain_measurement(rv$cfa_fit, rv$variable_labels), "What to look at")
  })

  output$joint_loadings_table <- renderDT({
    req(rv$cfa_fit)
    param_dt(param_table(rv$cfa_fit, "=~", rv$variable_labels))
  })
  output$joint_factor_cov_table <- renderDT({
    req(rv$cfa_fit)
    table <- param_table(rv$cfa_fit, "~~")
    lv <- lavaan::lavNames(rv$cfa_fit, "lv")
    req(table)
    keep <- vapply(strsplit(table$Parameter, " ~~ "), function(x) all(x %in% lv) && x[1] != x[2], NA)
    param_dt(table[keep, , drop = FALSE])
  })

  output$model_implied_rel_table <- renderDT({
    req(rv$cfa_fit)
    res <- get_model_implied_reliability(rv$cfa_fit)
    if (!is.null(res$error))
      return(datatable(data.frame(Note = res$error), options = list(dom = "t"), rownames = FALSE))
    note <- attr(res, "note")
    datatable(add_row_order(res),
              options = list(dom = "t", pageLength = 20,
                             order = list(list(0, "asc"))),
              rownames = FALSE,
              caption = if (!is.null(note)) tags$caption(style = "caption-side: bottom;", note))
  })

  output$joint_mi_table <- renderDT({
    req(rv$cfa_fit)
    mi <- get_within_factor_mi(rv$cfa_fit, rv$latent_vars, rv$cfa_extra)
    if (is.null(mi)) return(datatable(data.frame(Info = "No MI > threshold.")))
    dt_with_order(mi)
  })

  # Refit after adding or removing a suggested line. On failure nothing changes.
  refit_joint <- function(extra) {
    before <- list(extra = rv$cfa_extra, model = rv$cfa_model)
    rv$cfa_extra <- extra
    rv$cfa_model <- build_full_cfa_model()
    result <- fit_cfa(rv$cfa_model, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice, rv$orthogonal)
    if (!is_lav(result)) {
      rv$cfa_extra <- before$extra; rv$cfa_model <- before$model
      showNotification(paste("The model was left as it was:", result$error), type = "error", duration = 20)
      return(FALSE)
    }
    rv$cfa_fit <- result
    record_cfa()
    warn_if_unusable(result)
    TRUE
  }
  observeEvent(input$run_mi_joint_btn, {
    req(rv$cfa_fit)
    mi <- get_within_factor_mi(rv$cfa_fit, rv$latent_vars, rv$cfa_extra)
    if (is.null(mi)) { showNotification("No change would improve the model noticeably.", type = "message"); return() }
    show_mi_modal(session, mi, "confirm_joint_mi_btn", rv$variable_labels)
  })
  observeEvent(input$confirm_joint_mi_btn, {
    req(rv$cfa_fit, rv$df)
    mi <- get_within_factor_mi(rv$cfa_fit, rv$latent_vars, rv$cfa_extra)
    reason <- read_mi_reason(input)
    req(mi, reason)
    removeModal()
    new_p <- mi$Parameter[1]
    if (refit_joint(c(rv$cfa_extra, new_p)))
      log_decision(rv, "CFA", paste("Added", new_p), "Suggested by a modification index", reason, needs_reason = TRUE)
  })
  observeEvent(input$undo_mi_joint_btn, {
    req(rv$cfa_fit, rv$df)
    if (!length(rv$cfa_extra)) { showNotification("No suggested change has been added to this model.", type = "message"); return() }
    last <- utils::tail(rv$cfa_extra, 1)
    if (refit_joint(utils::head(rv$cfa_extra, -1))) {
      # Otherwise "Combine into the joint model" would bring it back.
      rv$factor_extras <- lapply(rv$factor_extras, setdiff, last)
      retract_decision(rv, "CFA", paste("Added", last))
      showNotification(paste("Removed", last), type = "message")
    }
  })

  # Exports read these, so a downloaded diagram looks like the one on screen.
  observe({
    settings <- diagram_settings_from_input(input, "cfa")
    isolate(rv$diagram_settings <- utils::modifyList(rv$diagram_settings %||% list(), list(cfa = settings)))
  })

  output$cfa_path_diagram <- renderPlot({
    req(rv$cfa_fit)
    tryCatch(draw_sem_diagram(rv$cfa_fit, diagram_settings_from_input(input, "cfa"),
                             rv$variable_labels), error = function(e) {
      plot.new(); text(0.5, 0.5, paste("Diagram error:", e$message), cex = 0.9)
    })
  }, height = 680, res = 100)

  cfa_download_handler <- function(file) {
    req(rv$cfa_fit)
    tryCatch({
      out_dir <- generate_cfa_output_dir(rv$cfa_fit, rv$latent_vars, rv$cfa_extra,
                                          rv$estimator, rv$missing_choice,
                                          diagram_settings_from_input(input, "cfa"),
                                          rv$variable_labels)
      robust_zip(file, out_dir)
    }, error = function(e) {
      showNotification(paste("CFA export error:", e$message), type = "error", duration = 20)
      stop(e)
    })
  }

  output$download_cfa_results <- downloadHandler(
    filename = function() paste0("cfa_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = cfa_download_handler
  )

  output$download_cfa_zip <- downloadHandler(
    filename = function() paste0("cfa_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = cfa_download_handler
  )

  # This button lives on mod_cfa.R's "Configure" tab and targets mod_cfa.R's own
  # "cfa_phase_tabs" pill-set — same module both sides, so a direct
  # updateTabsetPanel() is fine (moved here from server_data.R, which had no
  # legitimate reason to own it; see the Phase C cross-module reference audit).
  observeEvent(input$goto_perfactor_btn, {
    updateTabsetPanel(session, "cfa_phase_tabs", selected = "cfa_per_factor")
    session$sendCustomMessage("scrollTop", list())
  })

  # Reactively mirror shared rv state into this module's own UI, instead of letting
  # OTHER files (server_data.R's upload/restore handlers, projects_server.R's
  # project-open/autosave-restore) reach in and push these inputs directly — the
  # latter breaks the moment this module is namespaced, since an outside caller's
  # session can no longer see a module's own inputs.
  observeEvent(list(rv$df, rv$variable_labels), {
    req(rv$df)
    updateSelectInput(session, "cfa_inv_group_var",
                      choices = variable_choice_map(names(rv$df), rv$variable_labels))
  }, ignoreInit = TRUE)

  observeEvent(rv$cfa_model, {
    updateTextAreaInput(session, "cfa_syntax_edit", value = rv$cfa_model %||% "")
  }, ignoreInit = TRUE)

  # ── Measurement Invariance — CFA level ────────────────────────────────────
  # Relocated from server_moderation.R: every input/output below is declared in
  # mod_cfa.R's "④ Invariance" tab, not mod_moderation.R — it only ever worked
  # because every server_X.R file shared one flat environment. See the Phase C
  # cross-module reference audit (Finding 0).

  output$cfa_inv_factor_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("cfa_inv_factor_choice"), "Factor to test:",
                choices = names(rv$latent_vars), selected = isolate(input$cfa_inv_factor_choice))
  })

  # Helper: build invariance DTs with yellow for failed/problematic rows
  render_cfa_inv_fit_dt <- function(fit_tbl) {
    fit_tbl <- inv_display_table(fit_tbl)
    dt <- datatable(fit_tbl, options = list(dom = "t", pageLength = 6, ordering = FALSE,
                    columnDefs = list(list(className = "dt-right", targets = 1:7))), rownames = FALSE)
    if ("Status" %in% names(fit_tbl)) {
      dt <- formatStyle(dt, "Status",
        backgroundColor = styleEqual(c("FAILED"), c("#fff3cd")),
        fontWeight      = styleEqual(c("FAILED"), c("bold")))
    }
    dt
  }
  render_cfa_inv_diff_dt <- function(diff_tbl) {
    diff_tbl <- inv_display_table(diff_tbl)
    dt <- datatable(diff_tbl, options = list(dom = "t", pageLength = 4, scrollX = TRUE, ordering = FALSE),
                    rownames = FALSE)
    color_verdict_col <- function(dt, col) {
      if (!col %in% names(diff_tbl)) return(dt)
      vals <- diff_tbl[[col]]
      fail_v <- unique(vals[grepl("FAIL", vals)])
      pass_v <- unique(vals[grepl("PASS", vals)])
      cant_v <- unique(vals[grepl("Cannot|—", vals)])
      all_v  <- c(fail_v, pass_v, cant_v)
      cols_v <- c(rep("#c62828", length(fail_v)), rep("#2e7d32", length(pass_v)),
                  rep("#888888", length(cant_v)))
      if (length(all_v) > 0)
        dt <- formatStyle(dt, col, color = styleEqual(all_v, cols_v), fontWeight = "bold")
      dt
    }
    dt <- color_verdict_col(dt, "CFI verdict")
    dt <- color_verdict_col(dt, "RMSEA verdict")
    dt <- color_verdict_col(dt, "Overall")
    # Chi-sq verdict in orange (informational, N-sensitive)
    if ("χ² verdict" %in% names(diff_tbl)) {
      fail_v <- unique(diff_tbl[["χ² verdict"]][grepl("FAIL", diff_tbl[["χ² verdict"]])])
      if (length(fail_v) > 0)
        dt <- formatStyle(dt, "χ² verdict",
                          color = styleEqual(fail_v, rep("#e65100", length(fail_v))),
                          fontWeight = "bold")
    }
    dt
  }

  long_map <- reactive(longitudinal_scale_map(rv$latent_vars %||% list()))
  output$cfa_inv_across_ui <- renderUI({
    if (!length(long_map())) return(NULL)
    radioButtons(session$ns("cfa_inv_across"), "Compare", c("Groups of people" = "groups", "Waves (the same scale over time)" = "waves"),
                 isolate(input$cfa_inv_across) %||% (if (identical(rv$design$type, "panel")) "waves" else "groups"))
  })
  output$cfa_inv_scale_ui <- renderUI({
    m <- long_map(); req(length(m))
    selectInput(session$ns("cfa_inv_scale"), "Scale", stats::setNames(names(m), sprintf("%s (waves %s)", names(m), vapply(m, function(x) paste(x$waves, collapse = ", "), ""))))
  })
  observeEvent(input$run_cfa_inv_btn, {
    req(rv$df)
    if (identical(input$cfa_inv_across, "waves") && length(long_map())) {
      stem <- input$cfa_inv_scale %||% names(long_map())[1]
      entry <- long_map()[[stem]]; req(entry)
      inv <- withProgress(message = sprintf("Testing invariance of %s across waves", stem), value = .3,
        run_longitudinal_invariance(entry, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice))
      summ <- summarise_invariance(inv)
      for (nm in names(summ$step_errors)) showNotification(sprintf("Invariance step '%s' failed: %s", nm, summ$step_errors[[nm]]), type = "warning", duration = 20)
      inv_interp <- interpret_invariance(summ$diff_table)
      rv$invariance_result <- c(summ[c("fit_table", "diff_table", "fits")],
        list(conclusion = inv_interp$text, inv_level_decisions = inv_interp$level_decisions, structural_comparison = NULL,
             group_var = NULL, across = "waves", scale = stem, waves = entry$waves, step_errors = summ$step_errors,
             categorical = inv$categorical, by_group = NULL, model = inv$model, type = "longitudinal"))
      log_decision(rv, "Over time", "Invariance across waves", sprintf("%s over waves %s: %s supported", stem, paste(entry$waves, collapse = ", "), inv_interp$supported %||% "unclear"))
      return()
    }
    req(input$cfa_inv_group_var)
    group_var <- input$cfa_inv_group_var
    scope     <- input$cfa_inv_scope %||% "joint"

    if (scope == "factor") {
      req(rv$latent_vars, input$cfa_inv_factor_choice)
      fac  <- input$cfa_inv_factor_choice
      items <- rv$latent_vars[[fac]]
      if (length(items) < 2) { showNotification("Factor needs ≥ 2 items.", type="warning"); return() }
      model <- paste0(fac, " =~ ", paste(items, collapse = " + "))
    } else {
      req(rv$cfa_model)
      model <- rv$cfa_model
    }

    withProgress(message = "Running CFA invariance tests (all steps)...", value = 0.1, {
      setProgress(0.15, detail = "Configural model...")
      inv <- run_invariance_tests(model, rv$df, group_var, rv$ordinal_cols,
                                   rv$estimator, rv$missing_choice, type = "cfa")
      setProgress(0.7, detail = "Summarising...")
      summ <- summarise_invariance(inv)
      setProgress(0.85, detail = "Each group on its own...")
      by_group <- tryCatch(configural_by_group(model, rv$df, group_var, rv$ordinal_cols,
                                               rv$estimator, rv$missing_choice), error = function(e) NULL)
      setProgress(0.95)
    })

    failed_steps <- names(summ$step_errors)
    if (length(failed_steps) > 0) {
      for (nm in failed_steps) {
        showNotification(
          sprintf("Invariance step '%s' failed: %s. Results shown in yellow — interpret with caution.",
                  nm, summ$step_errors[[nm]]),
          type = "warning", duration = 20
        )
      }
    }

    inv_interp <- interpret_invariance(summ$diff_table)
    rv$invariance_result <- c(
      summ[c("fit_table","diff_table","fits")],
      list(conclusion            = inv_interp$text,
           inv_level_decisions   = inv_interp$level_decisions,
           structural_comparison = NULL,
           group_var             = group_var,
           step_errors           = summ$step_errors,
           categorical           = inv$categorical,
           by_group              = by_group,
           model                 = inv$model,
           type                  = inv$type)
    )
    log_decision(rv, "Groups", "Invariance tested", sprintf("%s across %s: %s supported", if (scope == "factor") fac else "Joint CFA",
      display_variable_labels(group_var, rv$variable_labels), inv_interp$supported %||% "unclear"))
    n_ok    <- sum(rv$invariance_result$fit_table$Status != "FAILED")
    n_total <- nrow(rv$invariance_result$fit_table)
    showNotification(
      sprintf("CFA invariance tests complete (%d/%d steps succeeded).", n_ok, n_total),
      type = if (n_ok == n_total) "message" else "warning"
    )
  })

  output$cfa_inv_fit_table <- renderDT({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    render_cfa_inv_fit_dt(rv$invariance_result$fit_table)
  })
  output$cfa_inv_by_group_table <- renderDT({
    tbl <- rv$invariance_result$by_group; req(tbl)
    for (col in c("CFI", "RMSEA", "SRMR")) tbl[[col]] <- ifelse(is.na(tbl[[col]]), "\u2014", num0(tbl[[col]], 3))
    datatable(tbl, rownames = FALSE, class = "display compact sem-param-table", options = list(dom = "t", ordering = FALSE))
  })
  output$cfa_inv_diff_table <- renderDT({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    render_cfa_inv_diff_dt(rv$invariance_result$diff_table)
  })
  output$cfa_inv_interpret_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$conclusion)
    txt  <- rv$invariance_result$conclusion
    decs <- rv$invariance_result$inv_level_decisions
    is_cat <- isTRUE(rv$invariance_result$categorical)
    descs_local <- if (is_cat) list(
      Configural = "Same factor structure across groups; loadings, thresholds and intercepts may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings, thresholds and intercepts equal; latent mean comparisons valid.",
      Strict     = "Loadings, thresholds, intercepts, and residual variances all equal across groups."
    ) else list(
      Configural = "Same factor structure across groups; loadings/intercepts may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and intercepts equal; latent mean comparisons valid.",
      Strict     = "Loadings, intercepts, and residual variances all equal across groups."
    )
    # The same steps across waves: the wording follows.
    if (identical(rv$invariance_result$across, "waves")) {
      descs_local <- lapply(descs_local, function(x) gsub("groups", "waves", x, fixed = TRUE))
      txt <- gsub("across groups", "across waves", gsub("between groups", "between waves", txt, fixed = TRUE), fixed = TRUE)
    }
    param_note <- if (is_cat)
      div(class = "alert alert-info", style = "font-size:0.85em; padding:6px 10px;",
        "Ordinal/categorical indicators detected: Scalar constrains ", tags$b("thresholds and intercepts"),
        ", and Strict uses ", tags$b("'theta' parameterization"),
        " so residual variances are meaningfully constrained ",
        tags$a(href = "https://doi.org/10.1080/10705511.2019.1602776", target = "_blank",
               style = "color:inherit;", "(Svetina, Rutkowski, & Rutkowski, 2020)"), ".")
    else NULL
    make_inv_level_cards <- function(decs) {
      if (is.null(decs)) return(NULL)
      tagList(lapply(names(decs), function(lv) {
        d      <- decs[[lv]]
        status <- d$status %||% "untestable"
        icon_lbl <- switch(status,
          supported         = "✓ Supported (ΔCFI/ΔRMSEA criteria met)",
          supported_caution = "⚠ Criteria met but prior level rejected — see caution",
          rejected          = "✗ Not supported (ΔCFI/ΔRMSEA criteria — NOT Δχ² p-value)",
          untestable        = "— Not testable (model failed or not tested)"
        )
        bg_col     <- switch(status,
          supported         = "#e8f5e9",
          supported_caution = "#fff8e1",
          rejected          = "#ffebee",
          "#f5f5f5")
        border_col <- switch(status,
          supported         = "#2e7d32",
          supported_caution = "#f57f17",
          rejected          = "#c62828",
          "#9e9e9e")
        div(style = sprintf(
              "background:%s; border-left:4px solid %s; padding:8px 12px; margin:4px 0; border-radius:4px;",
              bg_col, border_col),
          tags$b(lv), " — ", icon_lbl, br(),
          tags$small(descs_local[[lv]] %||% ""),
          if (!is.null(d$reason) && nzchar(d$reason))
            tags$small(class = "hint", style = "display:block; margin-top:3px;",
                       paste0("[", d$reason, "]"))
        )
      }))
    }
    level_cards <- make_inv_level_cards(decs)
    crit_note   <- inv_criteria_note(rv$invariance_result)
    by_group <- rv$invariance_result$by_group
    tagList(
      param_note,
      if (!is.null(by_group)) tagList(finding_list(explain_configural_by_group(by_group)),
        tags$details(class = "sem-inline-details", tags$summary("The model fitted in each group separately"),
          DTOutput(session$ns("cfa_inv_by_group_table")))),
      crit_note,
      # The steps are judged against the configural model, so its own fit should not be overfitted.
      { conf <- rv$invariance_result$fits[[1]]
        if (inherits(conf, "lavaan")) finding_list(Filter(Negate(is.null), list(overfit_check(get_fit_indices(conf),
          if (identical(rv$invariance_result$model, rv$cfa_model)) length(rv$cfa_extra %||% character(0)) else 0L))), "Configural model") },
      div(class = "alert alert-info", style = "white-space: pre-wrap;", txt),
      if (!is.null(level_cards)) tagList(h6("Per-level decisions:"), level_cards)
    )
  })

  # Where the first rejected level fails: score tests on its equality constraints.
  first_rejected <- reactive({
    decisions <- rv$invariance_result$inv_level_decisions
    req(decisions)
    rejected <- names(decisions)[vapply(decisions, function(d) identical(d$status, "rejected"), NA)]
    req(length(rejected) > 0)
    rejected[1]
  })
  partial_candidates <- reactive({
    level <- first_rejected()
    partial_invariance_candidates(rv$invariance_result$fits[[level]])
  })
  output$partial_inv_ui <- renderUI({
    level <- first_rejected()
    cand <- partial_candidates()
    tagList(h3("Locating non-invariance"), finding_list(explain_partial_invariance(cand, level)),
      if (!is.null(cand)) tags$details(class = "sem-inline-details", tags$summary("Score tests for every constraint"),
        DTOutput(session$ns("partial_inv_table"))))
  })
  output$partial_inv_table <- renderDT({
    cand <- partial_candidates(); req(cand)
    cand$X2 <- round(cand$X2, 2)
    cand$p <- vapply(cand$p, apa_p, ""); cand$p_holm <- vapply(cand$p_holm, apa_p, "")
    names(cand)[names(cand) == "X2"] <- "\u03c7\u00b2"; names(cand)[names(cand) == "p_holm"] <- "p (Holm)"
    datatable(cand, rownames = FALSE, class = "display compact sem-param-table", options = list(dom = "tip", pageLength = 10))
  })

  # Post-invariance structural comparison panel (CFA tab). Uses CFA-prefixed ids
  # (cfa_run_struct_compare_btn / cfa_struct_compare_result_ui / ...) — the SEM
  # invariance tab has its own analogous set in server_sem.R. They used to share
  # one literal id (run_struct_compare_btn etc.) between two tabPanels that both
  # stay mounted in the DOM at once, a real duplicate-id bug independent of Phase C.
  output$cfa_struct_compare_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$group_var)
    has_sem <- !is.null(rv$sem_model) && nzchar(trimws(rv$sem_model))
    div(class = "result-card",
      h6("Compare structural paths across groups (post-invariance moderation test)"),
      if (!has_sem) {
        div(class = "alert alert-warning",
          "No SEM model found. Build and fit a structural model on the SEM page first, then return here to compare paths across groups.")
      } else {
        tagList(
          tags$p(class = "hint",
            "Tests whether regression paths differ by group (group as moderator).",
            " Uses metric-invariant measurement; constrains structural paths and tests via LRT.",
            " Significant result (p < .05) = structural paths differ across groups."),
          actionButton(session$ns("cfa_run_struct_compare_btn"), "Run Structural Comparison",
                       class = "btn-outline-primary btn-block"),
          br(),
          uiOutput(session$ns("cfa_struct_compare_result_ui"))
        )
      }
    )
  })

  observeEvent(input$cfa_run_struct_compare_btn, {
    req(rv$invariance_result, rv$df)
    if (is.null(rv$sem_model) || !nzchar(trimws(rv$sem_model))) {
      showNotification("Build and fit a structural model on the SEM page first.", type = "warning")
      return()
    }
    group_var <- rv$invariance_result$group_var
    withProgress(message = "Comparing structural paths across groups...", value = 0.2, {
      sc <- run_structural_comparison(rv$sem_model, rv$df, group_var, rv$ordinal_cols,
                                      rv$estimator, rv$missing_choice)
      setProgress(0.9)
    })
    if (!is.null(sc$error)) {
      showNotification(paste("Structural comparison failed:", sc$error), type = "error")
      return()
    }
    rv$invariance_result$structural_comparison <- sc
    showNotification("Structural comparison complete.", type = "message")
  })

  output$cfa_struct_compare_result_ui <- renderUI({
    sc <- rv$invariance_result$structural_comparison
    if (is.null(sc)) return(NULL)
    if (!is.null(sc$error))
      return(div(class = "alert alert-danger", sc$error))

    lrt_ui <- if (!is.null(sc$lrt)) {
      lrt_df <- as.data.frame(sc$lrt)
      p_val2 <- tryCatch(lrt_df[["Pr(>Chisq)"]][2], error = function(e) NA)
      tagList(
        h6("LRT: metric model vs. structurally constrained model"),
        tableOutput(session$ns("cfa_struct_compare_lrt_table")),
        if (!is.na(p_val2) && p_val2 < .05)
          div(class = "alert alert-warning",
              "Significant difference (p < .05): structural paths differ across groups — the grouping variable acts as a moderator.")
        else
          div(class = "alert alert-success",
              "No significant difference: structural paths do not significantly differ across groups.")
      )
    } else p("LRT could not be computed.")

    params_ui <- if (!is.null(sc$params)) {
      tagList(
        h6("Group-specific structural path coefficients (standardised):"),
        DTOutput(session$ns("cfa_struct_compare_params_dt"))
      )
    } else NULL

    tagList(lrt_ui, br(), params_ui)
  })

  output$cfa_struct_compare_lrt_table <- renderTable({
    sc <- rv$invariance_result$structural_comparison
    req(!is.null(sc), !is.null(sc$lrt))
    as.data.frame(sc$lrt)
  }, rownames = TRUE)

  output$cfa_struct_compare_params_dt <- renderDT({
    sc <- rv$invariance_result$structural_comparison
    req(!is.null(sc), !is.null(sc$params))
    params <- sc$params[sc$params$op == "~", ]
    params <- apa_format_table(params)
    datatable(params, options = list(dom = "t", pageLength = 20), rownames = FALSE)
  })

  # Dimensionality is rendered as a sub-tab of THIS module (cfaUI()'s "⑤
  # Dimensionality" tabPanel calls dimensionalityUI(ns("dim"))) — nesting its
  # moduleServer call here, not as a sibling call in app_server(), is what
  # makes the "dim" id resolve inside the already-active "cfa" namespace
  # (giving the real, matching "cfa-dim-..." ids), the standard Shiny pattern
  # for a module invoked from inside another module's own UI.
  server_dimensionality("dim", rv)

  })
}
