#' @include app_init.R
NULL

server_data <- function(server_env) {
  eval(substitute({
  reset_analysis_state <- function() {
    defaults <- list(
      latent_vars = list(), lv_parents = list(), factor_fits = list(), factor_extras = list(),
      cfa_fit = NULL, cfa_extra = character(0), cfa_model = "",
      sem_fit = NULL, sem_model = "", sem_extra = character(0), sem_model_history = list(),
      modsem_result = NULL, reliability_results = NULL, simple_slopes = NULL, jn_result = NULL,
      gui_paths = character(0), med_paths = list(), med_result = NULL,
      totals_added = character(0), desc_result = NULL, pearson_result = NULL,
      spearman_result = NULL, normality_result = NULL, model_registry = list(),
      multipath_result = NULL, multipath_fits = list(), mp_slopes = NULL, mp_jn = NULL,
      mp_diff_test = NULL, mp_slope_path_obj = NULL, removed_items = list(),
      invariance_result = NULL, hidden_vars = character(0), custom_lvs = list(),
      hof_definitions = list(), factor_corr_settings = list(), cor_hypotheses = list(),
      lv_expanded = character(0), dim_compare = NULL, reversed_items = character(0),
      factor_pair_settings = list(), reverse_flagged = NULL,
      variable_labels = character(0)
    )
    for (name in names(defaults)) rv[[name]] <- defaults[[name]]
    rv$ordinal_cols <- character(0)
    rv$project_name <- NULL
    rv$last_autosaved <- NULL
  }

  # ── Tab 1 ─────────────────────────────────────────────────────────────────

  observeEvent(input$file_upload, {
    req(input$file_upload)
    imported <- tryCatch({
      source_df <- read_data_file(input$file_upload$datapath)
      sanitize_sem_data_names(source_df)
    }, error = function(e) { showNotification(e$message, type = "error"); NULL })
    if (is.null(imported)) return()
    df <- imported$df
    reset_analysis_state()
    rv$df          <- df
    rv$df_original <- df
    rv$variable_labels <- imported$labels
    rv$ordinal_cols <- detect_ordinal_candidates(df)
    # Populate grouping variable choices for invariance testing
    var_choices <- variable_choice_map(names(df), rv$variable_labels)
    updateSelectInput(session, "cfa_inv_group_var", choices = var_choices)
    updateSelectInput(session, "sem_inv_group_var", choices = var_choices)
    showNotification("Dataset loaded. Start with scales to rebuild this analysis.", type = "message", duration = 5)
  })

  observeEvent(input$restore_session_file, {
    req(input$restore_session_file)
    saved <- tryCatch(readRDS(input$restore_session_file$datapath),
                      error = function(e) { showNotification(paste("Restore failed:", e$message),
                                                              type = "error"); NULL })
    if (is.null(saved)) return()
    include_data <- isTRUE(input$restore_include_data)
    migration <- list(names_changed = FALSE)
    if (include_data && !is.null(saved$df)) {
      migration <- migrate_sem_project_state(saved)
      saved <- migration$snapshot
    }
    skip <- if (include_data) character(0) else c("df", "df_original")
    for (nm in setdiff(names(saved), skip)) {
      tryCatch(rv[[nm]] <- saved[[nm]], error = function(e) NULL)
    }
    if (!is.null(rv$df)) {
      if (is.null(rv$variable_labels) || !length(rv$variable_labels))
        rv$variable_labels <- stats::setNames(names(rv$df), names(rv$df))
      if (isTRUE(migration$names_changed))
        showNotification("Column IDs were updated for lavaan. Refit restored models before exporting results.",
                         type = "warning", duration = 10)
      var_choices <- variable_choice_map(names(rv$df), rv$variable_labels)
      updateSelectInput(session, "cfa_inv_group_var", choices = var_choices)
      updateSelectInput(session, "sem_inv_group_var", choices = var_choices)
    }
    if (!is.null(rv$cfa_model) && nzchar(rv$cfa_model))
      updateTextAreaInput(session, "cfa_syntax_edit", value = rv$cfa_model)
    showNotification("Session restored.", type = "message")
  })

  output$data_summary_ui <- renderUI({
    req(rv$df)
    div(class = "data-stat-grid",
      div(tags$strong(format(nrow(rv$df), big.mark = ",")), tags$small("Rows")),
      div(tags$strong(ncol(rv$df)), tags$small("Columns")),
      div(tags$strong(length(rv$ordinal_cols)), tags$small("Ordinal"))
    )
  })

  output$data_preview <- renderDT(
    {
      req(rv$df)
      preview <- head(rv$df, 50)
      shown <- unname(rv$variable_labels[names(preview)])
      shown[is.na(shown) | !nzchar(shown)] <- names(preview)[is.na(shown) | !nzchar(shown)]
      names(preview) <- shown
      datatable(preview, options = list(scrollX = TRUE, pageLength = 8, autoWidth = FALSE,
                                        columnDefs = list(list(targets = "_all", className = "wrap-header"))),
                rownames = FALSE, class = "display compact hover stripe sem-data-preview")
    }
  )

  output$column_dictionary_table <- renderDT({
    req(rv$df)
    ids <- names(rv$df)
    labels <- unname(rv$variable_labels[ids])
    labels[is.na(labels) | !nzchar(labels)] <- ids[is.na(labels) | !nzchar(labels)]
    type <- vapply(rv$df, function(x) {
      if (is.numeric(x)) "Numeric" else if (is.ordered(x)) "Ordered factor" else if (is.factor(x)) "Factor" else "Text"
    }, character(1))
    dictionary <- data.frame(
      `Variable ID` = ids,
      `Display label` = labels,
      Type = type,
      `Measurement level` = ifelse(ids %in% rv$ordinal_cols, "Ordinal", "Not marked ordinal"),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    datatable(dictionary,
      extensions = "Select",
      selection = list(mode = "multiple", target = "row",
                       selected = which(ids %in% rv$ordinal_cols)),
      editable = list(target = "cell", disable = list(columns = c(0, 2, 3))),
      options = list(dom = "ftip", scrollX = TRUE, scrollY = "330px", scrollCollapse = TRUE,
                     pageLength = 12, autoWidth = FALSE, ordering = FALSE, select = list(style = "os"),
                     columnDefs = list(list(width = "140px", targets = 0),
                                       list(width = "360px", targets = 1))),
      rownames = FALSE, class = "display compact hover stripe sem-column-dictionary")
  })

  observeEvent(input$column_dictionary_table_cell_edit, {
    edit <- input$column_dictionary_table_cell_edit
    req(rv$df, edit$col == 1L)
    ids <- names(rv$df)
    if (edit$row < 1L || edit$row > length(ids)) return()
    value <- trimws(as.character(edit$value))
    if (!nzchar(value)) {
      showNotification("Display labels cannot be blank.", type = "warning")
      return()
    }
    rv$variable_labels[ids[edit$row]] <- value
  }, ignoreInit = TRUE)

  observeEvent(input$mark_ordinal_selected_btn, {
    req(rv$df)
    rows <- input$column_dictionary_table_rows_selected %||% integer(0)
    if (!length(rows)) {
      showNotification("Select one or more rows in the column table first.", type = "warning")
      return()
    }
    ids <- names(rv$df)[rows]
    eligible <- ids[vapply(rv$df[ids], function(x) is.numeric(x) || is.factor(x), logical(1))]
    skipped <- setdiff(ids, eligible)
    rv$ordinal_cols <- union(rv$ordinal_cols, eligible)
    if (length(skipped)) showNotification("Text columns were skipped. Convert them to ordered factors before using them as ordinal indicators.", type = "warning")
  })

  observeEvent(input$mark_continuous_selected_btn, {
    req(rv$df)
    rows <- input$column_dictionary_table_rows_selected %||% integer(0)
    rv$ordinal_cols <- setdiff(rv$ordinal_cols, names(rv$df)[rows])
  })

  observeEvent(input$select_ordinal_candidates_btn, {
    req(rv$df)
    rv$ordinal_cols <- detect_ordinal_candidates(rv$df)
  })

  observeEvent(input$clear_ordinal_btn, {
    rv$ordinal_cols <- character(0)
  })

  nav_and_scroll <- function(tab) {
    updateTabsetPanel(session, "main_tabs", selected = tab)
    session$sendCustomMessage("scrollTop", list())
  }

  # ── Extra navigation buttons ──────────────────────────────────────────────
  observeEvent(input$goto_desc_btn, {
    updateTabsetPanel(session, "scales_tabs", selected = "tab_scales_desc")
    session$sendCustomMessage("scrollTop", list())
  })
  observeEvent(input$goto_cfa_from_desc_btn, { nav_and_scroll("tab_cfa") })
  observeEvent(input$goto_perfactor_btn, {
    updateTabsetPanel(session, "cfa_phase_tabs", selected = "cfa_per_factor")
    session$sendCustomMessage("scrollTop", list())
  })
  observeEvent(input$goto_export_btn, { nav_and_scroll("tab_export") })

  observeEvent(input$confirm_data_btn, {
    req(rv$df)
    nav_and_scroll("tab_scales")
  })

  }), envir = server_env)
}
