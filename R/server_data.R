#' @include app_init.R
NULL

server_data <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  reset_analysis_state <- function() {
    rv$decision_log <- list(); rv$specs <- list(); rv$example_key <- NULL; rv$exported <- FALSE
    rv$lon <- NULL; rv$panel_result <- NULL; rv$panel_net <- NULL; rv$dsem_result <- NULL; rv$growth_result <- NULL
    rv$efa_result <- NULL   # power results stay: they do not depend on the data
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
      factor_pair_settings = list(), reverse_flagged = NULL, reverse_confirmed = NULL, lrt_result = NULL,
      scale_cards = NULL, reverse_ranges = NULL, totals_notes = character(0),
      variable_labels = character(0)
    )
    for (name in names(defaults)) rv[[name]] <- defaults[[name]]
    rv$ordinal_cols <- character(0)
    rv$measurement_levels <- character(0)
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
    if (!is.null(imported)) use_dataset(imported, input$file_upload$name)
  })

  # Shared by uploads and practice datasets.
  use_dataset <- function(imported, source_name, example_key = NULL) {
    df <- imported$df
    reset_analysis_state()
    rv$df_original <- NULL  # so that re-uploading the same file still counts as new data
    rv$df          <- df
    rv$df_original <- df
    rv$variable_labels <- imported$labels
    rv$measurement_levels <- detect_measurement_levels(df)
    rv$ordinal_cols <- names(rv$measurement_levels)[rv$measurement_levels %in% c("binary", "ordinal")]
    # A new dataset needs its design confirmed again; the practice datasets come with theirs.
    rv$design <- NULL
    # cfa_inv_group_var / sem_inv_group_var populate themselves reactively (see
    # server_cfa.R / server_sem.R) from rv$df + rv$variable_labels, set just above.
    if (!is.null(example_key)) {
      rv$example_key <- example_key
      shape <- detect_data_shape(df)
      rv$design <- if (identical(shape$shape, "diary")) list(type = "diary")
                   else if (identical(EXAMPLES[[example_key]]$track, "longitudinal")) list(type = "panel", waves = as.integer(shape$waves %||% length(unique(wave_columns(names(df))$wave))))
                   else list(type = "cross")
      # Open the scale cards with readable names instead of the column prefixes.
      groups <- get_prefix_groups(df)$scale_groups
      names_for <- EXAMPLES[[example_key]]$scales
      rv$scale_cards <- lapply(stats::setNames(nm = intersect(names(groups), names(names_for))), function(prefix)
        list(name = unname(names_for[prefix]), items = groups[[prefix]], include = TRUE, multi = FALSE, subfactors = ""))
    }
    log_decision(rv, "Data", "Dataset", sprintf("%s (%s rows, %d columns)", source_name, format(nrow(df), big.mark = ","), ncol(df)))
    showNotification(sprintf("Loaded %s.", source_name), type = "message", duration = 4)
  }

  observeEvent(rv$load_example, {
    key <- rv$load_example
    rv$load_example <- NULL
    imported <- tryCatch(load_example(key), error = function(e) { showNotification(e$message, type = "error"); NULL })
    if (is.null(imported)) return()
    use_dataset(imported, paste("the practice dataset", dQuote(EXAMPLES[[key]]$title, FALSE)), key)
    goto_page(rv, if (identical(EXAMPLES[[key]]$track, "longitudinal")) "tab_longitudinal" else "tab_data")
  })

  output$data_readiness_ui <- renderUI({
    req(rv$df)
    tagList(
      if (!is.null(rv$example_key)) div(class = "sem-try",
        tags$strong("Things to try with this practice data"),
        tags$ol(lapply(EXAMPLES[[rv$example_key]]$try_this, tags$li))),
      finding_list(data_readiness(rv$df_original %||% rv$df, rv$ordinal_cols, rv$latent_vars, rv$variable_labels)))
  })

  observeEvent(input$restore_session_file, {
    req(input$restore_session_file)
    # Uses the same project_file_read() the Projects modal's "Open a project
    # file" uses (helpers_project_store.R) — this control used to call
    # readRDS() directly and assume the raw/unwrapped snapshot shape, which
    # silently did NOT restore anything for a .sempathy file downloaded from
    # Projects (its real data lives nested under obj$snapshot, not at the top
    # level): every rv field would just stay unset, while the handler still
    # showed a misleading "Session restored." with nothing actually restored.
    # project_file_read() already detects and unwraps both formats.
    result <- project_file_read(input$restore_session_file$datapath)
    if (!is.null(result$error)) {
      showNotification(paste("Restore failed:", result$error), type = "error")
      return()
    }
    saved <- result$snapshot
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
      if (is.null(rv$measurement_levels) || !length(rv$measurement_levels)) {
        rv$measurement_levels <- detect_measurement_levels(rv$df)
        rv$measurement_levels[names(rv$measurement_levels) %in% rv$ordinal_cols] <- "ordinal"
      }
      if (isTRUE(migration$names_changed))
        showNotification("Column IDs were updated for lavaan. Refit restored models before exporting results.",
                         type = "warning", duration = 10)
      # cfa_inv_group_var / sem_inv_group_var / cfa_syntax_edit populate themselves
      # reactively (see server_cfa.R / server_sem.R) from the rv fields just restored.
    }
    if (!is.null(result$name)) rv$project_name <- result$name
    showNotification("Session restored.", type = "message")
  })

  output$data_summary_ui <- renderUI({
    req(rv$df)
    levels <- rv$measurement_levels
    div(class = "data-stat-grid",
      div(tags$strong(format(nrow(rv$df), big.mark = ",")), tags$small("Rows")),
      div(tags$strong(ncol(rv$df)), tags$small("Columns")),
      div(tags$strong(sum(levels == "ordinal")), tags$small("Ordinal")),
      div(tags$strong(sum(levels == "binary")), tags$small("Binary"))
    )
  })

  output$data_preview <- renderDT(
    {
      req(rv$df)
      preview <- head(rv$df, 50)
      shown <- unname(rv$variable_labels[names(preview)])
      shown[is.na(shown) | !nzchar(shown)] <- names(preview)[is.na(shown) | !nzchar(shown)]
      names(preview) <- shown
      datatable(preview, options = list(dom = "lftip", scrollX = TRUE, scrollY = "460px",
                                        scrollCollapse = TRUE, pageLength = 15, lengthMenu = c(10, 15, 25, 50),
                                        autoWidth = FALSE,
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
    level_labels <- c(continuous = "Continuous", binary = "Binary", ordinal = "Ordinal", nominal = "Nominal")
    levels <- rv$measurement_levels[ids]
    levels[is.na(levels)] <- "continuous"
    dictionary <- data.frame(
      `Variable ID` = ids,
      `Display label` = labels,
      Type = type,
      `Measurement level` = unname(level_labels[levels]),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    datatable(dictionary,
      extensions = "Select",
      selection = list(mode = "multiple", target = "row"),
      editable = list(target = "cell", disable = list(columns = c(0, 2, 3))),
      options = list(dom = "ft", scrollX = TRUE, scrollY = "520px", scrollCollapse = TRUE,
                     paging = FALSE, autoWidth = FALSE, ordering = FALSE, select = list(style = "os"),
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

  sync_ordinal_cols_from_levels <- function() {
    rv$ordinal_cols <- names(rv$measurement_levels)[rv$measurement_levels %in% c("binary", "ordinal")]
  }

  observeEvent(input$apply_level_selected_btn, {
    req(rv$df)
    rows <- input$column_dictionary_table_rows_selected %||% integer(0)
    if (!length(rows)) {
      showNotification("Select one or more rows in the column table first.", type = "warning")
      return()
    }
    ids <- names(rv$df)[rows]
    level <- input$bulk_level_choice %||% "ordinal"
    if (level %in% c("binary", "ordinal")) {
      eligible <- ids[vapply(rv$df[ids], function(x) is.numeric(x) || is.factor(x), logical(1))]
      skipped <- setdiff(ids, eligible)
      rv$measurement_levels[eligible] <- level
      if (length(skipped)) showNotification("Text columns were skipped. Convert them to ordered factors before using them as ordinal/binary indicators.", type = "warning")
    } else {
      rv$measurement_levels[ids] <- level
    }
    sync_ordinal_cols_from_levels()
  })

  observeEvent(input$auto_detect_level_btn, {
    req(rv$df)
    rows <- input$column_dictionary_table_rows_selected %||% integer(0)
    ids <- if (length(rows)) names(rv$df)[rows] else names(rv$df)
    rv$measurement_levels[ids] <- detect_measurement_levels(rv$df[ids])
    sync_ordinal_cols_from_levels()
  })

  observeEvent(input$clear_row_selection_btn, {
    DT::selectRows(DT::dataTableProxy("column_dictionary_table", session = session), NULL)
  })

  # goto_desc_btn / goto_cfa_from_desc_btn moved to server_scales.R,
  # goto_perfactor_btn moved to server_cfa.R, goto_export_btn moved to
  # server_moderation.R — each button is now handled in the file that owns
  # both the button AND its target tabset (see the Phase C cross-module
  # reference audit). Cross-module top-level page navigation goes through
  # goto_page(rv, "tab_x"), consumed by one observer in app_server().


  # ── Study design: asked once, used by Scales, CFA and the longitudinal models ──
  output$design_ui <- renderUI({
    req(rv$df)
    det <- detect_data_shape(rv$df)
    wc <- wave_columns(names(rv$df))
    waves <- sort(unique(wc$wave))
    guess <- if (!is.null(rv$design$type)) rv$design$type else switch(det$shape, diary = "diary", panel = , panel_long = "panel",
                                                                     if (length(waves) >= 2) "panel" else "cross")
    tagList(
      if (length(waves) >= 2) p(class = "sem-detected", tags$b("Columns marked with a wave were found: "),
        sprintf("waves %s, such as %s.", paste(waves, collapse = ", "), paste(utils::head(wc$col, 3), collapse = ", ")))
      else if (det$shape == "diary") p(class = "sem-detected", tags$b("It looks like diary data: "), det$reason),
      described_radio(session$ns("design_type"), "How were the data collected?", list(
        cross = list("Once per person", "Cross-sectional: each person answered once."),
        panel = list("At a few waves", "The same people at 2 or more waves, months or years apart. One row per person, a column per item and wave (for example stress1_t1, stress1_t2)."),
        diary = list("Many times per person", "Daily diary or experience sampling: usually 20 or more measurements per person, one row per measurement.")),
        guess),
      conditionalPanel(sprintf("input['%s'] == 'panel'", session$ns("design_type")),
        numericInput(session$ns("design_waves"), "How many waves?", rv$design$waves %||% (if (length(waves) >= 2) length(waves) else 3),
                     min = 2, max = 30, step = 1, width = "160px"),
        p(class = "hint", "Items measured at each wave are then grouped by scale and wave on the Scales page, reliability is reported for every wave, and the CFA page can test whether the scales measure the same thing at every wave.")),
      actionButton(session$ns("confirm_design_btn"), if (is.null(rv$design)) "Confirm design" else "Update design", class = "btn-outline-primary"),
      if (!is.null(rv$design)) p(class = "hint", tags$b("Confirmed: "), design_label(rv$design)))
  })

  observeEvent(input$confirm_design_btn, {
    req(rv$df, input$design_type)
    type <- input$design_type
    waves <- if (type == "panel") as.integer(input$design_waves %||% NA) else NA_integer_
    if (type == "panel") {
      if (is.na(waves) || waves < 2) { showNotification("Give the number of waves (at least 2).", type = "warning"); return() }
      found <- sort(unique(wave_columns(names(rv$df))$wave))
      if (length(found) && length(found) != waves)
        showNotification(sprintf("The column names mark %d waves (%s), not %d. Check the number, or rename the columns so that each ends in its wave (for example _t1).",
                                 length(found), paste(found, collapse = ", "), waves), type = "warning", duration = 12)
      if (!length(found))
        showNotification("No column names mark a wave. Name each item column with its wave (for example stress1_t1, stress1_t2) so the scales can be matched across waves.",
                         type = "warning", duration = 12)
    }
    rv$design <- list(type = type, waves = if (type == "panel") waves)
    log_decision(rv, "Data", "Study design", design_label(rv$design))
  })
  })
}
