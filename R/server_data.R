#' @include app_init.R
NULL

  output$data_summary_ui <- renderUI({
    req(rv$df)
    div(class = "data-stat-grid",
      div(tags$strong(format(nrow(rv$df), big.mark = ",")), tags$small("Rows")),
      div(tags$strong(ncol(rv$df)), tags$small("Columns")),
      div(tags$strong(length(rv$ordinal_cols)), tags$small("Ordinal"))
    )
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