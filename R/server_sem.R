#' @include app_init.R
NULL

  output$sem_path_out_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("sem_out", "To / Outcome:", choices = rev(names(rv$latent_vars)))
  })

  observeEvent(input$clear_gui_paths_btn, {
    rv$gui_paths <- character(0)
    updateTextAreaInput(session, "sem_paths", value = "")
  })

  output$sem_fit_ui <- renderUI({
    req(rv$sem_fit)
    fit_row_ui(get_fit_indices(rv$sem_fit), "Full SEM")
  })
  output$med_m_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("med_m", "M (mediator):", choices = names(rv$latent_vars))
  })
  output$med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("med_y", "Y (outcome):", choices = rev(names(rv$latent_vars)))
  })
  output$par_med_ms_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput("par_med_ms", "M variables (select 2+):", choices = names(rv$latent_vars))
  })
  output$par_med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("par_med_y", "Y (outcome):", choices = rev(names(rv$latent_vars)))
  })
  output$ser_med_m1_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("ser_med_m1", "M1:", choices = names(rv$latent_vars))
  })
  output$ser_med_m2_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("ser_med_m2", "M2:", choices = rev(names(rv$latent_vars)))
  })
  output$ser_med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("ser_med_y", "Y:", choices = rev(names(rv$latent_vars)))
  })

  observeEvent(input$clear_med_paths_btn, { rv$med_paths <- list(); rv$med_result <- NULL })