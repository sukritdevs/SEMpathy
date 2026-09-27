#' @include app_init.R
NULL

  output$modsem_summary <- renderPrint({
    req(rv$modsem_result)
    cat(summarise_modsem(rv$modsem_result$fit, rv$modsem_result$method))
  })

  output$mp_manual_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("mp_manual_y", "Outcome (Y):", choices = rev(names(rv$latent_vars)))
  })

  output$cfa_inv_fit_table <- renderDT({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    render_inv_fit_dt(rv$invariance_result$fit_table)
  })
  output$cfa_inv_diff_table <- renderDT({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    render_inv_diff_dt(rv$invariance_result$diff_table)
  })
  output$sem_inv_fit_table_out <- renderDT({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    render_inv_fit_dt(rv$invariance_result$fit_table)
  })
  output$sem_inv_diff_table_out <- renderDT({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    render_inv_diff_dt(rv$invariance_result$diff_table)
  })