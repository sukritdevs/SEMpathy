#' @include app_init.R
NULL

  output$combine_scales_from_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput("combine_from", "Scales to merge:", names(rv$latent_vars), inline = TRUE)
  })

  output$per_factor_select_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("per_factor_choice", NULL, choices = names(rv$latent_vars))
  })

  output$joint_fit_ui <- renderUI({
    req(rv$cfa_fit)
    fit_row_ui(get_fit_indices(rv$cfa_fit), "Joint CFA")
  })

  output$download_cfa_results <- downloadHandler(
    filename = function() paste0("cfa_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = cfa_download_handler
  )

  output$download_cfa_zip <- downloadHandler(
    filename = function() paste0("cfa_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = cfa_download_handler
  )