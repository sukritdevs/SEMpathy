    if (requireNamespace("officer", quietly = TRUE) && requireNamespace("flextable", quietly = TRUE)) {
      report_path <- file.path(out_dir, "apa_report.docx")
      tryCatch(generate_apa_report(snapshot, report_path), error = function(e) {
        unlink(report_path)
        issues <<- c(issues, paste("APA report:", conditionMessage(e)))
      })
    } else {
      issues <- c(issues, "APA report unavailable because officer or flextable is not installed.")
    }

  output$download_replication_script <- downloadHandler(
    filename = function() paste0("sempathy_replication_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".R"),
    content = function(file) {
      tryCatch(writeLines(generate_replication_script(reactiveValuesToList(rv)), file), error = function(e) {
        showNotification(paste("Replication script export failed:", e$message), type = "error", duration = 30)
        stop(e)
      })
    }
  )

  output$download_apa_report <- downloadHandler(
    filename = function() paste0("sempathy_apa_report_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".docx"),
    content = function(file) {
      req(rv$df)
      if (!requireNamespace("officer", quietly = TRUE) || !requireNamespace("flextable", quietly = TRUE))
        stop("The APA report requires the officer and flextable packages.")
      tryCatch(generate_apa_report(reactiveValuesToList(rv), file), error = function(e) {
        showNotification(paste("APA report export failed:", e$message), type = "error", duration = 30)
        stop(e)
      })
    }
  )

  make_session_list <- function(include_data = TRUE) {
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