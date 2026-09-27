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