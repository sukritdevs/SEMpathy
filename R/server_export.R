
server_export <- function(server_env) {
  eval(substitute({
  output$export_status_ui <- renderUI({
    has_result <- function(x) !is.null(x) && !(is.data.frame(x) && nrow(x) == 0L)
    stages <- list(
      list(label = "Data", ready = !is.null(rv$df), detail = if (!is.null(rv$df))
        sprintf("%s rows · %s columns", format(nrow(rv$df), big.mark = ","), ncol(rv$df)) else "Upload data to begin"),
      list(label = "Measures", ready = length(rv$latent_vars %||% list()) > 0,
        detail = sprintf("%d defined", length(rv$latent_vars %||% list()))),
      list(label = "Reliability", ready = has_result(rv$reliability_results),
        detail = if (has_result(rv$reliability_results)) "Results calculated" else "Not calculated"),
      list(label = "Descriptives", ready = has_result(rv$desc_result),
        detail = if (has_result(rv$desc_result)) "Results calculated" else "Not calculated"),
      list(label = "CFA", ready = has_result(rv$cfa_fit),
        detail = if (has_result(rv$cfa_fit)) "Model fitted" else "Not fitted"),
      list(label = "SEM", ready = has_result(rv$sem_fit),
        detail = if (has_result(rv$sem_fit)) "Model fitted" else "Not fitted")
    )
    div(class = "sem-export-status-grid", lapply(stages, function(stage) {
      div(class = paste("sem-export-status", if (stage$ready) "is-ready" else "is-pending"),
        span(class = "sem-export-status-dot"),
        div(tags$strong(stage$label), tags$small(stage$detail))
      )
    }))
  })
    copy_component <- function(source_dir, prefix) {
      if (is.null(source_dir) || !dir.exists(source_dir)) return(invisible(NULL))
      files <- list.files(source_dir, full.names = TRUE, recursive = FALSE)
      for (src in files) {
        dest <- file.path(out_dir, paste0(prefix, basename(src)))
        if (!file.copy(src, dest, overwrite = TRUE))
          issues <<- c(issues, paste("Could not copy", basename(src)))
      }
      unlink(source_dir, recursive = TRUE, force = TRUE)
      invisible(NULL)
    }
    run_component <- function(label, expr) {
      tryCatch(copy_component(force(expr), paste0(label, "_")), error = function(e) {
        issues <<- c(issues, paste(label, "export:", conditionMessage(e)))
      })
    }

    if (!is.null(snapshot$df)) {
      data <- snapshot$df
      ids <- names(data)
      labels <- display_variable_labels(ids, snapshot$variable_labels)
      dictionary <- data.frame(
        Variable_ID = ids, Display_label = labels,
        Type = vapply(data, function(x) if (is.numeric(x)) "Numeric" else if (is.factor(x)) "Factor" else "Text", character(1)),
        Ordinal = ids %in% (snapshot$ordinal_cols %||% character(0)),
        stringsAsFactors = FALSE
      )
      utils::write.csv(dictionary, file.path(out_dir, "column_dictionary.csv"), row.names = FALSE)
      names(data) <- make.unique(labels)
      utils::write.csv(data, file.path(out_dir, "analysis_data_labeled.csv"), row.names = FALSE)
    }
    if (requireNamespace("officer", quietly = TRUE) && requireNamespace("flextable", quietly = TRUE)) {
      report_path <- file.path(out_dir, "apa_report.docx")
      tryCatch(generate_apa_report(snapshot, report_path), error = function(e) {
        unlink(report_path)
        issues <<- c(issues, paste("APA report:", conditionMessage(e)))
      })
    } else {
      issues <- c(issues, "APA report unavailable because officer or flextable is not installed.")
    }
    files <- sort(basename(list.files(out_dir, full.names = TRUE)))
    readme <- c(
      "SEMpathy results bundle",
      paste("Created:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      "",
      "This bundle contains outputs for analyses available when it was created.",
      "Column IDs in syntax and raw parameter exports are mapped to readable labels in column_dictionary.csv.",
      "",
      "Included files:", paste0("- ", files),
      if (length(issues)) c("", "Notes:", paste0("- ", issues)) else character(0)
    )

  output$download_analysis_data <- downloadHandler(
    filename = function() paste0("sempathy_data_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content = function(file) {
      req(rv$df)
      data <- rv$df
      names(data) <- make.unique(display_variable_labels(names(data), rv$variable_labels))
      utils::write.csv(data, file, row.names = FALSE)
    }
  )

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

  fit_row_ui <- function(fi, label = "") {
    status <- evaluate_fit(fi)
    badge_col <- switch(status, GOOD = "#2e7d32", ACCEPTABLE = "#e65100", "#c62828")
    s <- function(v, f = "%.3f") if (is.na(v)) "—" else sprintf(f, v)
    rmsea_str <- if (!is.na(fi$rmsea_lower))
      sprintf("%.3f [%.3f-%.3f]", fi$rmsea, fi$rmsea_lower, fi$rmsea_upper) else s(fi$rmsea)
    chi_str <- if (!is.na(fi$chisq))
      sprintf("chi2(%.0f) = %.2f, p = %s", fi$df, fi$chisq,
              if (!is.na(fi$pvalue) && fi$pvalue < .001) "< .001" else s(fi$pvalue)) else "—"
    metric_col <- function(val, good_thresh, acc_thresh, higher_is_better = TRUE) {
      if (is.na(val)) return("#888888")
      if (higher_is_better) {
        if (val >= good_thresh) "#2e7d32" else if (val >= acc_thresh) "#e65100" else "#c62828"
      } else {
        if (val <= good_thresh) "#2e7d32" else if (val <= acc_thresh) "#e65100" else "#c62828"
      }
    }
    metric_span <- function(label, val_str, col) div(class = "fit-metric",
      style = sprintf("border-left:4px solid %s; padding:6px 10px; margin:2px 0;", col),
      tags$b(label), br(), span(style = sprintf("color:%s; font-weight:bold;", col), val_str))
    cfi_col <- metric_col(fi$cfi, .95, .90, TRUE)
    tli_col <- metric_col(fi$tli, .95, .90, TRUE)
    rmsea_col <- metric_col(fi$rmsea, .06, .08, FALSE)
    srmr_col <- metric_col(fi$srmr, .08, .10, FALSE)
    div(class = "sem-fit-summary",
      div(class = "sem-fit-summary-head",
        span(class = paste("sem-fit-badge", tolower(status)), status),
        if (nzchar(label)) tags$strong(label) else NULL,
        tags$small("Green = good · amber = acceptable · red = poor")),
      div(class = "sem-fit-metrics",
        metric_span("CFI", s(fi$cfi), cfi_col),
        metric_span("TLI", s(fi$tli), tli_col),
        metric_span("RMSEA · 90% CI", rmsea_str, rmsea_col),
        metric_span(fi$srmr_label, s(fi$srmr), srmr_col)),
      div(class = "sem-fit-detail", tags$b("Chi-square: "), chi_str),
      em(class = "hint", interpret_fit(fi))
    )
  }
  }), envir = server_env)
}
