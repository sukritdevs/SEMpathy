#' @include app_init.R
NULL

server_export <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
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

  build_export_bundle <- function(snapshot) {
    out_dir <- tempfile("sempathy_results_")
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    issues <- character(0)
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
    if (is.data.frame(snapshot$reliability_results))
      utils::write.csv(snapshot$reliability_results, file.path(out_dir, "scale_reliability.csv"), row.names = FALSE)
    if (is.data.frame(snapshot$desc_result)) {
      desc <- snapshot$desc_result
      if ("Variable" %in% names(desc)) desc$Variable <- display_variable_labels(desc$Variable, snapshot$variable_labels)
      utils::write.csv(desc, file.path(out_dir, "descriptive_statistics.csv"), row.names = FALSE)
    }
    if (!is.null(snapshot$pearson_result$r)) {
      r <- snapshot$pearson_result$r
      if (!is.null(dimnames(r))) dimnames(r) <- lapply(dimnames(r), display_variable_labels, labels = snapshot$variable_labels)
      utils::write.csv(r, file.path(out_dir, "pearson_correlations.csv"), row.names = TRUE)
    }
    if (!is.null(snapshot$spearman_result$r)) {
      r <- snapshot$spearman_result$r
      if (!is.null(dimnames(r))) dimnames(r) <- lapply(dimnames(r), display_variable_labels, labels = snapshot$variable_labels)
      utils::write.csv(r, file.path(out_dir, "spearman_correlations.csv"), row.names = TRUE)
    }
    if (is.data.frame(snapshot$normality_result)) {
      norm <- snapshot$normality_result
      if ("Variable" %in% names(norm)) norm$Variable <- display_variable_labels(norm$Variable, snapshot$variable_labels)
      utils::write.csv(norm, file.path(out_dir, "normality_checks.csv"), row.names = FALSE)
    }
    # diagram_settings_from_input(input, "cfa"/"sem"/"dim") below reads THIS
    # module's own (export's) input proxy, which cannot see the CFA/SEM/
    # Dimensionality modules' own namespaced diagram-setting inputs now that
    # each is a real module — every diagram_settings_from_input() call here
    # returns its built-in defaults instead of erroring (its own %||% fallback
    # per field). Net effect: exported diagrams always use default layout/
    # sizing rather than mirroring whatever a user customized live on those
    # tabs. Acceptable for now (cosmetic-only); a real fix would have each
    # module publish its own current diagram settings onto rv.
    if (!is.null(snapshot$cfa_fit)) {
      run_component("cfa", generate_cfa_output_dir(
        snapshot$cfa_fit, snapshot$latent_vars, snapshot$cfa_extra %||% character(0),
        snapshot$estimator %||% "WLSMV", snapshot$missing_choice %||% "pairwise",
        diagram_settings_from_input(input, "cfa"), snapshot$variable_labels
      ))
    }
    if (!is.null(snapshot$sem_fit)) {
      run_component("sem", generate_output_dir(
        list(fit = snapshot$sem_fit, model_string = snapshot$sem_model %||% "",
             estimator = snapshot$estimator, missing_method = snapshot$missing_choice),
        snapshot$cfa_extra %||% character(0),
        modsem_result = snapshot$modsem_result, med_result = snapshot$med_result,
        multipath_result = snapshot$multipath_result, slopes_result = snapshot$simple_slopes,
        jn_result = snapshot$jn_result, invariance_result = snapshot$invariance_result,
        diagram_settings = diagram_settings_from_input(input, "sem"),
        variable_labels = snapshot$variable_labels
      ))
    }
    if (!is.null(snapshot$dim_compare)) {
      run_component("dimensionality", generate_dimensionality_output_dir(
        snapshot$dim_compare, diagram_settings_from_input(input, "dim"), snapshot$variable_labels
      ))
    }
    tryCatch(writeLines(generate_replication_script(snapshot), file.path(out_dir, "replication_script.R")),
      error = function(e) issues <<- c(issues, paste("Replication script:", conditionMessage(e))))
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
    writeLines(readme, file.path(out_dir, "README.txt"))
    out_dir
  }

  output$download_results <- downloadHandler(
    filename = function() paste0("sempathy_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content = function(file) {
      req(rv$df)
      out_dir <- NULL
      tryCatch({
        out_dir <- build_export_bundle(reactiveValuesToList(rv))
        robust_zip(file, out_dir)
      }, error = function(e) {
        showNotification(paste("Results bundle failed:", e$message), type = "error", duration = 30)
        stop(e)
      }, finally = if (!is.null(out_dir)) unlink(out_dir, recursive = TRUE, force = TRUE))
    }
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

  # make_session_list() and fit_row_ui() now live in app_init.R (shared across
  # modules) — see the Phase C cross-module reference audit (Finding 2).

  output$save_session_with_data <- downloadHandler(
    filename = function() paste0("sempathy_session_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"),
    content = function(file) saveRDS(make_session_list(rv, TRUE), file)
  )

  output$save_session_without_data <- downloadHandler(
    filename = function() paste0("sempathy_session_nodata_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"),
    content = function(file) saveRDS(make_session_list(rv, FALSE), file)
  )
  })
}
