#' @include app_init.R
NULL

server_sem <- function(server_env) {
  eval(substitute({
  # ── Tab 4: SEM ─────────────────────────────────────────────────────────────

  output$sem_path_pred_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("sem_pred", "From / Predictor(s):", choices = names(rv$latent_vars), multiple = TRUE)
  })

  output$sem_path_out_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("sem_out", "To / Outcome:", choices = rev(names(rv$latent_vars)))
  })

  observeEvent(input$add_path_btn, {
    pred <- input$sem_pred; out <- input$sem_out
    if (is.null(pred) || length(pred) == 0 || is.null(out)) return()
    new_path <- paste0(out, " ~ ", paste(pred, collapse = " + "))
    rv$gui_paths <- c(rv$gui_paths, new_path)
    cur   <- trimws(input$sem_paths %||% "")
    lines <- Filter(nchar, trimws(strsplit(cur, "\n")[[1]]))
    idx   <- grep(paste0("^\\s*", out, "\\s*~\\s"), lines)
    if (length(idx) > 0) {
      old_preds <- trimws(gsub(paste0("^\\s*", out, "\\s*~\\s*"), "", lines[idx[1]]))
      all_preds <- unique(c(trimws(strsplit(old_preds, "\\s*\\+\\s*")[[1]]), pred))
      lines[idx[1]] <- paste0(out, " ~ ", paste(all_preds, collapse = " + "))
    } else lines <- c(lines, new_path)
    updateTextAreaInput(session, "sem_paths", value = paste(lines, collapse = "\n"))
  })

  observeEvent(input$add_cov_btn, {
    pred <- input$sem_pred; out <- input$sem_out
    if (is.null(pred) || length(pred) == 0 || is.null(out)) return()
    # One covariance line per selected variable (excluding self-covariance)
    cov_strs <- vapply(pred[pred != out], function(p) paste0(out, " ~~ ", p), character(1))
    if (length(cov_strs) == 0) {
      showNotification("Select at least one variable different from the outcome for covariance.", type = "warning"); return()
    }
    rv$gui_paths <- c(rv$gui_paths, cov_strs)
    cur   <- trimws(input$sem_paths %||% "")
    lines <- Filter(nchar, trimws(strsplit(cur, "\n")[[1]]))
    updateTextAreaInput(session, "sem_paths", value = paste(c(lines, cov_strs), collapse = "\n"))
  })

  observeEvent(input$clear_gui_paths_btn, {
    rv$gui_paths <- character(0)
    updateTextAreaInput(session, "sem_paths", value = "")
  })

  output$gui_paths_display <- renderUI({
    gp <- rv$gui_paths
    if (length(gp) == 0) return(tags$small(class = "hint", "None yet."))
    tagList(lapply(gp, function(p)
      div(style = "font-family:monospace; font-size:12px; padding:1px 0;", p)
    ))
  })

  observeEvent(input$fit_sem_btn, {
    req(rv$df, rv$latent_vars)
    struct <- trimws(input$sem_paths %||% "")
    if (!nzchar(struct)) { showNotification("Enter structural paths first.", type = "warning"); return() }
    full_model <- paste(c(rv$cfa_model, struct), collapse = "\n")
    rv$sem_model <- full_model
    result <- fit_sem_model(full_model, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice)
    if (is_lav(result)) {
      rv$sem_fit   <- result
      rv$sem_extra <- character(0)
      showNotification("SEM fitted.", type = "message")
    } else showNotification(paste("SEM error:", result$error), type = "error", duration = 20)
  })

  output$sem_fit_ui <- renderUI({
    req(rv$sem_fit)
    fit_row_ui(get_fit_indices(rv$sem_fit), "Full SEM")
  })

  output$sem_paths_table <- renderDT({
    req(rv$sem_fit)
    sp <- get_sem_paths(rv$sem_fit, names(rv$latent_vars))
    if (is.null(sp)) return(datatable(data.frame(Info = "No structural paths found.")))
    dt_with_order(sp) |> style_sig("Sig")
  })

  output$sem_mi_table <- renderDT({
    req(rv$sem_fit)
    mi <- get_structural_mi(rv$sem_fit, names(rv$latent_vars), rv$sem_extra)
    if (is.null(mi)) return(datatable(data.frame(Info = "No structural MI > threshold.")))
    dt_with_order(mi)
  })

  observeEvent(input$run_sem_mi_btn, {
    req(rv$sem_fit)
    mi <- get_structural_mi(rv$sem_fit, names(rv$latent_vars), rv$sem_extra)
    if (is.null(mi)) { showNotification("No MI above threshold.", type = "message"); return() }
    new_p     <- mi$Parameter[1]
    # Save current state to history before modifying
    rv$sem_model_history <- c(rv$sem_model_history,
      list(list(model = rv$sem_model, fit = rv$sem_fit,
                extra = rv$sem_extra, added = new_p)))
    rv$sem_extra <- c(rv$sem_extra, new_p)
    new_model    <- paste(c(rv$sem_model, new_p), collapse = "\n")
    result <- fit_sem_model(new_model, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice)
    if (is_lav(result)) {
      rv$sem_fit   <- result
      rv$sem_model <- new_model
      showNotification(paste("Added:", new_p), type = "message")
    } else {
      rv$sem_model_history <- rv$sem_model_history[-length(rv$sem_model_history)]
      rv$sem_extra <- rv$sem_extra[-length(rv$sem_extra)]
      showNotification(paste("Error:", result$error), type = "error", duration = 20)
    }
  })

  observeEvent(input$undo_sem_mi_btn, {
    hist <- rv$sem_model_history
    if (length(hist) == 0) {
      showNotification("Nothing to undo — no modification indices have been added.", type = "warning"); return()
    }
    prev <- hist[[length(hist)]]
    rv$sem_model_history <- hist[-length(hist)]
    rv$sem_model  <- prev$model
    rv$sem_fit    <- prev$fit
    rv$sem_extra  <- prev$extra
    showNotification(paste("Undone:", prev$added), type = "message")
  })

  output$sem_mi_added_ui <- renderUI({
    hist <- rv$sem_model_history
    if (length(hist) == 0) return(NULL)
    added_params <- sapply(hist, `[[`, "added")
    tagList(
      br(),
      div(class = "alert alert-info",
        tags$b("Parameters added via MI (most recent last):"), " ",
        paste(added_params, collapse = " → "),
        " — click 'Undo Last MI' to remove the most recent one."
      )
    )
  })

  # ── Model Registry ─────────────────────────────────────────────────────────

  observeEvent(input$save_model_btn, {
    req(rv$sem_fit)
    nm <- trimws(input$model_name %||% "")
    if (!nzchar(nm)) {
      showNotification("Enter a model name before saving.", type = "warning"); return()
    }
    fi <- get_fit_indices(rv$sem_fit)
    fm_all <- tryCatch(lavaan::fitMeasures(rv$sem_fit, c("aic","bic")), error = function(e) c(aic=NA,bic=NA))
    n_par  <- tryCatch(lavaan::fitMeasures(rv$sem_fit, "npar"), error = function(e) NA_real_)
    entry  <- list(
      name     = nm,
      fit      = rv$sem_fit,
      model    = rv$sem_model,
      cfi      = round(fi$cfi,   3),
      tli      = round(fi$tli,   3),
      rmsea    = round(fi$rmsea, 3),
      srmr     = round(fi$srmr,  3),
      aic      = round(unname(fm_all["aic"]), 2),
      bic      = round(unname(fm_all["bic"]), 2),
      n_params = unname(n_par),
      status   = evaluate_fit(fi)
    )
    rv$model_registry[[nm]] <- entry
    showNotification(paste("Model saved:", nm), type = "message")
  })

  output$model_registry_table <- renderDT({
    reg <- rv$model_registry
    if (length(reg) == 0) return(datatable(data.frame(Info = "No saved models yet.")))
    tbl <- do.call(rbind, lapply(reg, function(e) {
      data.frame(Name = e$name, CFI = e$cfi, TLI = e$tli, RMSEA = e$rmsea,
                 SRMR = e$srmr, AIC = e$aic, BIC = e$bic,
                 N_params = e$n_params, Status = e$status,
                 stringsAsFactors = FALSE)
    }))
    datatable(tbl, options = list(dom = "t", pageLength = 20), rownames = FALSE)
  })

  output$lrt_model1_ui <- renderUI({
    req(rv$model_registry)
    nms <- names(rv$model_registry)
    if (length(nms) < 2) return(p(class = "hint", "Save at least 2 models."))
    selectInput("lrt_m1", "Model 1 (constrained):", choices = nms)
  })

  output$lrt_model2_ui <- renderUI({
    req(rv$model_registry)
    nms <- names(rv$model_registry)
    if (length(nms) < 2) return(NULL)
    selectInput("lrt_m2", "Model 2 (unconstrained):", choices = rev(nms))
  })

  observeEvent(input$lrt_btn, {
    req(rv$model_registry, input$lrt_m1, input$lrt_m2)
    m1_nm <- input$lrt_m1; m2_nm <- input$lrt_m2
    if (m1_nm == m2_nm) { showNotification("Select two different models.", type = "warning"); return() }
    m1 <- rv$model_registry[[m1_nm]]
    m2 <- rv$model_registry[[m2_nm]]
    if (is.null(m1) || is.null(m2)) return()
    result <- tryCatch({
      lrt <- lavaan::lavTestLRT(m1$fit, m2$fit)
      list(table = lrt)
    }, error = function(e) list(error = e$message))
    if (!is.null(result$error)) {
      showNotification(paste("LRT error:", result$error), type = "error", duration = 20)
    } else {
      rv$lrt_result <- list(table = result$table, m1 = m1_nm, m2 = m2_nm)
      showNotification("LRT complete.", type = "message")
    }
  })

  output$lrt_result_ui <- renderUI({
    req(rv$lrt_result)
    lrt_df <- tryCatch(as.data.frame(rv$lrt_result$table), error = function(e) NULL)
    if (is.null(lrt_df)) return(div(class = "alert alert-danger", "LRT result unavailable."))
    tagList(
      br(),
      h6(sprintf("LRT: %s vs. %s", rv$lrt_result$m1, rv$lrt_result$m2)),
      DTOutput("lrt_table")
    )
  })

  output$lrt_table <- renderDT({
    req(rv$lrt_result)
    lrt_df <- tryCatch(as.data.frame(rv$lrt_result$table), error = function(e) NULL)
    if (is.null(lrt_df)) return(datatable(data.frame()))
    # Round numeric columns
    for (col in names(lrt_df)) {
      if (is.numeric(lrt_df[[col]])) lrt_df[[col]] <- round(lrt_df[[col]], 4)
    }
    datatable(lrt_df, options = list(dom = "t", pageLength = 10), rownames = TRUE)
  })

  # ── Mediation UI ───────────────────────────────────────────────────────────

  # Simple mediation selects
  output$med_x_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("med_x", "X (predictor):", choices = names(rv$latent_vars))
  })
  output$med_m_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("med_m", "M (mediator):", choices = names(rv$latent_vars))
  })
  output$med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("med_y", "Y (outcome):", choices = rev(names(rv$latent_vars)))
  })

  # Parallel mediation selects
  output$par_med_x_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("par_med_x", "X (predictor):", choices = names(rv$latent_vars))
  })
  output$par_med_ms_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput("par_med_ms", "M variables (select 2+):", choices = names(rv$latent_vars))
  })
  output$par_med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("par_med_y", "Y (outcome):", choices = rev(names(rv$latent_vars)))
  })

  # Serial mediation selects
  output$ser_med_x_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("ser_med_x", "X:", choices = names(rv$latent_vars))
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

  # Syntax preview
  output$med_syntax_preview <- renderText({
    type <- input$med_type %||% "simple"
    lv   <- names(rv$latent_vars)
    if (length(lv) == 0) return("# Define latent variables first.")

    if (type == "simple") {
      x <- input$med_x %||% "X"; m <- input$med_m %||% "M"; y <- input$med_y %||% "Y"
      paste0(m, " ~ a * ", x, "\n",
             y, " ~ b * ", m, " + cp * ", x, "\n",
             "ind := a * b\n",
             "tot := a * b + cp")
    } else if (type == "parallel") {
      x  <- input$par_med_x  %||% "X"
      ms <- input$par_med_ms %||% character(0)
      y  <- input$par_med_y  %||% "Y"
      if (length(ms) == 0) return("# Select at least 2 mediators.")
      lines <- character(0)
      ind_terms <- character(0)
      for (j in seq_along(ms)) {
        lines     <- c(lines, sprintf("%s ~ a%d * %s", ms[j], j, x))
        lines     <- c(lines, sprintf("%s ~ b%d * %s", y, j, ms[j]))
        ind_terms <- c(ind_terms, sprintf("a%d * b%d", j, j))
      }
      lines <- c(lines, sprintf("%s ~ cp * %s", y, x))
      lines <- c(lines, paste0("total_ind := ", paste(ind_terms, collapse = " + ")))
      lines <- c(lines, paste0("tot := ", paste(ind_terms, collapse = " + "), " + cp"))
      paste(lines, collapse = "\n")
    } else if (type == "serial") {
      x  <- input$ser_med_x  %||% "X"
      m1 <- input$ser_med_m1 %||% "M1"
      m2 <- input$ser_med_m2 %||% "M2"
      y  <- input$ser_med_y  %||% "Y"
      paste0(m1, " ~ a * ", x, "\n",
             m2, " ~ d * ", m1, "\n",
             y,  " ~ b * ", m2, " + cp * ", x, "\n",
             "ind_serial := a * d * b\n",
             "tot := a * d * b + cp")
    }
  })

  observeEvent(input$add_med_path_btn, {
    type <- input$med_type %||% "simple"

    if (type == "simple") {
      req(input$med_x, input$med_m, input$med_y)
      x <- input$med_x; m <- input$med_m; y <- input$med_y
      if (x == m || m == y || x == y) {
        showNotification("X, M, and Y must all be different variables.", type = "warning"); return()
      }
      existing <- sapply(rv$med_paths, function(p)
        !is.null(p$type) && p$type == "simple" && p$x == x && p$m == m && p$y == y)
      if (any(existing)) { showNotification("This path is already added.", type = "warning"); return() }
      rv$med_paths <- c(rv$med_paths, list(list(type = "simple", x = x, m = m, y = y)))
      showNotification(sprintf("Added simple: %s -> %s -> %s", x, m, y), type = "message")

    } else if (type == "parallel") {
      req(input$par_med_x, input$par_med_ms, input$par_med_y)
      x <- input$par_med_x; ms <- input$par_med_ms; y <- input$par_med_y
      if (length(ms) < 2) {
        showNotification("Select at least 2 mediators for parallel mediation.", type = "warning"); return()
      }
      rv$med_paths <- c(rv$med_paths, list(list(type = "parallel", x = x, ms = ms, y = y)))
      showNotification(sprintf("Added parallel: %s -> {%s} -> %s", x, paste(ms, collapse=","), y),
                       type = "message")

    } else if (type == "serial") {
      req(input$ser_med_x, input$ser_med_m1, input$ser_med_m2, input$ser_med_y)
      x <- input$ser_med_x; m1 <- input$ser_med_m1; m2 <- input$ser_med_m2; y <- input$ser_med_y
      vars_check <- c(x, m1, m2, y)
      if (length(unique(vars_check)) < 4) {
        showNotification("X, M1, M2, and Y must all be different.", type = "warning"); return()
      }
      rv$med_paths <- c(rv$med_paths, list(list(type = "serial", x = x, m1 = m1, m2 = m2, y = y)))
      showNotification(sprintf("Added serial: %s -> %s -> %s -> %s", x, m1, m2, y),
                       type = "message")
    }
  })

  observeEvent(input$clear_med_paths_btn, { rv$med_paths <- list(); rv$med_result <- NULL })

  output$med_paths_display_ui <- renderUI({
    paths <- rv$med_paths
    if (length(paths) == 0)
      return(tags$small(class = "hint", "No mediation paths defined yet."))
    tagList(
      tags$b("Defined chains:"),
      tagList(lapply(paths, function(p) {
        ptype <- if (!is.null(p$type)) p$type else "simple"
        label <- if (ptype == "simple") {
          sprintf("Simple: %s -> %s -> %s", p$x, p$m, p$y)
        } else if (ptype == "parallel") {
          sprintf("Parallel: %s -> {%s} -> %s", p$x, paste(p$ms, collapse=", "), p$y)
        } else if (ptype == "serial") {
          sprintf("Serial: %s -> %s -> %s -> %s", p$x, p$m1, p$m2, p$y)
        } else "Unknown"
        div(style = "font-family:monospace; font-size:12px; padding:2px 0;", label)
      }))
    )
  })

  observeEvent(input$run_mediation_btn, {
    req(rv$df, rv$cfa_model, length(rv$med_paths) > 0)
    use_boot <- isTRUE(input$med_use_bootstrap)
    n_boot   <- input$n_bootstrap %||% 200L
    withProgress(
      message = if (use_boot) sprintf("Bootstrapping mediation (%d samples)...", n_boot)
                else "Fitting mediation model (delta-method SEs)...",
      detail  = "Please wait.",
      value   = 0.1, {
        result <- run_mediation_sem(rv$cfa_model, rv$df, rv$ordinal_cols,
                                    rv$estimator, rv$missing_choice,
                                    rv$med_paths, n_bootstrap = n_boot,
                                    use_bootstrap = use_boot)
        setProgress(0.95)
      }
    )
    if (!is.null(result$error)) {
      showNotification(paste("Mediation error:", result$error), type = "error", duration = 30)
    } else {
      rv$med_result <- result
      showNotification("Mediation fitted.", type = "message")
    }
  })

  output$mediation_results_ui <- renderUI({
    req(rv$med_result)
    if (!is.null(rv$med_result$error))
      return(div(class = "alert alert-danger", rv$med_result$error))

    # Show estimator note if WLS was overridden
    note_ui <- if (!is.null(rv$med_result$estimator_note)) {
      div(class = "alert alert-info",
          tags$b("Note on estimator: "),
          rv$med_result$estimator_note)
    } else NULL

    tagList(
      note_ui,
      h6(if (isTRUE(rv$med_result$use_bootstrap))
           "Indirect and total effects (bootstrapped 95% BCA CI):"
         else
           "Indirect and total effects (delta-method 95% CI):"),
      tags$p(class = "hint",
        "ind# = indirect; ind#_# = parallel indirect; ind_serial# = serial indirect;",
        " tot# = total. Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
      DTOutput("mediation_table")
    )
  })

  output$mediation_table <- renderDT({
    req(rv$med_result, !is.null(rv$med_result$table))
    datatable(add_row_order(rv$med_result$table),
              options = list(dom = "t", pageLength = 20, order = list(list(0, "asc"))),
              rownames = FALSE) |>
      style_sig("Sig")
  })

  output$sem_path_diagram <- renderPlot({
    req(rv$sem_fit)
    tryCatch(draw_sem_diagram(rv$sem_fit, diagram_settings_from_input(input, "sem"),
                             rv$variable_labels), error = function(e) {
      plot.new(); text(0.5, 0.5, paste("Diagram error:", e$message), cex = 0.9)
    })
  }, height = 680, res = 100)

  observeEvent(input$proceed_to_mod_btn, { nav_and_scroll("tab_moderation") })

  }), envir = server_env)
}
