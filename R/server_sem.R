#' @include app_init.R
NULL

server_sem <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  # ── Tab 4: SEM ─────────────────────────────────────────────────────────────
  # NOTE ON DYNAMIC IDS: see the identical comment in server_scales.R.

  output$sem_path_pred_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("sem_pred"), "Predictors", choices = names(rv$latent_vars), multiple = TRUE)
  })

  output$sem_path_out_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("sem_out"), "Outcome", choices = rev(names(rv$latent_vars)))
  })

  # The path in words, before it becomes syntax.
  output$sem_path_sentence_ui <- renderUI({
    pred <- setdiff(input$sem_pred, input$sem_out)
    if (!length(pred) || is.null(input$sem_out)) return(p(class = "hint", "Pick at least one construct on each side."))
    p(class = "sem-path-sentence", "Your hypothesis: ", tags$b(paste(pred, collapse = " and ")),
      if (length(pred) > 1) " affect " else " affects ", tags$b(input$sem_out, .noWS = "after"), ".")
  })

  observeEvent(input$add_path_btn, {
    pred <- setdiff(input$sem_pred, input$sem_out); out <- input$sem_out
    if (!length(pred) || is.null(out)) {
      showNotification("Pick two different constructs: one that affects and one that is affected.", type = "warning"); return()
    }
    new_path <- paste0(out, " ~ ", paste(pred, collapse = " + "))
    cur   <- trimws(input$sem_paths %||% "")
    lines <- Filter(nchar, trimws(strsplit(cur, "\n")[[1]]))
    idx   <- grep(paste0("^\\s*", out, "\\s*~\\s"), lines)
    if (length(idx) > 0) {
      old_preds <- trimws(gsub(paste0("^\\s*", out, "\\s*~\\s*"), "", lines[idx[1]]))
      all_preds <- unique(c(trimws(strsplit(old_preds, "\\s*\\+\\s*")[[1]]), pred))
      lines[idx[1]] <- paste0(out, " ~ ", paste(all_preds, collapse = " + "))
    } else lines <- c(lines, new_path)
    # gui_paths mirrors the whole textarea (typed lines included): the restore observer
    # below writes gui_paths back into it, which used to erase anything typed by hand.
    rv$gui_paths <- lines
    updated <- paste(lines, collapse = "\n")
    updateTextAreaInput(session, "sem_paths", value = updated)
    # Non-blocking heads-up: a reciprocal pair here (A~B and B~A) is exactly
    # what later makes moderation's modsem fit fail with a cryptic
    # "non-recursive" error, so surface it at the source instead.
    if (model_has_cycle(paste(c(rv$cfa_model, updated), collapse = "\n"))) {
      showNotification("Heads up: this creates a feedback loop (a reciprocal path) between two variables. Some downstream fits (e.g. moderation) require a non-recursive model.", type = "warning", duration = 12)
    }
  })

  observeEvent(input$add_cov_btn, {
    pred <- input$sem_pred; out <- input$sem_out
    if (is.null(pred) || length(pred) == 0 || is.null(out)) return()
    # One covariance line per selected variable (excluding self-covariance)
    cov_strs <- vapply(pred[pred != out], function(p) paste0(out, " ~~ ", p), character(1))
    if (length(cov_strs) == 0) {
      showNotification("Select at least one variable different from the outcome for covariance.", type = "warning"); return()
    }
    cur   <- trimws(input$sem_paths %||% "")
    lines <- unique(c(Filter(nchar, trimws(strsplit(cur, "\n")[[1]])), cov_strs))
    rv$gui_paths <- lines
    updateTextAreaInput(session, "sem_paths", value = paste(lines, collapse = "\n"))
  })

  observeEvent(input$clear_gui_paths_btn, {
    rv$gui_paths <- character(0)
    updateTextAreaInput(session, "sem_paths", value = "")
  })

  # Cross-module restore only: mirrors rv$gui_paths into this module's own
  # "sem_paths" textarea whenever something OUTSIDE this file changes it (a
  # project/session restore, or the CFA module resetting it via
  # goto_page()'s sibling proceed_to_sem_btn handler) — those callers used to
  # push into "sem_paths" directly, which breaks once this module is namespaced.
  # The three same-module handlers above already keep the textarea in sync
  # themselves and don't need this (a redundant, harmless extra sync when they fire).
  observeEvent(rv$gui_paths, {
    updateTextAreaInput(session, "sem_paths", value = paste(rv$gui_paths %||% character(0), collapse = "\n"))
  }, ignoreInit = TRUE)

  # Projects saved before typed lines were kept have a fitted model but no gui_paths:
  # rebuild the box from the model, so that it can be refitted after reopening.
  observeEvent(rv$sem_fit, {
    if (length(rv$gui_paths) || nzchar(trimws(input$sem_paths %||% ""))) return()
    split_lines <- function(x) trimws(unlist(strsplit(x %||% "", "\n")))
    lines <- setdiff(split_lines(rv$sem_model), split_lines(rv$cfa_model))
    lines <- lines[grepl("~", lines) & !grepl("=~", lines)]
    if (length(lines)) rv$gui_paths <- lines
  })

  output$gui_paths_display <- renderUI({
    gp <- rv$gui_paths
    if (length(gp) == 0) return(NULL)
    read <- function(line) {
      if (grepl("~~", line)) return(sub("\\s*~~\\s*", " correlates with ", line))
      if (grepl("=~|:=", line) || !grepl("~", line)) return(line)
      sides <- trimws(strsplit(line, "~")[[1]])
      paste(sides[1], "is predicted by", gsub("\\s*\\+\\s*", ", ", sides[2]))
    }
    tags$ul(class = "sem-path-readback", lapply(gp, function(x) tags$li(read(x))))
  })

  record_sem <- function(paths) {
    record_spec(rv, "sem")
    log_decision(rv, "SEM", "Structural model", paths)
  }
  output$sem_stale_ui <- renderUI({
    stale <- stale_analyses(rv)
    tagList(if (stale[["sem"]]) stale_banner("the structural model"),
            if (stale[["mediation"]]) stale_banner("mediation"))
  })
  output$sem_findings_ui <- renderUI({
    req(rv$sem_fit)
    finding_list(explain_paths(rv$sem_fit))
  })

  observeEvent(input$fit_sem_btn, {
    req(rv$df, rv$latent_vars)
    struct <- trimws(input$sem_paths %||% "")
    if (!nzchar(struct)) { showNotification("Add at least one path first.", type = "warning"); return() }
    # Projects and sessions keep the box through gui_paths, so typed lines go there too.
    rv$gui_paths <- Filter(nchar, trimws(strsplit(struct, "\n")[[1]]))
    full_model <- paste(c(rv$cfa_model, struct), collapse = "\n")
    result <- fit_sem_model(full_model, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice)
    if (is_lav(result)) {
      rv$sem_model <- full_model
      rv$sem_fit   <- result
      rv$sem_extra <- character(0)
      record_sem(paste(rv$gui_paths, collapse = "; "))
      warn_if_unusable(result)
    } else showNotification(paste("SEM error:", result$error), type = "error", duration = 20)
  })

  output$sem_fit_ui <- renderUI({
    req(rv$sem_fit)
    fit_row_ui(get_fit_indices(rv$sem_fit), "", sum(lavaan::lavInspect(rv$sem_fit, "nobs")), length(rv$sem_extra %||% character(0)) + length(rv$cfa_extra %||% character(0)))
  })

  output$sem_paths_table <- renderDT({
    req(rv$sem_fit)
    param_dt(param_table(rv$sem_fit, c("~", ":="), rv$variable_labels))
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
    if (is.null(mi)) { showNotification("No change would improve the model noticeably.", type = "message"); return() }
    show_mi_modal(session, mi, "confirm_sem_mi_btn", rv$variable_labels)
  })
  observeEvent(input$confirm_sem_mi_btn, {
    req(rv$sem_fit, rv$df)
    mi <- get_structural_mi(rv$sem_fit, names(rv$latent_vars), rv$sem_extra)
    reason <- read_mi_reason(input)
    req(mi, reason)
    removeModal()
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
      record_spec(rv, "sem")
      log_decision(rv, "SEM", paste("Added", new_p), "Suggested by a modification index", reason, needs_reason = TRUE)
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
    retract_decision(rv, "SEM", paste("Added", prev$added))
    showNotification(paste("Undone:", prev$added), type = "message")
  })

  output$sem_mi_added_ui <- renderUI({
    hist <- rv$sem_model_history
    if (length(hist) == 0) return(NULL)
    added_params <- sapply(hist, `[[`, "added")
    tagList(
      br(),
      div(class = "alert alert-info",
        tags$b("Added so far: "), paste(added_params, collapse = ", "), "."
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
    log_decision(rv, "SEM", paste("Saved model", nm), gsub("\n+", "; ", paste(rv$gui_paths, collapse = "; ")))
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
    selectInput(session$ns("lrt_m1"), "Model 1 (constrained):", choices = nms)
  })

  output$lrt_model2_ui <- renderUI({
    req(rv$model_registry)
    nms <- names(rv$model_registry)
    if (length(nms) < 2) return(NULL)
    selectInput(session$ns("lrt_m2"), "Model 2 (unconstrained):", choices = rev(nms))
  })

  observeEvent(input$lrt_btn, {
    req(rv$model_registry, input$lrt_m1, input$lrt_m2)
    m1_nm <- input$lrt_m1; m2_nm <- input$lrt_m2
    if (m1_nm == m2_nm) { showNotification("Select two different models.", type = "warning"); return() }
    m1 <- rv$model_registry[[m1_nm]]
    m2 <- rv$model_registry[[m2_nm]]
    if (is.null(m1) || is.null(m2)) return()
    result <- tryCatch({
      lrt <- lavaan::lavTestLRT(m1$fit, m2$fit, model.names = c(m1_nm, m2_nm))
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
      DTOutput(session$ns("lrt_table"))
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
    selectInput(session$ns("med_x"), "X (predictor):", choices = names(rv$latent_vars))
  })
  output$med_m_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("med_m"), "M (mediator):", choices = names(rv$latent_vars))
  })
  output$med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("med_y"), "Y (outcome):", choices = rev(names(rv$latent_vars)))
  })

  # Parallel mediation selects
  output$par_med_x_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("par_med_x"), "X (predictor):", choices = names(rv$latent_vars))
  })
  output$par_med_ms_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput(session$ns("par_med_ms"), "M variables (select 2+):", choices = names(rv$latent_vars))
  })
  output$par_med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("par_med_y"), "Y (outcome):", choices = rev(names(rv$latent_vars)))
  })

  # Serial mediation selects
  output$ser_med_x_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("ser_med_x"), "X:", choices = names(rv$latent_vars))
  })
  output$ser_med_m1_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("ser_med_m1"), "M1:", choices = names(rv$latent_vars))
  })
  output$ser_med_m2_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("ser_med_m2"), "M2:", choices = rev(names(rv$latent_vars)))
  })
  output$ser_med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("ser_med_y"), "Y:", choices = rev(names(rv$latent_vars)))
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
      # Same duplicate-chain check as the "simple" branch above — without this,
      # re-clicking "Add path" with an unchanged selection silently queued up
      # repeat chains that run_mediation_sem() would fit and report redundantly.
      existing <- sapply(rv$med_paths, function(p)
        !is.null(p$type) && p$type == "parallel" && identical(p$x, x) &&
          setequal(p$ms, ms) && identical(p$y, y))
      if (any(existing)) { showNotification("This path is already added.", type = "warning"); return() }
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
      existing <- sapply(rv$med_paths, function(p)
        !is.null(p$type) && p$type == "serial" && identical(p$x, x) &&
          identical(p$m1, m1) && identical(p$m2, m2) && identical(p$y, y))
      if (any(existing)) { showNotification("This path is already added.", type = "warning"); return() }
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
    div(class = "sem-chain-list",
      tags$b("Your chains"),
      tagList(lapply(paths, function(p) {
        ptype <- if (!is.null(p$type)) p$type else "simple"
        label <- if (ptype == "simple") {
          sprintf("%s \u2192 %s \u2192 %s", p$x, p$m, p$y)
        } else if (ptype == "parallel") {
          sprintf("%s \u2192 (%s) \u2192 %s", p$x, paste(p$ms, collapse=", "), p$y)
        } else if (ptype == "serial") {
          sprintf("%s \u2192 %s \u2192 %s \u2192 %s", p$x, p$m1, p$m2, p$y)
        } else "Unknown"
        div(label)
      }))
    )
  })

  observeEvent(input$run_mediation_btn, {
    req(rv$df, rv$cfa_model)
    if (!length(rv$med_paths)) { showNotification("Add a chain first: choose X, M and Y, then \u201cAdd this chain\u201d.", type = "warning"); return() }
    use_boot <- isTRUE(input$med_use_bootstrap)
    n_boot   <- input$n_bootstrap %||% 200L
    withProgress(
      message = if (use_boot) sprintf("Bootstrapping mediation (%d samples%s)...", n_boot,
                                      if (boot_workers(n_boot) > 1L) sprintf(" on %d cores", boot_workers(n_boot)) else "")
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
      result$n_bootstrap <- if (use_boot) n_boot else NULL
      rv$med_result <- result
      record_spec(rv, "mediation")
      log_decision(rv, "SEM", "Mediation", sprintf("%d chain%s, %s", length(rv$med_paths), if (length(rv$med_paths) == 1) "" else "s",
        if (use_boot) sprintf("%d bootstrap samples on %d core%s", as.integer(n_boot), result$workers, if (result$workers == 1L) "" else "s")
        else "delta-method intervals"))
      warn_if_unusable(result$fit)
    }
  })

  output$mediation_results_ui <- renderUI({
    req(rv$med_result)
    if (!is.null(rv$med_result$error))
      return(div(class = "alert alert-danger", rv$med_result$error))

    # Show estimator note if WLS was overridden
    note_ui <- if (!is.null(rv$med_result$estimator_note)) {
      div(class = "alert alert-info",
          tags$b("Note: "),
          rv$med_result$estimator_note)
    } else NULL

    tagList(
      h2("Indirect effects"),
      finding_list(explain_mediation(rv$med_result, rv$med_paths)),
      note_ui,
      h3(if (isTRUE(rv$med_result$use_bootstrap))
           "Indirect and total effects (95% percentile bootstrap CI):"
         else
           "Indirect and total effects (delta-method 95% CI):"),
      tags$p(class = "hint",
        "ind is an indirect effect and tot the total effect, numbered in the order of your chains."),
      DTOutput(session$ns("mediation_table"))
    )
  })

  output$mediation_table <- renderDT({
    req(rv$med_result, !is.null(rv$med_result$table))
    datatable(add_row_order(rv$med_result$table),
              options = list(dom = "t", pageLength = 20, order = list(list(0, "asc"))),
              rownames = FALSE) |>
      style_sig("Sig")
  })

  observe({
    settings <- diagram_settings_from_input(input, "sem")
    isolate(rv$diagram_settings <- utils::modifyList(rv$diagram_settings %||% list(), list(sem = settings)))
  })

  output$sem_path_diagram <- renderPlot({
    req(rv$sem_fit)
    tryCatch(draw_sem_diagram(rv$sem_fit, diagram_settings_from_input(input, "sem"),
                             rv$variable_labels), error = function(e) {
      plot.new(); text(0.5, 0.5, paste("Diagram error:", e$message), cex = 0.9)
    })
  }, height = 680, res = 100)

  # See the identical comment in server_cfa.R: reactively mirrors shared rv
  # state into this module's own UI instead of letting server_data.R's
  # upload/restore handlers or projects_server.R push into it directly.
  observeEvent(list(rv$df, rv$variable_labels), {
    req(rv$df)
    updateSelectInput(session, "sem_inv_group_var",
                      choices = variable_choice_map(names(rv$df), rv$variable_labels))
  }, ignoreInit = TRUE)

  # ── Measurement Invariance — SEM level ────────────────────────────────────
  # Relocated from server_moderation.R: every input/output below is declared in
  # mod_sem.R's Invariance section, not mod_moderation.R — see the Phase C
  # cross-module reference audit (Finding 0). Shares render_cfa_inv_fit_dt()/
  # render_cfa_inv_diff_dt() would be a nicer factoring, but those now live inside
  # server_cfa.R's own moduleServer scope once modularized, so this SEM module
  # keeps its own copies rather than reaching across module boundaries for them.

  render_sem_inv_fit_dt <- function(fit_tbl) {
    fit_tbl <- inv_display_table(fit_tbl)
    dt <- datatable(fit_tbl, options = list(dom = "t", pageLength = 6, ordering = FALSE,
                    columnDefs = list(list(className = "dt-right", targets = 1:7))), rownames = FALSE)
    if ("Status" %in% names(fit_tbl)) {
      dt <- formatStyle(dt, "Status",
        backgroundColor = styleEqual(c("FAILED"), c("#fff3cd")),
        fontWeight      = styleEqual(c("FAILED"), c("bold")))
    }
    dt
  }
  render_sem_inv_diff_dt <- function(diff_tbl) {
    diff_tbl <- inv_display_table(diff_tbl)
    dt <- datatable(diff_tbl, options = list(dom = "t", pageLength = 4, scrollX = TRUE, ordering = FALSE),
                    rownames = FALSE)
    color_verdict_col <- function(dt, col) {
      if (!col %in% names(diff_tbl)) return(dt)
      vals <- diff_tbl[[col]]
      fail_v <- unique(vals[grepl("FAIL", vals)])
      pass_v <- unique(vals[grepl("PASS", vals)])
      cant_v <- unique(vals[grepl("Cannot|—", vals)])
      all_v  <- c(fail_v, pass_v, cant_v)
      cols_v <- c(rep("#c62828", length(fail_v)), rep("#2e7d32", length(pass_v)),
                  rep("#888888", length(cant_v)))
      if (length(all_v) > 0)
        dt <- formatStyle(dt, col, color = styleEqual(all_v, cols_v), fontWeight = "bold")
      dt
    }
    dt <- color_verdict_col(dt, "CFI verdict")
    dt <- color_verdict_col(dt, "RMSEA verdict")
    dt <- color_verdict_col(dt, "Overall")
    if ("χ² verdict" %in% names(diff_tbl)) {
      fail_v <- unique(diff_tbl[["χ² verdict"]][grepl("FAIL", diff_tbl[["χ² verdict"]])])
      if (length(fail_v) > 0)
        dt <- formatStyle(dt, "χ² verdict",
                          color = styleEqual(fail_v, rep("#e65100", length(fail_v))),
                          fontWeight = "bold")
    }
    dt
  }

  observeEvent(input$run_sem_inv_btn, {
    req(rv$df, input$sem_inv_group_var, rv$sem_model)
    group_var <- input$sem_inv_group_var
    inv_type  <- input$sem_inv_type %||% "sem"

    withProgress(message = sprintf("Running %s invariance tests (all steps)...", toupper(inv_type)),
                 value = 0.1, {
      setProgress(0.15, detail = "Configural model...")
      inv <- run_invariance_tests(rv$sem_model, rv$df, group_var, rv$ordinal_cols,
                                   rv$estimator, rv$missing_choice, type = inv_type)
      setProgress(0.7, detail = "Summarising...")
      summ <- summarise_invariance(inv)
      setProgress(0.95)
    })

    failed_steps <- names(summ$step_errors)
    if (length(failed_steps) > 0) {
      for (nm in failed_steps) {
        showNotification(
          sprintf("Invariance step '%s' failed: %s. Shown in yellow — interpret with caution.",
                  nm, summ$step_errors[[nm]]),
          type = "warning", duration = 20
        )
      }
    }

    inv_interp <- interpret_invariance(summ$diff_table)
    rv$invariance_result <- c(
      summ[c("fit_table","diff_table","fits")],
      list(conclusion            = inv_interp$text,
           inv_level_decisions   = inv_interp$level_decisions,
           structural_comparison = NULL,
           group_var             = group_var,
           step_errors           = summ$step_errors,
           categorical           = inv$categorical,
           model                 = inv$model,
           type                  = inv$type)
    )
    n_ok    <- sum(rv$invariance_result$fit_table$Status != "FAILED")
    n_total <- nrow(rv$invariance_result$fit_table)
    showNotification(
      sprintf("Invariance tests complete (%d/%d steps succeeded).", n_ok, n_total),
      type = if (n_ok == n_total) "message" else "warning"
    )
  })

  output$sem_inv_fit_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    tagList(
      h6("Fit indices by model:"),
      DTOutput(session$ns("sem_inv_fit_table_out")),
      { conf <- rv$invariance_result$fits[[1]]
        if (inherits(conf, "lavaan")) finding_list(Filter(Negate(is.null), list(overfit_check(get_fit_indices(conf),
          length(rv$sem_extra %||% character(0)) + length(rv$cfa_extra %||% character(0))))), "Configural model") },
      br()
    )
  })
  output$sem_inv_fit_table_out <- renderDT({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    render_sem_inv_fit_dt(rv$invariance_result$fit_table)
  })
  output$sem_inv_diff_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    tagList(
      h6("Difference tests (primary: CFI drop > .01; chi-sq is sensitive to N — see Note column):"),
      DTOutput(session$ns("sem_inv_diff_table_out")),
      br()
    )
  })
  output$sem_inv_diff_table_out <- renderDT({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    render_sem_inv_diff_dt(rv$invariance_result$diff_table)
  })
  output$sem_inv_interpret_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$conclusion)
    txt  <- rv$invariance_result$conclusion
    decs <- rv$invariance_result$inv_level_decisions
    is_cat <- isTRUE(rv$invariance_result$categorical)
    descs_local <- if (is_cat) list(
      Configural = "Same factor structure across groups; loadings, thresholds and intercepts may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings, thresholds and intercepts equal; latent mean comparisons valid.",
      Strict     = "Loadings, thresholds, intercepts, and residual variances all equal across groups."
    ) else list(
      Configural = "Same factor structure across groups; loadings/intercepts may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and intercepts equal; latent mean comparisons valid.",
      Strict     = "Loadings, intercepts, and residual variances all equal across groups."
    )
    param_note <- if (is_cat)
      div(class = "alert alert-info", style = "font-size:0.85em; padding:6px 10px;",
        "Ordinal/categorical indicators detected: Scalar constrains ", tags$b("thresholds and intercepts"),
        ", and Strict uses ", tags$b("'theta' parameterization"),
        " so residual variances are meaningfully constrained ",
        tags$a(href = "https://doi.org/10.1080/10705511.2019.1602776", target = "_blank",
               style = "color:inherit;", "(Svetina, Rutkowski, & Rutkowski, 2020)"), ".")
    else NULL
    make_inv_level_cards <- function(decs) {
      if (is.null(decs)) return(NULL)
      tagList(lapply(names(decs), function(lv) {
        d      <- decs[[lv]]
        status <- d$status %||% "untestable"
        icon_lbl <- switch(status,
          supported         = "✓ Supported (ΔCFI/ΔRMSEA criteria met)",
          supported_caution = "⚠ Criteria met but prior level rejected — see caution",
          rejected          = "✗ Not supported (ΔCFI/ΔRMSEA criteria — NOT Δχ² p-value)",
          untestable        = "— Not testable (model failed or not tested)"
        )
        bg_col     <- switch(status,
          supported         = "#e8f5e9",
          supported_caution = "#fff8e1",
          rejected          = "#ffebee",
          "#f5f5f5")
        border_col <- switch(status,
          supported         = "#2e7d32",
          supported_caution = "#f57f17",
          rejected          = "#c62828",
          "#9e9e9e")
        div(style = sprintf(
              "background:%s; border-left:4px solid %s; padding:8px 12px; margin:4px 0; border-radius:4px;",
              bg_col, border_col),
          tags$b(lv), " — ", icon_lbl, br(),
          tags$small(descs_local[[lv]] %||% ""),
          if (!is.null(d$reason) && nzchar(d$reason))
            tags$small(class = "hint", style = "display:block; margin-top:3px;",
                       paste0("[", d$reason, "]"))
        )
      }))
    }
    level_cards <- make_inv_level_cards(decs)
    crit_note   <- inv_criteria_note(rv$invariance_result)
    tagList(
      h6("Interpretation:"),
      param_note,
      crit_note,
      div(class = "alert alert-info", style = "white-space: pre-wrap;", txt),
      if (!is.null(level_cards)) tagList(h6("Per-level decisions:"), level_cards)
    )
  })

  # SEM-prefixed ids (sem_run_struct_compare_btn / sem_struct_compare_result_ui /
  # ...) — see the identical comment in server_cfa.R about the duplicate-id bug
  # this fixes.
  output$sem_struct_compare_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$group_var)
    div(class = "result-card",
      h6("Compare structural paths across groups"),
      tags$p(class = "hint",
        "With loadings equal across groups (metric invariance), all paths are first constrained equal together, then each path on its own.",
        " A significant test means that path differs between groups: the grouping variable moderates it."),
      actionButton(session$ns("sem_run_struct_compare_btn"), "Compare paths across groups",
                   class = "btn-outline-primary btn-block"),
      br(),
      uiOutput(session$ns("sem_struct_compare_result_ui"))
    )
  })

  observeEvent(input$sem_run_struct_compare_btn, {
    req(rv$invariance_result, rv$df)
    if (is.null(rv$sem_model) || !nzchar(trimws(rv$sem_model))) {
      showNotification("Build and fit a SEM model in Tab 4 first.", type = "warning")
      return()
    }
    group_var <- rv$invariance_result$group_var
    withProgress(message = "Comparing structural paths across groups...", value = 0.2, {
      sc <- run_structural_comparison(rv$sem_model, rv$df, group_var, rv$ordinal_cols,
                                      rv$estimator, rv$missing_choice)
      setProgress(0.9)
    })
    if (!is.null(sc$error)) {
      showNotification(paste("Structural comparison failed:", sc$error), type = "error")
      return()
    }
    rv$invariance_result$structural_comparison <- sc
    showNotification("Structural comparison complete.", type = "message")
  })

  output$sem_struct_compare_result_ui <- renderUI({
    sc <- rv$invariance_result$structural_comparison
    if (is.null(sc)) return(NULL)
    if (!is.null(sc$error))
      return(div(class = "alert alert-danger", sc$error))

    lrt_ui <- if (!is.null(sc$lrt)) {
      lrt_df <- as.data.frame(sc$lrt)
      chi <- lrt_df[["Chisq diff"]][2]; ddf <- lrt_df[["Df diff"]][2]; p_val2 <- lrt_df[["Pr(>Chisq)"]][2]
      tagList(
        h6("All paths at once"),
        finding_list(list(finding(if (isTRUE(p_val2 < .05)) "ok" else "info",
          sprintf("%s: \u0394\u03c7\u00b2(%d) = %s, %s",
                  if (isTRUE(p_val2 < .05)) "The structural paths differ across groups" else "The structural paths do not differ clearly across groups",
                  as.integer(ddf), num(chi, 2), pval(p_val2)),
          "Model with every path equal across groups against the model with paths free (loadings equal in both).",
          plain = if (isTRUE(p_val2 < .05)) "At least one relation is stronger or weaker in some groups: the grouping variable moderates it." else NULL))))
    } else p("The likelihood-ratio test could not be computed.")

    params_ui <- if (!is.null(sc$params)) {
      tagList(
        h6("Paths in each group"),
        DTOutput(session$ns("sem_struct_compare_params_dt"))
      )
    } else NULL

    per_path_ui <- if (!is.null(sc$per_path)) tagList(
      h6("Path by path: each path constrained equal on its own"),
      finding_list(explain_path_comparison(sc$per_path)),
      DTOutput(session$ns("sem_per_path_dt"))) else NULL

    tagList(lrt_ui, br(), per_path_ui, br(), params_ui)
  })

  output$sem_per_path_dt <- renderDT({
    pp <- rv$invariance_result$structural_comparison$per_path; req(pp)
    tab <- pp
    for (j in grep("^\u03b2", names(tab))) tab[[j]] <- num(tab[[j]], 3)
    tab$ChiSq <- num(tab$ChiSq, 2); tab$df <- as.integer(tab$df)
    tab$p <- vapply(tab$p, apa_p, ""); tab$p_holm <- vapply(tab$p_holm, apa_p, "")
    names(tab)[names(tab) == "ChiSq"] <- "\u0394\u03c7\u00b2"; names(tab)[names(tab) == "p_holm"] <- "p (Holm)"
    datatable(tab, options = list(dom = "t", ordering = FALSE, columnDefs = list(list(className = "dt-right", targets = seq_len(ncol(tab) - 1)))), rownames = FALSE)
  })

  # ── Latent means across groups (needs scalar invariance) ──
  output$sem_latent_means_ui <- renderUI({
    inv <- rv$invariance_result; req(inv, inv$group_var)
    scalar <- inv$fits$Scalar
    if (!inherits(scalar, "lavaan")) return(NULL)
    lm <- tryCatch(compare_latent_means(scalar), error = function(e) NULL); req(lm)
    status <- inv$inv_level_decisions$Scalar$status %||% "unknown"
    div(class = "result-card",
      h6("Latent means across groups"),
      finding_list(c(
        if (status %in% c("rejected", "untestable")) list(finding("attention", "Scalar invariance was not supported",
          "Latent means are only comparable when intercepts (or thresholds) are equal across groups; free the non-invariant ones (partial invariance) before comparing.",
          refs = "byrne_partial")),
        explain_latent_means(lm))),
      DTOutput(session$ns("sem_latent_means_dt")))
  })
  output$sem_latent_means_dt <- renderDT({
    lm <- compare_latent_means(rv$invariance_result$fits$Scalar); req(lm)
    tab <- data.frame(Factor = lm$Factor, Comparison = lm$Comparison, Difference = num(lm$Difference, 3), SE = num(lm$SE, 3),
                      z = num(lm$z, 2), p = vapply(lm$p, apa_p, ""), d = num(lm$d, 2), check.names = FALSE)
    datatable(tab, options = list(dom = "t", ordering = FALSE, columnDefs = list(list(className = "dt-right", targets = 2:6))), rownames = FALSE)
  })

  output$sem_struct_compare_params_dt <- renderDT({
    sc <- rv$invariance_result$structural_comparison
    req(!is.null(sc), !is.null(sc$params))
    pe <- sc$params[sc$params$op == "~", ]
    groups <- lavaan::lavInspect(sc$fit_free, "group.label")
    tab <- data.frame(Group = groups[pe$group], Path = sprintf("%s \u2192 %s", pe$rhs, pe$lhs),
                      b = num(pe$est, 3), SE = num(pe$se, 3), z = num(pe$z, 2), p = vapply(pe$pvalue, apa_p, ""),
                      `95% CI` = sprintf("[%s, %s]", num(pe$ci.lower, 2), num(pe$ci.upper, 2)),
                      check.names = FALSE)
    tab[["\u03b2"]] <- num(pe$std.all, 2)
    datatable(tab, options = list(dom = "t", ordering = FALSE, pageLength = 100,
              columnDefs = list(list(className = "dt-right", targets = 2:7))), rownames = FALSE)
  })

  })
}
