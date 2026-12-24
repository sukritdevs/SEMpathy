#' @include app_init.R
NULL

server_moderation <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  # ── Tab 5: Moderation ──────────────────────────────────────────────────────
  # NOTE ON DYNAMIC IDS: see the identical comment in server_scales.R.

  # Shared by the three simple-slopes-table renderers below (was copy-pasted
  # identically in each one).
  bfmt_slope <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
  pfmt_slope <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)

  output$mod_var_selects_ui <- renderUI({
    req(rv$latent_vars)
    nms <- names(rv$latent_vars)

    # Try to pre-select X and Y from the fitted SEM model
    default_x <- nms[1]; default_y <- rev(nms)[1]
    if (!is.null(rv$sem_model)) {
      lines <- unlist(strsplit(rv$sem_model, "\n"))
      struct <- lines[grepl("~", lines) & !grepl("=~", lines) & nchar(trimws(lines)) > 0]
      if (length(struct) > 0) {
        lhs_vars <- trimws(sub("~.*", "", struct))
        rhs_raw  <- sub(".*~", "", struct)
        rhs_vars <- unique(trimws(unlist(strsplit(gsub("[+*]", " ", rhs_raw), "\\s+"))))
        rhs_vars <- rhs_vars[nchar(rhs_vars) > 0 & rhs_vars %in% nms]
        lhs_vars <- lhs_vars[lhs_vars %in% nms]
        pure_pred <- setdiff(rhs_vars, lhs_vars)
        if (length(pure_pred) > 0) default_x <- pure_pred[1]
        if (length(lhs_vars) > 0) default_y <- lhs_vars[length(lhs_vars)]
      }
    }

    # A refitted SEM rebuilds these; keep what the user had picked.
    kept <- function(current, default) if (!is.null(current) && current %in% nms) current else default
    default_x <- kept(isolate(input$mod_x), default_x)
    default_y <- kept(isolate(input$mod_y), default_y)

    tagList(
      selectInput(session$ns("mod_x"), "Predictor (X):", choices = nms, selected = default_x),
      selectInput(session$ns("mod_z"), "Moderator (Z):", choices = nms, selected = isolate(input$mod_z)),
      selectInput(session$ns("mod_y"), "Outcome (Y):",   choices = nms, selected = default_y)
    )
  })

  output$modsem_method_desc_ui <- renderUI({
    method <- input$modsem_method %||% DEFAULT_MODSEM_METHOD
    desc   <- MODSEM_DESC[[method]] %||% ""
    if (nchar(desc) == 0) return(NULL)
    p(class = "hint", desc)
  })

  observeEvent(input$fit_modsem_btn, {
    req(rv$df, rv$sem_model, input$mod_x, input$mod_z, input$mod_y)
    method    <- input$modsem_method %||% DEFAULT_MODSEM_METHOD
    if (anyDuplicated(c(input$mod_x, input$mod_z, input$mod_y))) {
      showNotification("Predictor, moderator and outcome must be three different variables.", type = "warning")
      return()
    }
    mod_mdl   <- inject_interaction(rv$sem_model, input$mod_y, input$mod_x, input$mod_z)
    if (model_has_cycle(mod_mdl)) {
      showNotification(
        paste0("This combination creates a feedback loop involving ", input$mod_y, ", ",
               input$mod_x, ", and ", input$mod_z,
               " — modsem requires a non-recursive (acyclic) structural model. ",
               "Check 'Build paths' for reciprocal paths involving these variables, ",
               "or choose a different outcome/predictor/moderator."),
        type = "error", duration = 30)
      return()
    }
    nodes     <- if (method == "lms") (input$lms_nodes %||% 24L) else 24L
    robust_se <- if (method == "lms") isTRUE(input$lms_robust_se)
                 else if (method == "qml") isTRUE(input$qml_robust_se) else FALSE
    adapt_q   <- if (method == "lms") (input$lms_adaptive %||% TRUE) else TRUE

    withProgress(
      message = paste("Running", toupper(method), "moderation analysis..."),
      detail  = "This may take 30 seconds to several minutes. Please wait.",
      value   = 0.1, {
        result <- run_modsem(mod_mdl, rv$df, method, nodes, robust_se, adapt_q)
        setProgress(0.95)
      }
    )

    if (is.list(result) && !is.null(result[["error"]])) {
      showNotification(paste("modsem error:", result[["error"]]), type = "error", duration = 30)
    } else {
      n_used <- modsem_rows_used(result)
      rv$modsem_result <- list(fit = result, method = method, model_string = mod_mdl,
                               x = input$mod_x, z = input$mod_z, y = input$mod_y,
                               n_used = n_used, n_total = nrow(rv$df),
                               h0 = modsem_h0_test(result, input$mod_y),
                               nonnormal = moderation_nonnormality(rv$df, unlist(rv$latent_vars[c(input$mod_x, input$mod_z)], use.names = FALSE)))
      rv$simple_slopes <- NULL; rv$jn_result <- NULL
      record_spec(rv, "moderation")
      log_decision(rv, "Moderation", sprintf("%s \u00d7 %s \u2192 %s", input$mod_x, input$mod_z, input$mod_y), toupper(method))
      # The rows used are on screen; only a loss of people needs a word straight away.
      if (isTRUE(n_used < nrow(rv$df)))
        showNotification(describe_rows_used(n_used, nrow(rv$df)), type = "warning", duration = 10)
    }
  })

  output$mod_stale_ui <- renderUI(if (stale_analyses(rv)[["moderation"]]) stale_banner("moderation"))
  output$slopes_findings_ui <- renderUI({
    req(rv$simple_slopes)
    finding_list(explain_slopes(rv$simple_slopes))
  })

  output$modsem_findings_ui <- renderUI({
    req(rv$modsem_result)
    finding_list(explain_interaction(rv$modsem_result))
  })

  output$modsem_rows_ui <- renderUI({
    result <- rv$modsem_result
    req(result, result$n_total)
    dropped <- !isTRUE(result$n_used >= result$n_total)
    div(class = paste("alert", if (dropped) "alert-warning" else "alert-info"),
        describe_rows_used(result$n_used, result$n_total))
  })

  output$modsem_summary <- renderPrint({
    req(rv$modsem_result)
    cat(summarise_modsem(rv$modsem_result$fit, rv$modsem_result$method))
  })

  observeEvent(input$run_simple_slopes_btn, {
    req(rv$modsem_result)
    slopes <- run_simple_slopes(rv$modsem_result$fit,
                                rv$modsem_result$x, rv$modsem_result$z, rv$modsem_result$y)
    if (!is.null(slopes$error)) {
      showNotification(slopes$error, type = "error", duration = 25)
      rv$simple_slopes <- NULL
    } else {
      rv$simple_slopes <- slopes
    }
  })

  output$slope_diff_test_ui <- renderUI({
    req(rv$simple_slopes)
    ss  <- rv$simple_slopes
    dt  <- run_difference_test(ss)

    note <- if (is.na(dt$se_delta))
      tags$small(class = "hint",
        "SE unavailable — difference test requires vcov() access (use PI methods for full SE output).",
        " The interaction beta_XZ itself can be read from the moderation summary above.")
    else NULL

    tagList(DTOutput(session$ns("slope_diff_table")), note)
  })

  output$slope_diff_table <- renderDT({
    req(rv$simple_slopes)
    ss <- rv$simple_slopes; dt <- run_difference_test(ss)
    tbl <- data.frame(
      Test      = "Slope(high) - Slope(low)",
      `2xb_XZ`  = bfmt_slope(dt$delta),
      SE        = bfmt_slope(dt$se_delta),
      t         = bfmt_slope(dt$t_delta),
      p         = pfmt_slope(dt$p_delta),
      Sig       = sig_stars(dt$p_delta),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    datatable(tbl, options = list(dom = "t"), rownames = FALSE) |> style_sig("Sig")
  })

  output$simple_slopes_ui <- renderUI({
    req(rv$simple_slopes)
    ss     <- rv$simple_slopes
    bfmt   <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
    pfmt   <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)
    has_se <- !is.na(ss$se_low)

    levels_to_show <- if (isTRUE(input$slopes_show_mean))
      c("low","mean","high") else c("low","high")

    labels <- c(
      low  = sprintf("Low %s (-1 SD)", ss$z_var),
      mean = sprintf("Mean %s (0 SD)",  ss$z_var),
      high = sprintf("High %s (+1 SD)", ss$z_var)
    )
    slopes_v <- c(low = ss$slope_low, mean = ss$slope_mean, high = ss$slope_high)
    ses_v    <- c(low = ss$se_low,    mean = ss$se_mean,    high = ss$se_high)
    ts_v     <- c(low = ss$t_low,     mean = ss$t_mean,     high = ss$t_high)
    ps_v     <- c(low = ss$p_low,     mean = ss$p_mean,     high = ss$p_high)

    note <- if (!has_se)
      "Note: SEs unavailable for DA methods (LMS/QML) without VCV access. Slope estimates remain valid."
    else
      sprintf(paste("b_XZ (interaction, per 1 SD of Z) = %.3f. Slope = b_X + b_XZ * Z in SD units",
                    "(SD of latent Z = %.3f; raw b_XZ = %.3f). Slopes are unstandardized."),
              ss$b_xz, ss$sd_z %||% 1, ss$b_xz_raw %||% ss$b_xz)

    tagList(DTOutput(session$ns("ss_table")), br(), p(class = "hint", note))
  })

  output$ss_table <- renderDT({
    req(rv$simple_slopes)
    ss <- rv$simple_slopes

    levels_to_show <- if (isTRUE(input$slopes_show_mean))
      c("low","mean","high") else c("low","high")

    labels <- c(
      low  = sprintf("Low %s (-1 SD)", ss$z_var),
      mean = sprintf("Mean %s (0 SD)",  ss$z_var),
      high = sprintf("High %s (+1 SD)", ss$z_var)
    )
    slopes_v <- c(low = ss$slope_low, mean = ss$slope_mean, high = ss$slope_high)
    ses_v    <- c(low = ss$se_low,    mean = ss$se_mean,    high = ss$se_high)
    ts_v     <- c(low = ss$t_low,     mean = ss$t_mean,     high = ss$t_high)
    ps_v     <- c(low = ss$p_low,     mean = ss$p_mean,     high = ss$p_high)

    tbl <- data.frame(
      `Moderator level` = labels[levels_to_show],
      `Slope (b_X)`     = sapply(slopes_v[levels_to_show], bfmt_slope),
      SE                = sapply(ses_v[levels_to_show], bfmt_slope),
      t                 = sapply(ts_v[levels_to_show], bfmt_slope),
      p                 = sapply(ps_v[levels_to_show], pfmt_slope),
      Sig               = sapply(ps_v[levels_to_show], sig_stars),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    datatable(tbl, options = list(dom = "t"), rownames = FALSE) |> style_sig("Sig")
  })

  output$simple_slopes_plot <- renderPlot({
    req(rv$simple_slopes)
    tryCatch(
      plot_simple_slopes(rv$simple_slopes,
                         rv$simple_slopes$x_var, rv$simple_slopes$z_var, rv$simple_slopes$y_var,
                         show_mean = isTRUE(input$slopes_show_mean),
                         show_ci   = isTRUE(input$slopes_show_ci)),
      error = function(e) { plot.new(); text(0.5, 0.5, e$message, cex = 1.0) }
    )
  })

  observeEvent(input$run_jn_btn, {
    req(rv$simple_slopes)
    alpha <- input$jn_alpha %||% 0.05
    jn    <- run_johnson_neyman(rv$simple_slopes, alpha = alpha)
    rv$jn_result <- jn
    if (!is.null(jn$error)) {
      showNotification(jn$error, type = "warning", duration = 20)
    } else {
      pts <- jn$jn_points
      msg <- sprintf("J-N analysis complete (alpha = %.2f): the slope is %s.", alpha, jn_region_text(jn))
      showNotification(msg, type = "message", duration = 10)
    }
  })

  output$jn_result_ui <- renderUI({
    req(rv$jn_result)
    jn <- rv$jn_result
    if (!is.null(jn$error)) return(div(class = "alert alert-warning", jn$error))
    pts <- jn$jn_points
    if (is.null(pts) || length(pts) == 0) {
      return(p(class = "hint", sprintf("No J-N transition points: the slope is %s.", jn_region_text(jn))))
    }
    bfmt <- function(v) sprintf("%.4f", v)
    p(style = "font-size:12px;",
      tags$b("Johnson-Neyman significance boundary points: "),
      paste(bfmt(pts), collapse = " and "),
      sprintf(" (alpha = %.3f, z_crit = +/-%.2f). The slope is %s (moderator in SD units).",
              jn$alpha, jn$z_crit, jn_region_text(jn, 4)),
      " The shaded green region in the plot below shows where X->Y is significant at this alpha level."
    )
  })

  output$jn_plot <- renderPlot({
    req(rv$jn_result, rv$simple_slopes, rv$modsem_result)
    z_var <- rv$modsem_result$z
    z_obs <- if (!is.null(rv$df) && z_var %in% names(rv$df)) rv$df[[z_var]] else NULL
    tryCatch(
      plot_johnson_neyman(rv$jn_result, z_var,
                          rv$modsem_result$x, rv$modsem_result$y, z_obs),
      error = function(e) { plot.new(); text(0.5, 0.5, e$message, cex = 0.9) }
    )
  })

  # ── Multi-path moderation test ──────────────────────────────────────────────

  # W-only moderator select for multi-path (paths come from rv$med_paths)
  output$multipath_w_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("multipath_w"), "W (moderator):", choices = names(rv$latent_vars))
  })

  output$mp_manual_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("mp_manual_y"), "Outcome (Y):", choices = rev(names(rv$latent_vars)))
  })

  output$mp_manual_xs_ui <- renderUI({
    req(rv$latent_vars)
    selectInput(session$ns("mp_manual_xs"), "Predictors (X) — paths to Y to moderate:",
                choices = names(rv$latent_vars), multiple = TRUE)
  })

  # Preview of paths that will be tested
  output$multipath_paths_preview_ui <- renderUI({
    mode <- input$mp_mode %||% "mediation"
    if (mode == "manual") {
      y_var <- input$mp_manual_y; xs <- input$mp_manual_xs
      if (is.null(xs) || length(xs) == 0 || is.null(y_var))
        return(p(class = "hint", "Select an outcome and at least one predictor to see the paths."))
      valid_xs <- xs[xs != y_var]
      if (length(valid_xs) == 0)
        return(p(class = "hint", "Predictors must be different from the outcome."))
      labels <- vapply(valid_xs, function(x)
        sprintf("%s → %s (moderated by W)", x, y_var), character(1))
      tagList(
        p(class = "hint", sprintf("Paths to test (%d total):", length(labels))),
        tags$ul(lapply(labels, tags$li))
      )
    } else {
      if (is.null(rv$med_paths) || length(rv$med_paths) == 0)
        return(p(class = "hint",
                 "No mediation chains defined yet. Add one under SEM > Mediation, or choose \u201cPick them here\u201d."))
      paths  <- enumerate_moderation_paths(rv$med_paths)
      labels <- sapply(paths, `[[`, "label")
      tagList(
        p(class = "hint", sprintf("Paths to test (%d total, from mediation setup):", length(labels))),
        tags$ul(lapply(labels, tags$li))
      )
    }
  })

  observeEvent(input$run_multipath_btn, {
    req(rv$df, rv$cfa_model, input$multipath_w)
    mode   <- input$mp_mode %||% "mediation"
    w      <- input$multipath_w
    method <- input$multipath_method %||% DEFAULT_MODSEM_METHOD

    # Build path list depending on mode
    if (mode == "manual") {
      y_var <- input$mp_manual_y; xs <- input$mp_manual_xs
      if (is.null(xs) || length(xs) == 0) {
        showNotification("Select at least one predictor in manual mode.", type = "warning"); return()
      }
      valid_xs <- xs[xs != y_var & xs != w]
      if (length(valid_xs) == 0) {
        showNotification("Predictors must differ from both the outcome and W.", type = "warning"); return()
      }
      paths <- lapply(valid_xs, function(x)
        list(x = x, y = y_var, label = sprintf("%s → %s", x, y_var)))
    } else {
      if (is.null(rv$med_paths) || length(rv$med_paths) == 0) {
        showNotification("No mediation chains defined. Set up mediation in Tab 4 first.", type = "warning")
        return()
      }
      paths <- enumerate_moderation_paths(rv$med_paths)
      if (length(paths) == 0) {
        showNotification("Could not enumerate paths from mediation setup.", type = "warning"); return()
      }
    }

    if (any(sapply(paths, function(p) p$x == w || p$y == w))) {
      showNotification("W (moderator) must be different from X and Y in each path.", type = "warning"); return()
    }

    results <- list()
    fits    <- list()
    withProgress(
      message = sprintf("Testing W on %d paths...", length(paths)),
      detail  = "Running separate modsem models. Please wait.",
      value   = 0.05, {
        for (i in seq_along(paths)) {
          pth <- paths[[i]]
          setProgress(i / length(paths) * 0.9,
                      detail = sprintf("Path %d/%d: %s", i, length(paths), pth$label))
          res <- test_moderated_path(rv$cfa_model, rv$df, rv$ordinal_cols,
                                     y_var = pth$y, x_var = pth$x, w_var = w,
                                     modsem_method = method)
          results[[i]] <- res
          fits[[pth$label]] <- list(fit = res$fit, x = pth$x, z = w, y = pth$y, label = pth$label)
        }
        setProgress(1)
      }
    )

    bfmt <- function(v) if (is.null(v) || is.na(v)) "—" else sprintf("%.4f", v)
    pfmt <- function(p) if (is.null(p) || is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)
    tbl_rows <- lapply(seq_along(paths), function(i) {
      lbl <- paths[[i]]$label; res <- results[[i]]
      if (!is.null(res$error))
        data.frame(Path=lbl, `Interaction (b)`="Error", SE=res$error, t="—", p="—", Sig="—",
                   `Rows used`="—", check.names=FALSE, stringsAsFactors=FALSE)
      else
        data.frame(Path=lbl, `Interaction (b)`=bfmt(res$est), SE=bfmt(res$se),
                   t=bfmt(res$t), p=pfmt(res$p), Sig=sig_stars(res$p),
                   `Rows used`=if (is.na(res$n_used)) "—" else paste(res$n_used, "of", nrow(rv$df)),
                   check.names=FALSE, stringsAsFactors=FALSE)
    })
    rv$multipath_result <- do.call(rbind, tbl_rows)
    rv$multipath_fits   <- fits
    showNotification("Multi-path moderation test complete.", type = "message")
  })

  output$multipath_table <- renderDT({
    req(rv$multipath_result)
    datatable(rv$multipath_result, options = list(dom = "t", pageLength = 10), rownames = FALSE) |>
      style_sig("Sig")
  })

  # ── Multipath simple slopes panel ─────────────────────────────────────────
  output$multipath_slopes_panel_ui <- renderUI({
    req(rv$multipath_fits, length(rv$multipath_fits) > 0)
    fits <- rv$multipath_fits
    # Only show paths where the fit object is non-null
    valid <- Filter(function(p) !is.null(p$fit), fits)
    if (length(valid) == 0) return(NULL)
    choices <- setNames(names(valid), sapply(valid, `[[`, "label"))
    div(class = "result-card",
      h5("Simple Slopes & Johnson-Neyman for Selected Path"),
      p(class = "hint",
        "Select a path from the multi-path test above to run simple slopes, difference test, and JN analysis."),
      fluidRow(
        column(4, selectInput(session$ns("mp_slope_path"), "Path:", choices = choices)),
        column(3, checkboxInput(session$ns("mp_slopes_show_ci"),   "Show 95% CI ribbons", FALSE)),
        column(3, checkboxInput(session$ns("mp_slopes_show_mean"), "Show mean level (0 SD)", FALSE)),
        column(2, br(), actionButton(session$ns("mp_run_slopes_btn"), "Generate", class = "btn-outline-primary btn-block"))
      ),
      uiOutput(session$ns("mp_slopes_result_ui"))
    )
  })

  observeEvent(input$mp_run_slopes_btn, {
    req(rv$multipath_fits, input$mp_slope_path)
    path_key <- input$mp_slope_path
    path_obj <- rv$multipath_fits[[path_key]]
    req(!is.null(path_obj$fit))
    withProgress(message = "Computing simple slopes...", value = 0.2, {
      slopes <- tryCatch(
        run_simple_slopes(path_obj$fit, path_obj$x, path_obj$z, path_obj$y),
        error = function(e) list(error = e$message)
      )
      setProgress(0.6)
      jn <- if (is.null(slopes$error)) {
        tryCatch(run_johnson_neyman(slopes), error = function(e) list(error = e$message))
      } else NULL
      diff_test <- if (is.null(slopes$error)) {
        tryCatch(run_difference_test(slopes), error = function(e) list(error = e$message))
      } else NULL
      setProgress(1)
    })
    rv$mp_slopes       <- slopes
    rv$mp_jn           <- jn
    rv$mp_diff_test    <- diff_test
    rv$mp_slope_path_obj <- path_obj
  })

  output$mp_slopes_result_ui <- renderUI({
    req(rv$mp_slopes)
    if (!is.null(rv$mp_slopes$error))
      return(div(class = "alert alert-danger", rv$mp_slopes$error))
    tagList(
      h6("Simple slopes table:"),
      DTOutput(session$ns("mp_slopes_table")),
      br(),
      h6("Slope difference test (High vs Low):"),
      uiOutput(session$ns("mp_diff_test_ui")),
      br(),
      plotOutput(session$ns("mp_slopes_plot"), height = "380px"),
      br(),
      h6("Johnson-Neyman region of significance:"),
      uiOutput(session$ns("mp_jn_result_ui")),
      plotOutput(session$ns("mp_jn_plot"), height = "380px")
    )
  })

  output$mp_slopes_table <- renderDT({
    req(rv$mp_slopes, is.null(rv$mp_slopes$error))
    s <- rv$mp_slopes
    tbl <- data.frame(
      Level    = c("Low (−1 SD)", "Mean (0 SD)", "High (+1 SD)"),
      Slope    = round(c(s$slope_low, s$slope_mean, s$slope_high), 4),
      SE       = round(c(s$se_low, s$se_mean, s$se_high), 4),
      t        = round(c(s$t_low, s$t_mean, s$t_high), 3),
      p        = sapply(c(s$p_low, s$p_mean, s$p_high),
                        function(p) if(is.na(p)) "—" else if(p<.001) "<.001" else sprintf("%.3f",p)),
      Sig      = sapply(c(s$p_low, s$p_mean, s$p_high), sig_stars),
      stringsAsFactors = FALSE
    )
    if (!isTRUE(input$mp_slopes_show_mean)) tbl <- tbl[tbl$Level != "Mean (0 SD)", ]
    datatable(tbl, options = list(dom = "t"), rownames = FALSE) |> style_sig("Sig")
  })

  output$mp_diff_test_ui <- renderUI({
    req(rv$mp_diff_test)
    dt <- rv$mp_diff_test
    if (!is.null(dt$error)) return(div(class = "alert alert-warning", dt$error))
    p_fmt <- if (is.na(dt$p)) "—" else if (dt$p < .001) "< .001" else sprintf("%.3f", dt$p)
    div(class = "result-card",
      tags$b("Δ slope (High − Low) = "), sprintf("%.4f", dt$delta), br(),
      tags$b("SE = "), sprintf("%.4f", dt$se_delta), br(),
      tags$b("t = "), sprintf("%.3f", dt$t), br(),
      tags$b("p = "), p_fmt, " ", tags$b(sig_stars(dt$p))
    )
  })

  output$mp_slopes_plot <- renderPlot({
    req(rv$mp_slopes, is.null(rv$mp_slopes$error), rv$mp_slope_path_obj)
    p <- rv$mp_slope_path_obj
    plot_simple_slopes(rv$mp_slopes, p$x, p$z, p$y,
                       show_mean = isTRUE(input$mp_slopes_show_mean),
                       show_ci   = isTRUE(input$mp_slopes_show_ci))
  })

  output$mp_jn_result_ui <- renderUI({
    req(rv$mp_jn)
    jn <- rv$mp_jn
    if (!is.null(jn$error)) return(p(class = "hint", jn$error))
    pts <- jn$jn_points
    if (length(pts) == 0) {
      return(p(class = "hint", sprintf("No JN transition points: the slope is %s.", jn_region_text(jn))))
    }
    p(sprintf("Transition point(s) at W = %s (α = %.2f). The slope is %s (moderator in SD units).",
              paste(round(pts, 3), collapse = " and "), jn$alpha, jn_region_text(jn)))
  })

  output$mp_jn_plot <- renderPlot({
    req(rv$mp_jn, is.null(rv$mp_jn$error), rv$mp_slope_path_obj)
    p <- rv$mp_slope_path_obj
    plot_johnson_neyman(rv$mp_jn, p$z, p$x, p$y,
                        z_obs = if (!is.null(rv$df)) rv$df[[p$z]] else NULL)
  })

  # This button lives on mod_moderation.R's own UI and targets the top-level
  # "tab_export" page — moved here from server_data.R, which had no legitimate
  # reason to own it (see the Phase C cross-module reference audit).

  })
}
