#' @include app_init.R
NULL

server_moderation <- function(server_env) {
  eval(substitute({
  # ── Tab 5: Moderation ──────────────────────────────────────────────────────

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

    tagList(
      selectInput("mod_x", "Predictor (X):", choices = nms, selected = default_x),
      selectInput("mod_z", "Moderator (Z):", choices = nms),
      selectInput("mod_y", "Outcome (Y):",   choices = nms, selected = default_y)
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
    mod_mdl   <- inject_interaction(rv$sem_model, input$mod_y, input$mod_x, input$mod_z)
    nodes     <- if (method == "lms") (input$lms_nodes %||% 24L) else 24L
    robust_se <- if (method == "lms") isTRUE(input$lms_robust_se)
                 else if (method == "qml") isTRUE(input$qml_robust_se) else FALSE
    adapt_q   <- if (method == "lms") isTRUE(input$lms_adaptive) else FALSE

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
      rv$modsem_result <- list(fit = result, method = method, model_string = mod_mdl,
                               x = input$mod_x, z = input$mod_z, y = input$mod_y)
      rv$simple_slopes <- NULL; rv$jn_result <- NULL
      showNotification("Moderation model fitted.", type = "message")
    }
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
      showNotification("Simple slopes computed.", type = "message")
    }
  })

  output$slope_diff_test_ui <- renderUI({
    req(rv$simple_slopes)
    ss  <- rv$simple_slopes
    dt  <- run_difference_test(ss)
    bfmt <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
    pfmt <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)

    note <- if (is.na(dt$se_delta))
      tags$small(class = "hint",
        "SE unavailable — difference test requires vcov() access (use PI methods for full SE output).",
        " The interaction beta_XZ itself can be read from the moderation summary above.")
    else NULL

    tagList(DTOutput("slope_diff_table"), note)
  })

  output$slope_diff_table <- renderDT({
    req(rv$simple_slopes)
    ss <- rv$simple_slopes; dt <- run_difference_test(ss)
    bfmt <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
    pfmt <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)
    tbl <- data.frame(
      Test      = "Slope(high) - Slope(low)",
      `2xb_XZ`  = bfmt(dt$delta),
      SE        = bfmt(dt$se_delta),
      t         = bfmt(dt$t_delta),
      p         = pfmt(dt$p_delta),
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
      sprintf("b_XZ (interaction) = %.3f. Slope = b_X + b_XZ * Z_level.", ss$b_xz)

    tagList(DTOutput("ss_table"), br(), p(class = "hint", note))
  })

  output$ss_table <- renderDT({
    req(rv$simple_slopes)
    ss <- rv$simple_slopes
    bfmt <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
    pfmt <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)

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
      `Slope (b_X)`     = sapply(slopes_v[levels_to_show], bfmt),
      SE                = sapply(ses_v[levels_to_show], bfmt),
      t                 = sapply(ts_v[levels_to_show], bfmt),
      p                 = sapply(ps_v[levels_to_show], pfmt),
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
      msg <- if (is.null(pts) || length(pts) == 0)
        "J-N analysis complete: no significance transition points found."
      else
        sprintf("J-N points at %s (alpha = %.2f).",
                paste(sprintf("%.3f", pts), collapse = " and "), alpha)
      showNotification(msg, type = "message", duration = 10)
    }
  })

  output$jn_result_ui <- renderUI({
    req(rv$jn_result)
    jn <- rv$jn_result
    if (!is.null(jn$error)) return(div(class = "alert alert-warning", jn$error))
    pts <- jn$jn_points
    if (is.null(pts) || length(pts) == 0) {
      return(p(class = "hint",
               "No J-N transition points found. The effect of X on Y may be non-significant",
               " throughout the observed range of Z, or significant everywhere."))
    }
    bfmt <- function(v) sprintf("%.4f", v)
    p(style = "font-size:12px;",
      tags$b("Johnson-Neyman significance boundary points: "),
      paste(bfmt(pts), collapse = " and "),
      sprintf(" (alpha = %.3f, z_crit = +/-%.2f).", jn$alpha, jn$z_crit),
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
    selectInput("multipath_w", "W (moderator):", choices = names(rv$latent_vars))
  })

  output$mp_manual_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("mp_manual_y", "Outcome (Y):", choices = rev(names(rv$latent_vars)))
  })

  output$mp_manual_xs_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("mp_manual_xs", "Predictors (X) — paths to Y to moderate:",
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
                 "No mediation chains defined yet. Set up a mediation model in Tab 4 first."))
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
                   check.names=FALSE, stringsAsFactors=FALSE)
      else
        data.frame(Path=lbl, `Interaction (b)`=bfmt(res$est), SE=bfmt(res$se),
                   t=bfmt(res$t), p=pfmt(res$p), Sig=sig_stars(res$p),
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
        column(4, selectInput("mp_slope_path", "Path:", choices = choices)),
        column(3, checkboxInput("mp_slopes_show_ci",   "Show 95% CI ribbons", FALSE)),
        column(3, checkboxInput("mp_slopes_show_mean", "Show mean level (0 SD)", FALSE)),
        column(2, br(), actionButton("mp_run_slopes_btn", "Generate", class = "btn-info btn-block"))
      ),
      uiOutput("mp_slopes_result_ui")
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
      DTOutput("mp_slopes_table"),
      br(),
      h6("Slope difference test (High vs Low):"),
      uiOutput("mp_diff_test_ui"),
      br(),
      plotOutput("mp_slopes_plot", height = "380px"),
      br(),
      h6("Johnson-Neyman region of significance:"),
      uiOutput("mp_jn_result_ui"),
      plotOutput("mp_jn_plot", height = "380px")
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
      return(p(class = "hint", "No JN transition points found — slope is significant across the entire moderator range."))
    }
    p(sprintf("Transition point(s) at W = %s (α = %.2f). Slope is significant outside this boundary.",
              paste(round(pts, 3), collapse = " and "), jn$alpha))
  })

  output$mp_jn_plot <- renderPlot({
    req(rv$mp_jn, is.null(rv$mp_jn$error), rv$mp_slope_path_obj)
    p <- rv$mp_slope_path_obj
    plot_johnson_neyman(rv$mp_jn, p$z, p$x, p$y,
                        z_obs = if (!is.null(rv$df)) rv$df[[p$z]] else NULL)
  })

  # ── Measurement Invariance — CFA level ────────────────────────────────────

  output$cfa_inv_factor_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("cfa_inv_factor_choice", "Factor to test:",
                choices = names(rv$latent_vars))
  })

  # Helper: build invariance DTs with yellow for failed/problematic rows
  render_inv_fit_dt <- function(fit_tbl) {
    dt <- datatable(fit_tbl, options = list(dom = "t", pageLength = 6), rownames = FALSE)
    if ("Status" %in% names(fit_tbl)) {
      dt <- formatStyle(dt, "Status",
        backgroundColor = styleEqual(c("FAILED"), c("#fff3cd")),
        fontWeight      = styleEqual(c("FAILED"), c("bold")))
    }
    dt
  }
  render_inv_diff_dt <- function(diff_tbl) {
    dt <- datatable(diff_tbl, options = list(dom = "t", pageLength = 4, scrollX = TRUE),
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
    # Chi-sq verdict in orange (informational, N-sensitive)
    if ("χ² verdict" %in% names(diff_tbl)) {
      fail_v <- unique(diff_tbl[["χ² verdict"]][grepl("FAIL", diff_tbl[["χ² verdict"]])])
      if (length(fail_v) > 0)
        dt <- formatStyle(dt, "χ² verdict",
                          color = styleEqual(fail_v, rep("#e65100", length(fail_v))),
                          fontWeight = "bold")
    }
    dt
  }

  observeEvent(input$run_cfa_inv_btn, {
    req(rv$df, input$cfa_inv_group_var)
    group_var <- input$cfa_inv_group_var
    scope     <- input$cfa_inv_scope %||% "joint"

    if (scope == "factor") {
      req(rv$latent_vars, input$cfa_inv_factor_choice)
      fac  <- input$cfa_inv_factor_choice
      items <- rv$latent_vars[[fac]]
      if (length(items) < 2) { showNotification("Factor needs ≥ 2 items.", type="warning"); return() }
      model <- paste0(fac, " =~ ", paste(items, collapse = " + "))
    } else {
      req(rv$cfa_model)
      model <- rv$cfa_model
    }

    withProgress(message = "Running CFA invariance tests (all steps)...", value = 0.1, {
      setProgress(0.15, detail = "Configural model...")
      inv <- run_invariance_tests(model, rv$df, group_var, rv$ordinal_cols,
                                   rv$estimator, rv$missing_choice, type = "cfa")
      setProgress(0.7, detail = "Summarising...")
      summ <- summarise_invariance(inv)
      setProgress(0.95)
    })

    failed_steps <- names(summ$step_errors)
    if (length(failed_steps) > 0) {
      for (nm in failed_steps) {
        showNotification(
          sprintf("Invariance step '%s' failed: %s. Results shown in yellow — interpret with caution.",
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
      sprintf("CFA invariance tests complete (%d/%d steps succeeded).", n_ok, n_total),
      type = if (n_ok == n_total) "message" else "warning"
    )
  })

  output$cfa_inv_fit_table <- renderDT({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    render_inv_fit_dt(rv$invariance_result$fit_table)
  })
  output$cfa_inv_diff_table <- renderDT({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    render_inv_diff_dt(rv$invariance_result$diff_table)
  })
  output$cfa_inv_interpret_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$conclusion)
    txt  <- rv$invariance_result$conclusion
    decs <- rv$invariance_result$inv_level_decisions
    is_cat <- isTRUE(rv$invariance_result$categorical)
    descs_local <- if (is_cat) list(
      Configural = "Same factor structure across groups; loadings/thresholds may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and thresholds equal; latent mean comparisons valid.",
      Strict     = "Loadings, thresholds, and residual variances all equal across groups."
    ) else list(
      Configural = "Same factor structure across groups; loadings/intercepts may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and intercepts equal; latent mean comparisons valid.",
      Strict     = "Loadings, intercepts, and residual variances all equal across groups."
    )
    param_note <- if (is_cat)
      div(class = "alert alert-info", style = "font-size:0.85em; padding:6px 10px;",
        "Ordinal/categorical indicators detected: Scalar constrains ", tags$b("thresholds"),
        " (not intercepts), and Strict uses ", tags$b("'theta' parameterization"),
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
    crit_note   <- div(class = "alert alert-warning", style = "font-size:0.85em; padding:6px 10px;",
      tags$b("Decision criteria:"),
      " Verdict is based on |ΔCFI| > .01 (Cheung & Rensvold, 2002) and ΔRMSEA > .015 (Chen, 2007). ",
      tags$b("Δχ² p-value is NOT used for the verdict"), " — it is shown for completeness only, ",
      "as it is sensitive to sample size."
    )
    tagList(
      param_note,
      crit_note,
      div(class = "alert alert-info", style = "white-space: pre-wrap;", txt),
      if (!is.null(level_cards)) tagList(h6("Per-level decisions:"), level_cards)
    )
  })

  # Post-invariance structural comparison panel (CFA tab)
  output$cfa_struct_compare_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$group_var)
    has_sem <- !is.null(rv$sem_model) && nzchar(trimws(rv$sem_model))
    div(class = "result-card",
      h6("Compare structural paths across groups (post-invariance moderation test)"),
      if (!has_sem) {
        div(class = "alert alert-warning",
          "No SEM model found. Build and fit a structural model in Tab 4 first, then return here to compare paths across groups.")
      } else {
        tagList(
          tags$p(class = "hint",
            "Tests whether regression paths differ by group (group as moderator).",
            " Uses metric-invariant measurement; constrains structural paths and tests via LRT.",
            " Significant result (p < .05) = structural paths differ across groups."),
          actionButton("run_struct_compare_btn", "Run Structural Comparison",
                       class = "btn-warning btn-block"),
          br(),
          uiOutput("struct_compare_result_ui")
        )
      }
    )
  })

  # ── Measurement Invariance — SEM level ────────────────────────────────────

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
      DTOutput("sem_inv_fit_table_out"),
      br()
    )
  })
  output$sem_inv_fit_table_out <- renderDT({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    render_inv_fit_dt(rv$invariance_result$fit_table)
  })
  output$sem_inv_diff_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    tagList(
      h6("Difference tests (primary: ΔCFI > .01; chi-sq is sensitive to N — see Note column):"),
      DTOutput("sem_inv_diff_table_out"),
      br()
    )
  })
  output$sem_inv_diff_table_out <- renderDT({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    render_inv_diff_dt(rv$invariance_result$diff_table)
  })
  output$sem_inv_interpret_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$conclusion)
    txt  <- rv$invariance_result$conclusion
    decs <- rv$invariance_result$inv_level_decisions
    is_cat <- isTRUE(rv$invariance_result$categorical)
    descs_local <- if (is_cat) list(
      Configural = "Same factor structure across groups; loadings/thresholds may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and thresholds equal; latent mean comparisons valid.",
      Strict     = "Loadings, thresholds, and residual variances all equal across groups."
    ) else list(
      Configural = "Same factor structure across groups; loadings/intercepts may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and intercepts equal; latent mean comparisons valid.",
      Strict     = "Loadings, intercepts, and residual variances all equal across groups."
    )
    param_note <- if (is_cat)
      div(class = "alert alert-info", style = "font-size:0.85em; padding:6px 10px;",
        "Ordinal/categorical indicators detected: Scalar constrains ", tags$b("thresholds"),
        " (not intercepts), and Strict uses ", tags$b("'theta' parameterization"),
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
    crit_note   <- div(class = "alert alert-warning", style = "font-size:0.85em; padding:6px 10px;",
      tags$b("Decision criteria:"),
      " Verdict is based on |ΔCFI| > .01 (Cheung & Rensvold, 2002) and ΔRMSEA > .015 (Chen, 2007). ",
      tags$b("Δχ² p-value is NOT used for the verdict"), " — it is shown for completeness only, ",
      "as it is sensitive to sample size."
    )
    tagList(
      h6("Interpretation:"),
      param_note,
      crit_note,
      div(class = "alert alert-info", style = "white-space: pre-wrap;", txt),
      if (!is.null(level_cards)) tagList(h6("Per-level decisions:"), level_cards)
    )
  })
  output$sem_struct_compare_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$group_var)
    div(class = "result-card",
      h6("Compare structural paths across groups (post-invariance moderation test)"),
      tags$p(class = "hint",
        "Constrains structural (regression) paths to be equal across groups and tests against the metric model.",
        " Significant LRT (p < .05) means structural paths differ — group acts as moderator."),
      actionButton("run_struct_compare_btn", "Run Structural Comparison",
                   class = "btn-warning btn-block"),
      br(),
      uiOutput("struct_compare_result_ui")
    )
  })

  # Structural comparison observer (shared between CFA and SEM invariance tabs)
  observeEvent(input$run_struct_compare_btn, {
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

  output$struct_compare_result_ui <- renderUI({
    sc <- rv$invariance_result$structural_comparison
    if (is.null(sc)) return(NULL)
    if (!is.null(sc$error))
      return(div(class = "alert alert-danger", sc$error))

    lrt_ui <- if (!is.null(sc$lrt)) {
      lrt_df <- as.data.frame(sc$lrt)
      p_val2 <- tryCatch(lrt_df[["Pr(>Chisq)"]][2], error = function(e) NA)
      tagList(
        h6("LRT: metric model vs. structurally constrained model"),
        tableOutput("struct_compare_lrt_table"),
        if (!is.na(p_val2) && p_val2 < .05)
          div(class = "alert alert-warning",
              "Significant difference (p < .05): structural paths differ across groups — the grouping variable acts as a moderator.")
        else
          div(class = "alert alert-success",
              "No significant difference: structural paths do not significantly differ across groups.")
      )
    } else p("LRT could not be computed.")

    params_ui <- if (!is.null(sc$params)) {
      struct_params <- sc$params[sc$params$op == "~", ]
      tagList(
        h6("Group-specific structural path coefficients (standardised):"),
        DTOutput("struct_compare_params_dt")
      )
    } else NULL

    tagList(lrt_ui, br(), params_ui)
  })

  output$struct_compare_lrt_table <- renderTable({
    sc <- rv$invariance_result$structural_comparison
    req(!is.null(sc), !is.null(sc$lrt))
    as.data.frame(sc$lrt)
  }, rownames = TRUE)

  output$struct_compare_params_dt <- renderDT({
    sc <- rv$invariance_result$structural_comparison
    req(!is.null(sc), !is.null(sc$params))
    params <- sc$params[sc$params$op == "~", ]
    params <- apa_format_table(params)
    datatable(params, options = list(dom = "t", pageLength = 20), rownames = FALSE)
  })

  }), envir = server_env)
}
