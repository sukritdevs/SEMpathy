#' @include mod_longitudinal.R
NULL

server_longitudinal <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  # NOTE ON DYNAMIC IDS: see server_scales.R. Ids created inside renderUI are wrapped in session$ns().

  detected <- reactive({ req(rv$df); detect_data_shape(rv$df) })

  # Only the models for the chosen shape are shown.
  observeEvent(list(rv$lon$shape, rv$df), {
    shape <- rv$lon$shape %||% ""
    # A hidden tab cannot stay selected, or the page is left empty.
    if (!nzchar(shape)) updateTabsetPanel(session, "lon_tabs", selected = "lon_setup")
    for (tab in c("lon_panel", "lon_network")) (if (identical(shape, "panel")) showTab else hideTab)("lon_tabs", tab, session = session)
    (if (identical(shape, "diary")) showTab else hideTab)("lon_tabs", "lon_dsem", session = session)
  }, ignoreNULL = FALSE)

  # Drawn already set to the detected shape, so a quick Confirm never uses a stale default.
  output$shape_choice_ui <- renderUI({
    guess <- if (identical(detected()$shape, "diary")) "diary" else "panel"
    div(class = "sem-settings-grid sem-two", div(class = "sem-card",
      described_radio(session$ns("lon_shape"), "Your data is", list(
        panel = list("Panel data", "A few waves (3 to about 10), months or years apart. One row per person, a column per wave."),
        diary = list("Diary or experience-sampling data", "Many measurements per person (20 or more), hours or days apart. One row per measurement.")),
        isolate(rv$lon$shape) %||% guess)))
  })

  output$shape_detected_ui <- renderUI({
    d <- detected()
    text <- switch(d$shape,
      diary = "It looks like diary data: ",
      panel = "It looks like panel data: ",
      panel_long = "It looks like repeated measurements, but only a few per person: ",
      "It does not look longitudinal yet: ")
    p(class = "sem-detected", tags$b(text), d$reason, " Check below and change it if this is wrong.")
  })

  series_choices <- reactive({
    series <- wave_series(rv$df %||% data.frame())
    if (!length(series)) return(character(0))
    stats::setNames(names(series), sprintf("%s: %s", names(series), vapply(series, function(s) paste(s$columns, collapse = ", "), "")))
  })

  output$series_ui <- renderUI({
    choices <- series_choices()
    if (!length(choices)) return(p(class = "hint", "No columns that end in a wave number (such as stress_t1, stress_t2) were found. Name the columns that way in your file, then load it again."))
    explicit <- names(Filter(function(s) s$explicit, wave_series(rv$df)))
    checkboxGroupInput(session$ns("lon_series"), NULL, choices = choices,
                       selected = isolate(names(rv$lon$series)) %||% explicit, width = "100%")
  })

  output$diary_columns_ui <- renderUI({
    d <- detected()
    df <- rv$df
    numeric_cols <- names(df)[vapply(df, is.numeric, logical(1))]
    chosen_id <- rv$lon$id %||% d$id %||% names(df)[1]
    times <- time_candidates(df, chosen_id)
    tagList(
      selectInput(session$ns("diary_id"), "Which column identifies the person?", choices = names(df), selected = chosen_id),
      selectInput(session$ns("diary_time"), "Which column gives the order (beep, day or time)?",
                  choices = names(df), selected = rv$lon$time %||% d$time %||% if (length(times)) times[1] else names(df)[2]),
      selectizeInput(session$ns("diary_vars"), "Which measures change from moment to moment? (1 to 4)",
                     choices = setdiff(numeric_cols, c(chosen_id, d$time)), multiple = TRUE,
                     selected = rv$lon$vars %||% utils::head(setdiff(numeric_cols, c(chosen_id, d$time)), 2),
                     options = list(maxItems = 4)))
  })

  observeEvent(input$confirm_lon_btn, {
    req(rv$df, input$lon_shape)
    if (identical(input$lon_shape, "panel")) {
      chosen <- input$lon_series %||% character(0)
      if (length(chosen) < 2) { showNotification("Tick at least two measures.", type = "warning"); return() }
      all_series <- wave_series(rv$df)
      series <- lapply(all_series[chosen], `[[`, "columns")
      if (length(unique(lengths(series))) != 1) {
        showNotification("The ticked measures have different numbers of waves. Tick measures with the same waves.", type = "warning"); return()
      }
      if (lengths(series)[1] < 3) { showNotification("Panel models need at least three waves.", type = "warning"); return() }
      rv$lon <- list(shape = "panel", series = series)
      log_decision(rv, "Over time", "Panel measures", paste(sprintf("%s (%s)", names(series), vapply(series, paste, "", collapse = ", ")), collapse = "; "))
      updateTabsetPanel(session, "lon_tabs", selected = "lon_panel")
    } else {
      vars <- input$diary_vars %||% character(0)
      if (!length(vars)) { showNotification("Choose at least one measure.", type = "warning"); return() }
      if (identical(input$diary_id, input$diary_time) || any(c(input$diary_id, input$diary_time) %in% vars)) {
        showNotification("The person, the order and the measures must be different columns.", type = "warning"); return()
      }
      order_ok <- all(tapply(as.numeric(rv$df[[input$diary_time]]), rv$df[[input$diary_id]], function(v) all(diff(v) > 0)))
      if (!isTRUE(order_ok)) {
        showNotification("Within each person, the order column must go up without repeats. Check that you picked the right columns.", type = "error", duration = 10); return()
      }
      rv$lon <- list(shape = "diary", id = input$diary_id, time = input$diary_time, vars = vars)
      log_decision(rv, "Over time", "Diary measures", sprintf("%s, person = %s, order = %s", paste(vars, collapse = ", "), input$diary_id, input$diary_time))
      updateTabsetPanel(session, "lon_tabs", selected = "lon_dsem")
    }
    rv$panel_result <- NULL; rv$panel_net <- NULL; rv$dsem_result <- NULL
  })

  output$lon_readiness_ui <- renderUI({
    lon <- rv$lon
    req(lon$shape, rv$df)
    findings <- if (lon$shape == "diary") diary_readiness(rv$df, lon$id, lon$time, lon$vars) else {
      cols <- unlist(lon$series)
      waves <- length(lon$series[[1]])
      list(finding(if (nrow(rv$df) >= 200) "ok" else "info", sprintf("%d people, %d waves", nrow(rv$df), waves),
                   if (nrow(rv$df) < 200) "Panel models are usually fitted with a few hundred people; estimates will be rough."),
           finding(if (mean(is.na(rv$df[cols])) > .2) "attention" else "ok",
                   sprintf("%.0f%% of wave measurements are missing", 100 * mean(is.na(rv$df[cols]))),
                   "Missing waves are handled with full information maximum likelihood."))
    }
    div(class = "sem-card", h2("Is it ready?"), finding_list(findings))
  })

  # ── Panel models ─────────────────────────────────────────────────────────────
  output$panel_series_summary_ui <- renderUI({
    req(rv$lon$series)
    tags$ul(class = "sem-path-readback", lapply(names(rv$lon$series), function(v)
      tags$li(tags$b(v), sprintf(": %d waves", length(rv$lon$series[[v]])))))
  })

  observeEvent(input$fit_panel_btn, {
    req(rv$df, rv$lon$series)
    withProgress(message = "Fitting the RI-CLPM and the CLPM", value = .3, {
      res <- fit_panel_models(rv$df, rv$lon$series, stationary = isTRUE(input$panel_stationary),
                              estimator = input$panel_estimator %||% "MLR", missing = input$panel_missing %||% "fiml")
    })
    if (!is_lav(res$riclpm)) {
      showNotification(paste("The RI-CLPM could not be fitted:", res$riclpm$error), type = "error", duration = 20); return()
    }
    rv$panel_result <- res
    log_decision(rv, "Over time", "Panel model", sprintf("RI-CLPM and CLPM, %s lagged effects, %s with %s",
      if (isTRUE(input$panel_stationary)) "time-invariant" else "time-varying", res$estimator, toupper(res$missing)))
  })

  output$panel_findings_ui <- renderUI({ req(rv$panel_result); finding_list(explain_panel(rv$panel_result)) })
  output$panel_apa_ui <- renderUI({
    req(rv$panel_result)
    ri <- panel_effects(rv$panel_result$riclpm, rv$panel_result$series)
    lagged <- ri[ri$Kind == "Cross-lagged", ]
    text <- paste0("RI-CLPM: ", apa_fit(get_fit_indices(rv$panel_result$riclpm)), ". Cross-lagged effects: ",
      paste(sprintf("%s \u2192 %s, \u03b2 = %s, %s", lagged$From, lagged$To, num0(lagged$Beta, 2), vapply(lagged$p, pval, "")), collapse = "; "), ".")
    apa_line(text)
  })
  output$panel_syntax <- renderText({ req(rv$panel_result); build_panel_model(rv$panel_result$series, "riclpm", rv$panel_result$stationary) })
  output$panel_diagram_ui <- renderUI({
    req(rv$panel_result)
    panel_diagram(panel_effects(rv$panel_result$riclpm, rv$panel_result$series), rv$panel_result$series, rv$panel_result$waves)
  })
  output$panel_effects_table <- renderDT({
    req(rv$panel_result)
    ri <- panel_effects(rv$panel_result$riclpm, rv$panel_result$series)
    cl <- panel_effects(rv$panel_result$clpm, rv$panel_result$series)
    m <- match(paste(ri$From, ri$To), paste(cl$From, cl$To))
    table <- data.frame(Effect = sprintf("%s \u2192 %s", ri$From, ri$To), Type = ri$Kind,
      `RI-CLPM Est.` = round(ri$Estimate, 3), SE = round(ri$SE, 3), Beta = round(ri$Beta, 3), p = vapply(ri$p, apa_p, ""),
      CLPM_Beta = round(cl$Beta[m], 3), `CLPM p` = vapply(cl$p[m], apa_p, ""), check.names = FALSE)
    names(table)[names(table) == "Beta"] <- "\u03b2"
    names(table)[names(table) == "CLPM_Beta"] <- "CLPM \u03b2"
    datatable(table, options = list(dom = "t", ordering = FALSE), rownames = FALSE)
  })
  output$panel_fit_ui <- renderUI({
    req(rv$panel_result)
    fit_row_ui(get_fit_indices(rv$panel_result$riclpm), "RI-CLPM", rv$panel_result$n)
  })
  output$download_panel <- downloadHandler(
    filename = function() paste0("sempathy_panel_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      res <- rv$panel_result
      out <- rbind(cbind(Model = "RI-CLPM", panel_effects(res$riclpm, res$series)),
                   cbind(Model = "CLPM", panel_effects(res$clpm, res$series)))
      utils::write.csv(out, file, row.names = FALSE)
    })

  # ── Panel networks ───────────────────────────────────────────────────────────
  output$network_missing_ui <- renderUI({
    if (requireNamespace("psychonetrics", quietly = TRUE)) return(NULL)
    finding_list(list(finding("attention", "This needs the psychonetrics package",
      "It is free but not installed on this computer.", "Close SEMpathy, run install.packages(\"psychonetrics\") in R, and start it again.")))
  })

  observeEvent(input$fit_network_btn, {
    req(rv$df, rv$lon$series)
    if (!requireNamespace("psychonetrics", quietly = TRUE)) return()
    net <- tryCatch(withProgress(message = "Estimating the panel networks", value = .4,
      fit_panel_network(rv$df, rv$lon$series, prune_alpha = if (isTRUE(input$net_prune)) .01)),
      error = function(e) { showNotification(paste("The networks could not be estimated:", conditionMessage(e)), type = "error", duration = 20); NULL })
    req(net)
    rv$panel_net <- net
    log_decision(rv, "Over time", "Panel networks", if (net$pruned) "panelgvar, pruned at p < .01" else "panelgvar, all links")
  })

  output$network_plot <- renderPlot({
    req(rv$panel_net)
    net <- rv$panel_net
    graphics::par(mfrow = c(1, 3), mar = c(1, 1, 3, 1))
    k <- nrow(net$between)
    layout <- if (k == 2) matrix(c(-1, 0, 1, 0), 2, byrow = TRUE) else qgraph::qgraph(net$between, DoNotPlot = TRUE, layout = "circle")$layout
    draw <- function(m, title, directed) qgraph::qgraph(m, layout = layout, directed = directed, title = title,
      posCol = "#33526B", negCol = "#A65A34", maximum = max(.3, max(abs(unlist(net[1:3])))), labels = rownames(m),
      vsize = if (k == 2) 22 else 16, label.cex = 1.2, edge.labels = TRUE, edge.label.cex = 1.8, edge.label.color = "#1A1F2B", color = "#EFECF6", border.color = "#5B6472",
      fade = FALSE, theme = "classic")
    draw(net$temporal, "What follows what", TRUE)
    draw(net$contemporaneous, "Together at the same wave", FALSE)
    draw(net$between, "Stable, between people", FALSE)
  }, res = 100)

  output$network_findings_ui <- renderUI({
    req(rv$panel_net)
    fit <- rv$panel_net$fit
    finding_list(list(
      finding("info", "How to read the three pictures",
        "Arrows in the first are lagged effects from one wave to the next. Lines in the other two are partial correlations. Slate is positive, rust negative; thicker is stronger."),
      if (!is.na(fit["rmsea"])) finding(if (fit["cfi"] >= .95 && fit["rmsea"] <= .06) "ok" else "info",
        sprintf("Model fit: CFI %.3f, RMSEA %.3f", fit["cfi"], fit["rmsea"])),
      finding("info", "Fixed across people", "Unlike DSEM, these networks are the same for everyone; only the usual levels differ between people.", refs = "epskamp_panel")))
  })

  # ── DSEM (background job) ────────────────────────────────────────────────────
  job <- reactiveVal(NULL)

  output$dsem_missing_ui <- renderUI({
    if (requireNamespace("mlts", quietly = TRUE)) return(NULL)
    finding_list(list(finding("attention", "DSEM needs the mlts package",
      "It is free but not installed on this computer, and it brings the Stan sampler with it.",
      "Close SEMpathy, run install.packages(\"mlts\") in R, and start it again.")))
  })

  output$dsem_vars_summary_ui <- renderUI({
    req(rv$lon$vars)
    tags$dl(class = "sem-facts",
      tags$dt("Measures"), tags$dd(paste(rv$lon$vars, collapse = ", ")),
      tags$dt("Person"), tags$dd(rv$lon$id), tags$dt("Order"), tags$dd(rv$lon$time))
  })

  observeEvent(input$run_dsem_btn, {
    req(rv$df, rv$lon$vars)
    if (!requireNamespace("mlts", quietly = TRUE) || !is.null(job())) return()
    run <- if (identical(input$dsem_run, "custom")) list(chains = max(2, as.integer(input$dsem_chains %||% 4)), iter = max(200, as.integer(input$dsem_iter %||% 4000)))
           else input$dsem_run %||% "quick"
    spec <- dsem_job_spec(rv$df, rv$lon$id, rv$lon$time, rv$lon$vars, input$dsem_preset %||% "means", run)
    log_file <- tempfile("sempathy-dsem-", fileext = ".log")
    runner <- run_dsem_job
    environment(runner) <- globalenv()   # the child process does not have SEMpathy loaded
    process <- callr::r_bg(runner, args = list(spec = spec), stdout = log_file, stderr = "2>&1", supervise = TRUE)
    job(list(process = process, log = log_file, started = Sys.time(), spec = spec))
    rv$dsem_running <- TRUE
    updateActionButton(session, "run_dsem_btn", label = "Running\u2026", disabled = TRUE)
  })

  observeEvent(input$cancel_dsem_btn, {
    current <- job(); req(current)
    current$process$kill()
    finish_job()
    showNotification("DSEM stopped. Nothing was changed.", type = "message")
  })

  finish_job <- function() {
    job(NULL); rv$dsem_running <- FALSE
    updateActionButton(session, "run_dsem_btn", label = "Run DSEM", disabled = FALSE)
  }

  observe({
    current <- job(); req(current)
    if (current$process$is_alive()) { invalidateLater(1500); return() }
    result <- tryCatch(current$process$get_result(), error = function(e) e)
    finish_job()
    if (inherits(result, "error")) {
      message <- conditionMessage(result$parent %||% result)
      showNotification(paste("DSEM stopped with an error:", message), type = "error", duration = 30); return()
    }
    rv$dsem_result <- result
    log_decision(rv, "Over time", "DSEM", sprintf("%s; %s, %d chains of %d iterations", paste(result$vars, collapse = ", "),
      tolower(DSEM_PRESETS[[result$preset]]$label), result$chains, result$iter))
  })

  output$dsem_progress_ui <- renderUI({
    current <- job(); req(current)
    invalidateLater(1500)
    lines <- tryCatch(readLines(current$log, warn = FALSE), error = function(e) character(0))
    done <- dsem_progress(lines, current$spec$chains, current$spec$iter)
    elapsed <- as.numeric(difftime(Sys.time(), current$started, units = "secs"))
    left <- if (done > .05) elapsed * (1 - done) / done else NA
    div(class = "sem-card sem-running", role = "status",
      div(class = "sem-card-heading", h2("DSEM is running"),
        actionButton(session$ns("cancel_dsem_btn"), "Stop", class = "btn-outline-danger")),
      div(class = "sem-progress-track", div(class = "sem-progress-fill", style = sprintf("width:%.0f%%", 100 * done))),
      p(class = "hint", if (done < .01) sprintf("Preparing the sampler (%s so far). You can keep using SEMpathy; results appear here.", format_duration(elapsed))
        else sprintf("%.0f%% done, %s so far%s. You can keep using SEMpathy; results appear here.",
          100 * done, format_duration(elapsed), if (is.na(left)) "" else paste0(", about ", format_duration(left), " to go"))))
  })

  output$dsem_findings_ui <- renderUI({ req(rv$dsem_result); finding_list(explain_dsem(rv$dsem_result)) })
  output$dsem_apa_ui <- renderUI({
    req(rv$dsem_result); req(dsem_convergence(rv$dsem_result)$ok)
    e <- dsem_effects(rv$dsem_result)
    lagged <- e[grepl("^(Autoregression|Cross-lag)", e$Effect), ]
    apa_line(paste0("DSEM (", tolower(DSEM_PRESETS[[rv$dsem_result$preset]]$label), "; ", rv$dsem_result$chains, " chains \u00d7 ",
      format(rv$dsem_result$iter, big.mark = ","), " iterations): ",
      paste(sprintf("%s = %s, 95%% CrI %s", lagged$Effect, num(lagged$Estimate, 2), vapply(seq_len(nrow(lagged)), function(i) ci(lagged$Lower[i], lagged$Upper[i]), "")), collapse = "; "), "."))
  })
  output$dsem_code <- renderText({
    req(rv$dsem_result)
    paste(longitudinal_script(list(dsem_result = rv$dsem_result, lon = rv$lon)), collapse = "\n")
  })
  output$dsem_table <- renderDT({
    req(rv$dsem_result)
    effects <- dsem_effects(rv$dsem_result)
    effects[c("Estimate", "SD", "Lower", "Upper", "Rhat")] <- lapply(effects[c("Estimate", "SD", "Lower", "Upper", "Rhat")], round, 3)
    effects[c("ESS", "TailESS")] <- lapply(effects[c("ESS", "TailESS")], round)
    names(effects) <- c("Description", "Parameter", if (dsem_convergence(rv$dsem_result)$ok) "Mean" else "Mean (provisional)",
                        "SD", "2.5%", "97.5%", "R\u0302", "Bulk ESS", "Tail ESS")
    effects <- effects[c(2, 1, 3:9)]
    datatable(effects, options = list(dom = "t", ordering = FALSE, pageLength = 50), rownames = FALSE, class = "display compact sem-param-table")
  })
  output$download_dsem <- downloadHandler(
    filename = function() paste0("sempathy_dsem_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) utils::write.csv(rv$dsem_result$summary, file, row.names = FALSE))
  })
}

format_duration <- function(seconds) {
  if (seconds < 60) return(sprintf("%.0f seconds", seconds))
  minutes <- round(seconds / 60)
  if (minutes < 60) sprintf("%d minute%s", minutes, if (minutes == 1) "" else "s") else sprintf("%.1f hours", minutes / 60)
}
