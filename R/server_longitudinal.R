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
    for (tab in c("lon_panel", "lon_growth", "lon_network")) (if (identical(shape, "panel")) showTab else hideTab)("lon_tabs", tab, session = session)
    (if (identical(shape, "diary")) showTab else hideTab)("lon_tabs", "lon_dsem", session = session)
  }, ignoreNULL = FALSE)

  # Drawn already set to the detected shape, so a quick Confirm never uses a stale default.
  output$shape_choice_ui <- renderUI({
    # The design confirmed on the Data page comes first, then what the data look like.
    guess <- if (isTRUE(rv$design$type %in% c("panel", "diary"))) rv$design$type else if (identical(detected()$shape, "diary")) "diary" else "panel"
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

  # Repeated measures: the scales confirmed at every wave on the Scales page (scored as the mean of
  # their items at each wave), and columns that already hold one score per wave.
  series_choices <- reactive({
    map <- longitudinal_scale_map(rv$latent_vars %||% list())
    from_scales <- if (length(map)) stats::setNames(paste0("scale:", names(map)),
      sprintf("%s: scale from step 2, mean of its %d items at waves %s", names(map), vapply(map, function(m) length(m$items), 0L),
              vapply(map, function(m) paste(m$waves, collapse = ", "), ""))) else character(0)
    series <- wave_series(rv$df %||% data.frame())
    # Item columns are matched as scales, not as measures of their own.
    in_scales <- unlist(lapply(map, function(m) unlist(m$items)), use.names = FALSE)
    series <- Filter(function(x) !any(x$columns %in% in_scales) && !any(x$columns %in% unlist(rv$latent_vars, use.names = FALSE)), series)
    c(from_scales, if (length(series)) stats::setNames(names(series), sprintf("%s: %s", names(series), vapply(series, function(s) paste(s$columns, collapse = ", "), ""))))
  })

  output$series_ui <- renderUI({
    choices <- series_choices()
    if (!length(choices)) return(p(class = "hint", "No columns that end in a wave number (such as stress_t1, stress_t2) were found. Name the columns that way in your file, then load it again."))
    explicit <- intersect(c(grep("^scale:", choices, value = TRUE), names(Filter(function(s) s$explicit, wave_series(rv$df)))), choices)
    tagList(
      checkboxGroupInput(session$ns("lon_series"), NULL, choices = choices,
                         selected = { prev <- intersect(isolate(rv$lon$picked %||% names(rv$lon$series)), choices)
                                      if (length(prev)) prev else explicit }, width = "100%"),
      if (any(grepl("^scale:", choices))) p(class = "hint", "Scale scores carry measurement error and assume the scale is invariant over time: test that on the CFA page (Invariance, across waves) first."))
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
                     choices = setdiff(numeric_cols, c(chosen_id, d$time, person_level_columns(df, chosen_id))), multiple = TRUE,
                     selected = rv$lon$vars %||% utils::head(setdiff(numeric_cols, c(chosen_id, d$time, person_level_columns(df, chosen_id))), 2),
                     options = list(maxItems = 4)),
      selectInput(session$ns("diary_day"), "Several prompts a day? Which column gives the day",
                  choices = c("One measurement a day (no day column)" = "", setdiff(names(df), chosen_id)), selected = rv$lon$day %||% ""),
      conditionalPanel(sprintf("input['%s'] != ''", session$ns("diary_day")),
        numericInput(session$ns("diary_overnight"), "Missing rows added overnight", rv$lon$overnight %||% 1, min = 1, max = 20, step = 1, width = "220px"),
        p(class = "hint", "The order column is then the prompt number. Each night is filled with this many missing prompts, so no lag spans a night. One is common; more if nights are much longer than the gap between prompts.")))
  })

  observeEvent(input$confirm_lon_btn, {
    req(rv$df, input$lon_shape)
    if (identical(input$lon_shape, "panel")) {
      chosen <- input$lon_series %||% character(0)
      if (length(chosen) < 2) { showNotification("Tick at least two measures.", type = "warning"); return() }
      all_series <- wave_series(rv$df)
      series <- lapply(all_series[intersect(chosen, names(all_series))], `[[`, "columns")
      # Scales: mean of the items at each wave, added to the data as one column per wave.
      map <- longitudinal_scale_map(rv$latent_vars %||% list())
      for (key in grep("^scale:", chosen, value = TRUE)) {
        stem <- sub("^scale:", "", key); m <- map[[stem]]; if (is.null(m)) next
        existing <- paste0(lavaan_safe_name(m$factors), "_mean")
        if (!all(existing %in% names(rv$df))) {
          tot <- compute_scale_totals(rv$df, rv$latent_vars[m$factors], "mean")
          rv$df <- tot$df; rv$totals_added <- unique(c(rv$totals_added, tot$added))
          rv$variable_labels <- c(rv$variable_labels, tot$labels)
          existing <- tot$added
        }
        series[[stem]] <- existing
      }
      series <- series[intersect(c(sub("^scale:", "", chosen)), names(series))]
      if (length(unique(lengths(series))) != 1) {
        showNotification("The ticked measures have different numbers of waves. Tick measures with the same waves.", type = "warning"); return()
      }
      if (lengths(series)[1] < 3) { showNotification("Panel models need at least three waves.", type = "warning"); return() }
      rv$lon <- list(shape = "panel", series = series, picked = chosen)
      log_decision(rv, "Over time", "Panel measures", paste(sprintf("%s (%s)", names(series), vapply(series, paste, "", collapse = ", ")), collapse = "; "))
      updateTabsetPanel(session, "lon_tabs", selected = "lon_panel")
    } else {
      vars <- input$diary_vars %||% character(0)
      if (!length(vars)) { showNotification("Choose at least one measure.", type = "warning"); return() }
      if (identical(input$diary_id, input$diary_time) || any(c(input$diary_id, input$diary_time) %in% vars)) {
        showNotification("The person, the order and the measures must be different columns.", type = "warning"); return()
      }
      day <- input$diary_day %||% ""
      if (nzchar(day) && (day %in% c(input$diary_id, input$diary_time, vars) || !is.numeric(rv$df[[day]]) && !inherits(rv$df[[day]], "Date"))) {
        showNotification("The day column must be a separate column of day numbers or dates.", type = "warning"); return()
      }
      # With a day column the prompt number may restart each day; the order is then day, then prompt.
      key <- if (nzchar(day)) as.numeric(rv$df[[day]]) * 1e6 + as.numeric(rv$df[[input$diary_time]]) else as.numeric(rv$df[[input$diary_time]])
      order_ok <- all(tapply(key, rv$df[[input$diary_id]], function(v) all(diff(v) > 0)))
      if (!isTRUE(order_ok)) {
        showNotification(if (nzchar(day)) "Within each person, day and prompt number must go up without repeats. Check that you picked the right columns."
                         else "Within each person, the order column must go up without repeats. Check that you picked the right columns.", type = "error", duration = 10); return()
      }
      overnight <- max(1L, as.integer(input$diary_overnight %||% 1))
      rv$lon <- list(shape = "diary", id = input$diary_id, time = input$diary_time, vars = vars,
                     day = if (nzchar(day)) day, overnight = if (nzchar(day)) overnight)
      log_decision(rv, "Over time", "Diary measures", sprintf("%s, person = %s, order = %s%s", paste(vars, collapse = ", "), input$diary_id, input$diary_time,
        if (nzchar(day)) sprintf(", day = %s, %d missing %s overnight", day, overnight, if (overnight == 1) "row" else "rows") else ""))
      updateTabsetPanel(session, "lon_tabs", selected = "lon_dsem")
    }
    rv$panel_result <- NULL; rv$panel_net <- NULL; rv$dsem_result <- NULL; rv$growth_result <- NULL
  })

  output$lon_readiness_ui <- renderUI({
    lon <- rv$lon
    req(lon$shape, rv$df)
    findings <- if (lon$shape == "diary") diary_readiness(rv$df, lon$id, lon$time, lon$vars, lon$day, lon$overnight %||% 1) else {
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

  # What predicts what: asked for every pair of measures, with no answer preselected.
  panel_pairs <- reactive({ req(rv$lon$series); k <- names(rv$lon$series); if (length(k) < 2) list() else utils::combn(k, 2, simplify = FALSE) })
  pair_id <- function(p) session$ns(paste0("cross_", make.names(p[1]), "__", make.names(p[2])))
  output$panel_paths_ui <- renderUI({
    pairs <- panel_pairs(); req(length(pairs))
    tagList(
      p(class = "hint", "Each measure predicts itself at the next wave (its autoregressive effect). Which cross-lagged effects should the model estimate?"),
      lapply(pairs, function(p) selectInput(pair_id(p), sprintf("%s and %s", p[1], p[2]),
        c("Choose\u2026" = "", stats::setNames("both", "Both directions (test which way it runs)"),
          stats::setNames("ab", sprintf("%s \u2192 %s only", p[1], p[2])), stats::setNames("ba", sprintf("%s \u2192 %s only", p[2], p[1])),
          stats::setNames("none", "Neither (no cross-lagged effect)")),
        isolate(input[[paste0("cross_", make.names(p[1]), "__", make.names(p[2]))]]) %||% "", width = "100%")),
      p(class = "hint", "Estimate both directions when the direction is the question. Leave a direction out only if theory or the design rules it out: an effect left out is fixed at zero, which can bias the others."))
  })
  chosen_cross <- function() {
    pairs <- panel_pairs()
    answers <- vapply(pairs, function(p) input[[paste0("cross_", make.names(p[1]), "__", make.names(p[2]))]] %||% "", "")
    if (any(!nzchar(answers))) return(NULL)
    unlist(Map(function(p, a) switch(a, both = c(paste0(p[1], "->", p[2]), paste0(p[2], "->", p[1])),
                                    ab = paste0(p[1], "->", p[2]), ba = paste0(p[2], "->", p[1]), none = character(0)),
               pairs, answers), use.names = FALSE) %||% character(0)
  }

  observeEvent(input$fit_panel_btn, {
    req(rv$df, rv$lon$series)
    cross <- chosen_cross()
    if (is.null(cross)) { showNotification("Choose which cross-lagged effects to estimate for every pair of measures.", type = "warning", duration = 8); return() }
    withProgress(message = "Fitting the RI-CLPM and the CLPM", value = .3, {
      res <- fit_panel_models(rv$df, rv$lon$series, stationary = isTRUE(input$panel_stationary),
                              estimator = input$panel_estimator %||% "MLR", missing = input$panel_missing %||% "fiml", cross = cross)
    })
    if (!is_lav(res$riclpm)) {
      showNotification(paste("The RI-CLPM could not be fitted:", res$riclpm$error), type = "error", duration = 20); return()
    }
    rv$panel_result <- res
    log_decision(rv, "Over time", "Panel model", sprintf("RI-CLPM and CLPM, %s lagged effects, %s with %s; cross-lagged effects: %s",
      if (isTRUE(input$panel_stationary)) "time-invariant" else "time-varying", res$estimator, toupper(res$missing),
      if (length(cross)) paste(sub("->", " \u2192 ", cross, fixed = TRUE), collapse = ", ") else "none"))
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
  output$panel_syntax <- renderText({ req(rv$panel_result); build_panel_model(rv$panel_result$series, "riclpm", rv$panel_result$stationary, rv$panel_result$cross) })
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
      `RI-CLPM Est.` = num(ri$Estimate, 3), SE = num(ri$SE, 3), Beta = num(ri$Beta, 3), p = vapply(ri$p, apa_p, ""),
      CLPM_Beta = num(cl$Beta[m], 3), `CLPM p` = vapply(cl$p[m], apa_p, ""), check.names = FALSE)
    names(table)[names(table) == "Beta"] <- "\u03b2"
    names(table)[names(table) == "CLPM_Beta"] <- "CLPM \u03b2"
    datatable(table, options = list(dom = "t", ordering = FALSE, columnDefs = list(list(className = "dt-right", targets = c(2, 3, 4, 6)))), rownames = FALSE)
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

  # ── Growth curves ──
  output$growth_measures_ui <- renderUI({
    req(rv$lon$series)
    checkboxGroupInput(session$ns("growth_measures"), "Measures (two or more: a parallel-process model)", choices = names(rv$lon$series),
                       selected = isolate(input$growth_measures) %||% names(rv$lon$series)[1])
  })
  output$growth_times_ui <- renderUI({
    req(rv$lon$series)
    waves <- length(rv$lon$series[[1]])
    textInput(session$ns("growth_times"), "Time scores (one per wave)", paste(seq_len(waves) - 1, collapse = ", "))
  })
  output$growth_covariates_ui <- renderUI({
    req(rv$df, rv$lon$series)
    waves <- unlist(rv$lon$series, use.names = FALSE)
    cols <- setdiff(names(rv$df)[vapply(rv$df, is.numeric, logical(1))], waves)
    if (!length(cols)) return(NULL)
    selectizeInput(session$ns("growth_covariates"), "Predictors of the growth factors (optional)", cols, multiple = TRUE,
                   options = list(placeholder = "None"))
  })
  output$growth_shape_table <- renderTable({
    st <- rv$growth_result$shape_table; req(st)
    out <- data.frame(Shape = st$Shape, ChiSq = num(st$ChiSq, 2), df = as.integer(st$df), CFI = num0(st$CFI, 3), RMSEA = num0(st$RMSEA, 3),
                      AIC = num(st$AIC, 1), BIC = num(st$BIC, 1), check.names = FALSE)
    names(out)[2] <- "\u03c7\u00b2"
    out
  }, align = "lrrrrrr")
  observeEvent(input$fit_growth_btn, {
    req(rv$df, rv$lon$series)
    chosen <- input$growth_measures %||% character(0)
    if (!length(chosen)) { showNotification("Tick at least one measure.", type = "warning"); return() }
    times <- suppressWarnings(as.numeric(strsplit(input$growth_times %||% "", "[,; ]+")[[1]]))
    if (anyNA(times) || length(times) != length(rv$lon$series[[1]])) {
      showNotification("Give one numeric time score per wave, separated by commas.", type = "warning"); return() }
    res <- withProgress(message = "Fitting the growth curve", value = .4,
      fit_growth(rv$df, rv$lon$series[chosen], input$growth_shape %||% "linear", times,
                 input$growth_estimator %||% "MLR", input$growth_missing %||% "fiml", covariates = input$growth_covariates %||% character(0)))
    if (!is_lav(res$fit)) { showNotification(paste("The growth curve could not be fitted:", res$fit$error), type = "error", duration = 20); return() }
    rv$growth_result <- res
    log_decision(rv, "Over time", "Growth curve", sprintf("%s; %s; time scores %s; %s with %s", paste(chosen, collapse = ", "),
      tolower(GROWTH_SHAPES[[res$shape]]$label), paste(res$times, collapse = ", "), res$estimator, toupper(res$missing))
      |> paste0(if (length(res$covariates)) paste0("; predictors ", paste(res$covariates, collapse = ", ")) else ""))
  })
  output$growth_findings_ui <- renderUI({ req(rv$growth_result); finding_list(explain_growth(rv$growth_result)) })
  output$growth_apa_ui <- renderUI({
    r <- rv$growth_result; req(is_lav(r$fit))
    gp <- growth_parameters(r)
    sl <- gp[gp$Parameter == "Mean slope", ]
    apa_line(paste0(GROWTH_SHAPES[[r$shape]]$label, " growth curve: ", apa_fit(get_fit_indices(r$fit)), ". Mean slope: ",
      paste(sprintf("%s %s (SE = %s), %s", sl$Measure, num(sl$Estimate, 3), num(sl$SE, 3), vapply(sl$p, pval, "")), collapse = "; "), "."))
  })
  output$growth_plot <- renderPlot({ r <- rv$growth_result; req(is_lav(r$fit)); growth_plot(rv$df, r) }, res = 100)
  output$growth_table <- renderDT({
    r <- rv$growth_result; req(r)
    gp <- growth_parameters(r)
    tab <- data.frame(Measure = gp$Measure, Parameter = gp$Parameter, Estimate = num(gp$Estimate, 3), SE = num(gp$SE, 3),
                      p = vapply(gp$p, apa_p, ""), r = ifelse(is.na(gp$r), "", num0(gp$r, 2)), check.names = FALSE)
    datatable(tab, options = list(dom = "t", ordering = FALSE, pageLength = 100, columnDefs = list(list(className = "dt-right", targets = 2:5))), rownames = FALSE)
  })
  output$growth_syntax <- renderText({ r <- rv$growth_result; req(r); build_growth_model(r$series, r$shape, r$times, covariates = r$covariates %||% character(0)) })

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
      if (!is.na(fit["rmsea"])) overfit_check(list(converged = TRUE, tli = unname(fit["tli"]), chisq = unname(fit["chisq"]), df = unname(fit["df"]),
                                                   npar = unname(fit["npar"]), nobs = unname(fit["nobs"]))),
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
      tags$dt("Person"), tags$dd(rv$lon$id), tags$dt("Order"), tags$dd(rv$lon$time),
      if (!is.null(rv$lon$day)) tagList(tags$dt("Day"), tags$dd(sprintf("%s, %d overnight", rv$lon$day, rv$lon$overnight %||% 1L))))
  })

  # ── Person-level variables: predictors and outcomes of the random effects ──
  output$dsem_person_ui <- renderUI({
    req(rv$lon$id)
    cols <- person_level_columns(rv$df, rv$lon$id, c(rv$lon$time, rv$lon$day, rv$lon$vars))
    if (!length(cols)) return(p(class = "hint", "No column holds one value per person (a variable measured once), so there is nothing to add here."))
    tagList(
      selectizeInput(session$ns("dsem_covariates"), "Predict the random effects from", choices = cols, multiple = TRUE,
                     selected = isolate(input$dsem_covariates), options = list(placeholder = paste("e.g.", cols[1]))),
      selectizeInput(session$ns("dsem_outcomes"), "Predict an outcome from the random effects", choices = cols, multiple = TRUE,
                     selected = isolate(input$dsem_outcomes), options = list(placeholder = "None")),
      p(class = "hint", "With every parameter random, outcomes are part of the model. Otherwise mlts 2.0.1 cannot sample them, so they are estimated in a second step from plausible values of the person parameters."),
      checkboxInput(session$ns("dsem_censor"), "Floor effect: treat the lowest score as censored", FALSE))
  })

  # ── Which parameters vary across persons ──
  # The presets are shortcuts; the checkboxes below are what is estimated. Choosing a preset
  # sets the boxes, and editing the boxes switches the preset to the one they match (or Custom).
  dsem_choices <- function(params) {
    v <- rv$lon$vars
    list(names = lapply(params, function(p) HTML(sprintf('<span class="sem-sym">%s</span> %s', dsem_symbol(p),
                   htmltools::htmlEscape(dsem_effects(list(summary = data.frame(Param = p), vars = v))$Effect)))),
         values = params)
  }
  output$dsem_structure_ui <- renderUI({
    req(length(rv$lon$vars) >= 1)
    q <- length(rv$lon$vars); names <- dsem_param_names(q)
    start <- dsem_structure(q, isolate(input$dsem_preset) %||% "means")
    lagged <- dsem_choices(names$phi); volatility <- dsem_choices(names$lnsigma)
    tagList(
      p(class = "hint", HTML("Person means \u03bc are always random: that is the within/between split that makes the model a DSEM. Everything else can be the same for everyone (fixed) or differ between persons (random).")),
      checkboxGroupInput(session$ns("dsem_random_phi"), "Random lagged effects (\u03c6)", choiceNames = lagged$names, choiceValues = lagged$values,
                         selected = intersect(start$random, names$phi)),
      checkboxGroupInput(session$ns("dsem_random_ln"), "Random innovation variances", choiceNames = volatility$names, choiceValues = volatility$values,
                         selected = intersect(start$random, names$lnsigma)),
      if (q > 1) checkboxInput(session$ns("dsem_independent"), HTML("Uncorrelated innovations, r(\u03b6<sub>k</sub>, \u03b6<sub>l</sub>) = 0"), FALSE),
      uiOutput(session$ns("dsem_structure_summary")))
  })
  # What predicts what: asked for every pair of measures, with no answer preselected, as for the
  # panel models. Each measure always predicts itself on the next occasion.
  dsem_pairs <- reactive({ v <- rv$lon$vars; if (length(v) < 2) list() else utils::combn(v, 2, simplify = FALSE) })
  dsem_pair_key <- function(p) paste0("dsem_cross_", make.names(p[1]), "__", make.names(p[2]))
  output$dsem_paths_ui <- renderUI({
    pairs <- dsem_pairs()
    if (!length(pairs)) return(p(class = "hint", "With one measure the model has only its carry-over (autoregressive) effect."))
    tagList(
      p(class = "hint", "Each measure predicts itself at the next occasion (carry-over). Which spill-over (cross-lagged) effects should the model estimate?"),
      lapply(pairs, function(p) selectInput(session$ns(dsem_pair_key(p)), sprintf("%s and %s", p[1], p[2]),
        c("Choose\u2026" = "", stats::setNames("both", "Both directions (test which way it runs)"),
          stats::setNames("ab", sprintf("%s \u2192 %s only", p[1], p[2])), stats::setNames("ba", sprintf("%s \u2192 %s only", p[2], p[1])),
          stats::setNames("none", "Neither (no spill-over)")),
        isolate(input[[dsem_pair_key(p)]]) %||% "", width = "100%")),
      p(class = "hint", "Leave a direction out only if theory or the design rules it out: an omitted effect is fixed at zero, which can bias the others."))
  })
  # The cross-lagged parameters to fix at zero; NULL while a pair is unanswered.
  dsem_zero_now <- reactive({
    pairs <- dsem_pairs(); if (!length(pairs)) return(character(0))
    answers <- vapply(pairs, function(p) input[[dsem_pair_key(p)]] %||% "", "")
    if (any(!nzchar(answers))) return(NULL)
    cm <- dsem_cross_map(rv$lon$vars)
    keep <- unlist(Map(function(p, a) switch(a, both = list(c(p[1], p[2]), c(p[2], p[1])), ab = list(c(p[1], p[2])), ba = list(c(p[2], p[1])), none = list()),
                       pairs, answers), recursive = FALSE)
    kept <- vapply(keep, paste, "", collapse = "->")
    cm$param[!paste(cm$from, cm$to, sep = "->") %in% kept]
  })
  dsem_structure_now <- reactive({
    req(length(rv$lon$vars) >= 1)
    dsem_structure_clean(length(rv$lon$vars), c(input$dsem_random_phi, input$dsem_random_ln), dsem_zero_now() %||% character(0), input$dsem_independent)
  })
  output$dsem_structure_summary <- renderUI({
    s <- dsem_structure_now(); q <- length(rv$lon$vars)
    p(class = "hint", sprintf("%d random effects per person (%d means + %d other), %d between-person correlations.",
      q + length(s$random), q, length(s$random), choose(q + length(s$random), 2)),
      if (length(s$random) > q) " Many random effects need long series (T \u2248 50+) and long runs.")
  })
  observeEvent(input$dsem_preset, {
    req(input$dsem_preset != "custom", length(rv$lon$vars) >= 1)
    q <- length(rv$lon$vars); names <- dsem_param_names(q); s <- dsem_structure(q, input$dsem_preset)
    updateCheckboxGroupInput(session, "dsem_random_phi", selected = as.character(intersect(s$random, names$phi)))
    updateCheckboxGroupInput(session, "dsem_random_ln", selected = as.character(intersect(s$random, names$lnsigma)))
    if (q > 1) updateCheckboxInput(session, "dsem_independent", value = FALSE)
  }, ignoreInit = TRUE)
  observeEvent(dsem_structure_now(), {
    matched <- dsem_preset_of(length(rv$lon$vars), dsem_structure_now())
    if (!identical(matched, input$dsem_preset)) updateRadioButtons(session, "dsem_preset", selected = matched)
  }, ignoreInit = TRUE)

  observeEvent(input$run_dsem_btn, {
    req(rv$df, rv$lon$vars)
    if (!requireNamespace("mlts", quietly = TRUE) || !is.null(job())) return()
    run <- if (identical(input$dsem_run, "custom")) list(chains = max(2, as.integer(input$dsem_chains %||% 4)), iter = max(200, as.integer(input$dsem_iter %||% 4000)))
           else input$dsem_run %||% "quick"
    if (is.null(dsem_zero_now())) { showNotification("Choose which spill-over (cross-lagged) effects to estimate for every pair of measures.", type = "warning", duration = 8); return() }
    structure <- tryCatch(dsem_structure_now(), error = function(e) NULL)
    covariates <- input$dsem_covariates; outcomes <- input$dsem_outcomes
    if (length(intersect(covariates, outcomes))) { showNotification("A variable cannot be both a predictor and an outcome of the random effects.", type = "warning"); return() }
    spec <- dsem_job_spec(rv$df, rv$lon$id, rv$lon$time, rv$lon$vars, input$dsem_preset %||% "means", run, structure,
                          day = rv$lon$day, overnight = rv$lon$overnight %||% 1, covariates = covariates, outcomes = outcomes,
                          censor_floor = isTRUE(input$dsem_censor))
    log_file <- tempfile("sempathy-dsem-", fileext = ".log")
    runner <- run_dsem_job; r2 <- dsem_within_r2; pv <- dsem_outcomes_pv
    # The child process does not have SEMpathy loaded.
    environment(runner) <- globalenv(); environment(r2) <- globalenv(); environment(pv) <- globalenv()
    process <- callr::r_bg(runner, args = list(spec = spec, r2 = r2, pv = pv), stdout = log_file, stderr = "2>&1", supervise = TRUE)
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
    log_decision(rv, "Over time", "DSEM", sprintf("%s; %s, %d chains of %d iterations%s%s", paste(result$vars, collapse = ", "),
      dsem_structure_label(result), result$chains, result$iter,
      if (length(result$covariates)) paste0("; random effects predicted by ", paste(result$covariates, collapse = ", ")) else "",
      if (length(result$outcomes)) paste0("; outcomes ", paste(result$outcomes, collapse = ", ")) else ""))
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
    lagged <- e[e$Type %in% c("phi_auto", "phi_cross"), ]
    apa_line(paste0("DSEM (", dsem_structure_label(rv$dsem_result), "; ", rv$dsem_result$chains, " chains \u00d7 ",
      format(rv$dsem_result$iter, big.mark = ","), " iterations): ",
      paste(sprintf("%s (%s) = %s, 95%% CrI %s", vapply(lagged$Param, dsem_symbol, "", html = FALSE), tolower(lagged$Effect), num(lagged$Estimate, 2), vapply(seq_len(nrow(lagged)), function(i) ci(lagged$Lower[i], lagged$Upper[i]), "")), collapse = "; "), "."))
  })
  output$dsem_code <- renderText({
    req(rv$dsem_result)
    paste(longitudinal_script(list(dsem_result = rv$dsem_result, lon = rv$lon)), collapse = "\n")
  })
  dsem_dt <- function(effects, provisional) {
    defs <- vapply(effects$Type, function(t) gsub("<[^>]+>", "", DSEM_PARAMETER_TYPES[[t]]$def), "")
    table <- data.frame(
      Parameter = sprintf('<span class="sem-sym" title="%s">%s</span><br><code class="sem-mlts-name">%s</code>',
                          htmltools::htmlEscape(defs, attribute = TRUE), effects$Symbol, htmltools::htmlEscape(effects$Param)),
      Description = htmltools::htmlEscape(effects$Effect),
      Level = vapply(effects$Type, function(t) DSEM_PARAMETER_TYPES[[t]]$level, ""),
      Mean = num(effects$Estimate, 3), SD = num(effects$SD, 3),
      `95% CrI` = vapply(seq_len(nrow(effects)), function(i) ci(effects$Lower[i], effects$Upper[i], 3), ""),
      Rhat = num(effects$Rhat, 3), `Bulk ESS` = round(effects$ESS), `Tail ESS` = round(effects$TailESS),
      check.names = FALSE, stringsAsFactors = FALSE)
    names(table)[names(table) == "Rhat"] <- "R\u0302"
    if (provisional) names(table)[names(table) == "Mean"] <- "Mean (provisional)"
    # Fixed decimals (R-hat shows as 1.000, not 1), right-aligned so the columns line up.
    datatable(table, escape = FALSE, options = list(dom = "t", ordering = FALSE, pageLength = 100,
                columnDefs = list(list(className = "dt-right", targets = c(3, 4, 6, 7, 8)))), rownames = FALSE,
              class = "display compact sem-param-table")
  }
  output$dsem_table <- renderDT({
    req(rv$dsem_result)
    dsem_dt(dsem_effects(rv$dsem_result), !dsem_convergence(rv$dsem_result)$ok)
  })
  output$dsem_cor_table <- renderDT({
    req(rv$dsem_result)
    cors <- dsem_effects(rv$dsem_result, correlations = TRUE)
    validate(need(!is.null(cors), "Only one random effect per person, so there are no correlations between them."))
    dsem_dt(cors, !dsem_convergence(rv$dsem_result)$ok)
  })
  output$dsem_key_ui <- renderUI({
    req(rv$dsem_result)
    r <- rv$dsem_result
    v <- r$vars
    present <- unique(dsem_effects(r)$Type)
    if (!is.null(dsem_effects(r, correlations = TRUE))) present <- c(present, "r_re")
    structure <- r$structure %||% dsem_structure(length(v), r$preset %||% "means")
    tagList(
      div(class = "sem-equations",
        p(HTML(sprintf("<strong>Within</strong> (person <em>i</em>, occasion <em>t</em>): y<sub><em>it</em></sub> = \u03bc<sub><em>i</em></sub> + w<sub><em>it</em></sub>, &nbsp; w<sub><em>it</em></sub> = \u03a6<sub><em>i</em></sub> w<sub><em>i</em>,<em>t</em>\u22121</sub> + \u03b6<sub><em>it</em></sub>, &nbsp; \u03b6<sub><em>it</em></sub> ~ N(0, \u03a3<sub>\u03b6%s</sub>)",
          if (any(grepl("^ln", structure$random))) ",<em>i</em>" else ""))),
        p(HTML(paste0("<strong>Between</strong>: the person-specific parameters (\u03bc<sub><em>i</em></sub> and any random \u03c6 or ln \u03c3<sup>2</sup>) are multivariate normal around the fixed effects",
          if (length(r$covariates)) paste0(" plus the effects of ", htmltools::htmlEscape(paste(r$covariates, collapse = ", ")), " (grand-mean centred)") else "",
          ", with SDs \u03c3<sub>\u00b7</sub> and correlations \u03c1(\u00b7, \u00b7).",
          if (length(r$outcomes)) paste0(" ", htmltools::htmlEscape(paste(r$outcomes, collapse = ", ")), " is regressed on all person-specific parameters.") else "")))),
      p(class = "hint", HTML(paste0("Subscripts: ", paste(sprintf("%d = %s", seq_along(v), htmltools::htmlEscape(v)), collapse = ", "),
        ". In \u03c6<sub><em>kl</em></sub>, <em>k</em> is the outcome at <em>t</em> and <em>l</em> the predictor at <em>t</em>\u22121."))),
      tags$dl(class = "sem-param-key",
        lapply(DSEM_PARAMETER_TYPES[intersect(names(DSEM_PARAMETER_TYPES), present)], function(t) tagList(
          tags$dt(HTML(sprintf('<span class="sem-sym">%s</span> %s <span class="sem-level">%s</span>', t$symbol, t$kind, t$level))),
          tags$dd(HTML(t$def), p(class = "sem-plain", t$plain))))),
      p(class = "hint", "Notation follows ", cite_narrative("asparouhov_dsem"), " and ", cite_narrative("hamaker_grasman"), "."))
  })
  # ── Trace plots ──
  output$dsem_trace_choice_ui <- renderUI({
    req(rv$dsem_result$trace)
    e <- rbind(dsem_effects(rv$dsem_result), dsem_effects(rv$dsem_result, correlations = TRUE))
    params <- intersect(e$Param, dimnames(rv$dsem_result$trace)[[3]])
    req(length(params) > 0)
    first <- e$Param[e$Type %in% c("phi_auto", "phi_cross")][1] %||% params[1]
    selectInput(session$ns("dsem_trace_param"), "Parameter", choices = stats::setNames(params, e$Effect[match(params, e$Param)]),
                selected = isolate(input$dsem_trace_param) %||% first, width = "100%")
  })
  output$dsem_trace_plot <- renderPlot({
    r <- rv$dsem_result; req(r$trace, input$dsem_trace_param, input$dsem_trace_param %in% dimnames(r$trace)[[3]])
    e <- rbind(dsem_effects(r), dsem_effects(r, correlations = TRUE))
    dsem_trace_plot(r$trace, input$dsem_trace_param, e$Effect[match(input$dsem_trace_param, e$Param)])
  }, res = 100)

  output$dsem_ppc_ui <- renderUI({
    r <- rv$dsem_result; req(r$ppc_png)
    div(class = "sem-card", h2("Posterior predictive check"),
      plotOutput(session$ns("dsem_ppc_img"), height = "auto"),
      p(class = "hint", "Data simulated from the fitted model (coloured) against the observed data (green). Where they part, the model misses a feature of the data, such as skew or a floor. mlts marks this check as developmental."))
  })
  output$dsem_ppc_img <- renderImage({
    r <- rv$dsem_result; req(r$ppc_png)
    f <- tempfile(fileext = ".png"); writeBin(r$ppc_png, f)
    list(src = f, contentType = "image/png", width = "100%", alt = "Posterior predictive check")
  }, deleteFile = TRUE)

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
