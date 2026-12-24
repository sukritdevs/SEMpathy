#' @include mod_power.R
NULL

server_power <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  # NOTE ON DYNAMIC IDS: see server_scales.R. Ids created inside renderUI are wrapped in session$ns().

  # ── RMSEA-based ──
  observeEvent(input$rmsea_test, {
    t <- RMSEA_TESTS[[input$rmsea_test]]; req(t)
    updateNumericInput(session, "rmsea_alt", value = t$rmsea1)
  }, ignoreInit = TRUE)

  fitted_models <- reactive({
    out <- list()
    if (is_lav(rv$sem_fit)) out$sem <- list(label = "My structural model", fit = rv$sem_fit)
    if (is_lav(rv$cfa_fit)) out$cfa <- list(label = "My measurement model (CFA)", fit = rv$cfa_fit)
    if (!is.null(rv$med_result$fit) && is_lav(rv$med_result$fit)) out$med <- list(label = "My mediation model", fit = rv$med_result$fit)
    out
  })
  output$rmsea_df_from_model_ui <- renderUI({
    m <- fitted_models(); req(length(m) > 0)
    df <- vapply(m, function(x) as.numeric(lavaan::fitMeasures(x$fit, "df")), 0)
    p(class = "hint", "Your fitted models: ", paste(sprintf("%s, df = %d", vapply(m, `[[`, "", "label"), as.integer(df)), collapse = "; "), ".")
  })

  observeEvent(input$run_rmsea_btn, {
    t <- RMSEA_TESTS[[input$rmsea_test %||% "close"]]
    df <- as.integer(input$rmsea_df %||% NA); alt <- as.numeric(input$rmsea_alt %||% NA); a <- as.numeric(input$rmsea_alpha %||% .05)
    if (is.na(df) || df < 1 || is.na(alt) || alt == t$rmsea0) { showNotification("Give the model's df and an RMSEA that differs from the null value.", type = "warning"); return() }
    if ((t$rmsea0 == 0 || input$rmsea_test == "close") && alt < t$rmsea0) { showNotification("For this test the alternative RMSEA must be above the null value.", type = "warning"); return() }
    if (input$rmsea_test == "not_close" && alt >= t$rmsea0) { showNotification("For the test of not-close fit the alternative RMSEA must be below .05.", type = "warning"); return() }
    res <- list(test = input$rmsea_test, df = df, rmsea0 = t$rmsea0, rmsea1 = alt, alpha = a, find = input$rmsea_find)
    if (identical(input$rmsea_find, "n")) { res$power <- as.numeric(input$rmsea_power); res$n <- n_rmsea(df, t$rmsea0, alt, a, res$power) }
    else { res$n <- as.integer(input$rmsea_n); res$power <- power_rmsea(res$n, df, t$rmsea0, alt, a) }
    rv$power_rmsea <- res
    log_decision(rv, "Power", "RMSEA-based power", sprintf("%s, df = %d, RMSEA %s vs %s, alpha = %s: %s", RMSEA_TESTS[[res$test]]$label, df,
      num0(res$rmsea0, 2), num0(alt, 2), num0(a, 2), if (res$find == "n") sprintf("N = %s for power %s", res$n, num0(res$power, 2)) else sprintf("power %s at N = %d", num0(res$power, 2), res$n)))
  })
  output$rmsea_findings_ui <- renderUI({
    r <- rv$power_rmsea; req(r)
    finding_list(list(finding("ok",
      if (r$find == "n") { if (is.na(r$n)) "More than 1,000,000 people would be needed" else sprintf("N = %s for power %s", format(r$n, big.mark = ","), num0(r$power, 2)) }
      else sprintf("Power = %s at N = %s", num0(r$power, 2), format(r$n, big.mark = ",")),
      sprintf("%s, df = %d, H0 RMSEA = %s, H1 RMSEA = %s, \u03b1 = %s.", RMSEA_TESTS[[r$test]]$label, r$df, num0(r$rmsea0, 2), num0(r$rmsea1, 2), num0(r$alpha, 2)),
      refs = c("maccallum_power", "jak_power"),
      plain = "With fewer people, the fit statistics may not tell a good model from a poor one."),
      finding("info", "This is power for the test of the model's fit, not for any path",
        sprintf("%s Plan the sample for the paths or effects you will report on the Paths and effects tab as well; the two can need very different sizes.",
                if (r$test == "close") sprintf("For the test of not-close fit (power to show good fit when the true RMSEA is .01) the same model needs N = %s.",
                                              format(n_rmsea(r$df, .05, .01, r$alpha, if (r$find == "n") r$power else .80), big.mark = ","))
                else if (r$test == "not_close") sprintf("For the test of close fit (power to reject it when the true RMSEA is .08) the same model needs N = %s.",
                                                       format(n_rmsea(r$df, .05, .08, r$alpha, if (r$find == "n") r$power else .80), big.mark = ","))
                else ""),
        refs = "moshagen_bader"),
      # MacCallum, Browne & Sugawara (1996): the noncentral chi-square approximation is asymptotic, so a small
      # minimum N (their example: 23 for df = 2,000) is not meaningful; N must also exceed the number of variables.
      if (!is.na(r$n) && r$n < 200) finding("attention", sprintf("Treat N = %s with caution", format(r$n, big.mark = ",")),
        "This calculation rests on large-sample theory, which may not hold with few people; models with many degrees of freedom give small answers that are not meaningful in practice. N must also be larger than the number of observed variables, and precise parameter estimates usually need more.",
        "Check the sample size for the parameters you will report with the Monte Carlo method on the Paths and effects tab.",
        refs = "maccallum_power")))
  })
  output$rmsea_curve <- renderPlot({
    r <- rv$power_rmsea; req(r)
    top <- max(100, if (!is.na(r$n)) r$n * 2 else 1000)
    ns <- unique(round(seq(r$df + 2, top, length.out = 200)))
    pw <- vapply(ns, power_rmsea, 0, df = r$df, rmsea0 = r$rmsea0, rmsea1 = r$rmsea1, alpha = r$alpha)
    power_curve_plot(list(Model = data.frame(n = ns, power = pw)), target = if (r$find == "n") r$power else .80, mark = r$n)
  }, res = 100)

  # ── Paths and effects ──
  output$pop_source_ui <- renderUI({
    m <- fitted_models()
    choices <- c("The example below" = "example")
    if (length(m)) choices <- c(choices, stats::setNames(names(m), vapply(m, `[[`, "", "label")))
    selectInput(session$ns("pop_source"), "Start from", choices, "example")
  })
  observeEvent(input$pop_source, {
    src <- input$pop_source
    txt <- if (identical(src, "example")) POWER_EXAMPLE else {
      fit <- fitted_models()[[src]]$fit; req(fit)
      tryCatch(population_syntax(fit), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    }
    req(txt)
    updateTextAreaInput(session, "pop_syntax", value = paste(txt, collapse = "\n"))
  }, ignoreInit = TRUE)

  pop_params <- reactive({
    txt <- input$pop_syntax %||% ""
    tryCatch(population_params(strsplit(txt, "\n")[[1]]), error = function(e) NULL)
  })
  output$pop_params_ui <- renderUI({
    pp <- pop_params()
    if (is.null(pp)) return(p(class = "hint", "The population model could not be read; check the syntax."))
    testable <- pp[pp$op %in% c("~", ":=") | (pp$op == "~~" & pp$lhs != pp$rhs), ]
    if (!nrow(testable)) testable <- pp[pp$op == "=~", ]
    selectizeInput(session$ns("power_params"), "Parameters to test", choices = testable$id, multiple = TRUE,
                   selected = intersect(isolate(input$power_params), testable$id) %||% testable$id[testable$op %in% c("~", ":=")])
  })

  observeEvent(input$run_param_btn, {
    pop <- strsplit(input$pop_syntax %||% "", "\n")[[1]]
    ids <- input$power_params %||% character(0)
    if (!length(ids)) { showNotification("Choose at least one parameter to test.", type = "warning"); return() }
    a <- as.numeric(input$param_alpha %||% .05); target <- as.numeric(input$param_power %||% .80)
    if (identical(input$power_method, "montecarlo")) {
      ns <- sort(unique(as.integer(stats::na.omit(suppressWarnings(as.numeric(strsplit(input$mc_ns %||% "", "[,; ]+")[[1]]))))))
      reps <- as.integer(input$mc_reps %||% 500)
      if (!length(ns) || any(ns < 10)) { showNotification("Give sample sizes of 10 or more, separated by commas.", type = "warning"); return() }
      mc <- tryCatch(withProgress(message = "Simulating", detail = sprintf("%d data sets", length(ns) * reps), value = 0,
        power_monte_carlo(pop, ns, reps, a, progress = function(x) setProgress(x))),
        error = function(e) { showNotification(paste("The simulation could not run:", conditionMessage(e)), type = "error", duration = 20); NULL })
      req(mc)
      required <- mc_required_n(mc, ids, target)
      second <- if (!is.na(required)) tryCatch(withProgress(message = "Checking with a second seed", detail = sprintf("N = %s", required), value = 0,
        mc_second_seed(pop, required, ids, reps, a, target, progress = function(x) setProgress(x))), error = function(e) NULL)
      rv$power_params <- list(method = "montecarlo", pop = pop, ids = ids, mc = mc, alpha = a, target = target, ns = ns, reps = reps,
                              required = required, second = second)
      log_decision(rv, "Power", "Monte Carlo power", sprintf("%s; N = %s; %d replications each; alpha = %s", paste(ids, collapse = "; "),
        paste(ns, collapse = ", "), reps, num0(a, 2)))
    } else {
      bad <- ids[grepl(":=", ids, fixed = TRUE)]
      if (length(bad)) showNotification("Defined effects (such as indirect effects) need the Monte Carlo method; they are left out here.", type = "warning")
      ids <- setdiff(ids, bad); req(length(ids) > 0)
      n <- if (identical(input$param_find, "power")) as.integer(input$param_n) else NULL
      rows <- tryCatch(withProgress(message = "Calculating", value = .3,
        lapply(ids, function(id) power_parameter(pop, id, a, target, n))),
        error = function(e) { showNotification(paste("The power analysis could not run:", conditionMessage(e)), type = "error", duration = 20); NULL })
      req(rows)
      rv$power_params <- list(method = "analytic", pop = pop, ids = ids, rows = rows, alpha = a, target = target, n = n)
      log_decision(rv, "Power", "Analytic power", sprintf("%s; %s; alpha = %s", paste(ids, collapse = "; "),
        if (is.null(n)) sprintf("N for power %s", num0(target, 2)) else sprintf("power at N = %d", n), num0(a, 2)))
    }
  })

  output$param_findings_ui <- renderUI({
    r <- rv$power_params; req(r)
    if (r$method == "analytic") {
      need <- max(vapply(r$rows, function(x) as.numeric(x$n), 0), na.rm = TRUE)
      finding_list(list(finding("ok",
        if (is.null(r$n)) sprintf("N = %s to detect every chosen parameter with power %s", format(need, big.mark = ","), num0(r$target, 2))
        else sprintf("Power at N = %s: %s", format(r$n, big.mark = ","), paste(sprintf("%s %s", vapply(r$rows, `[[`, "", "param"), vapply(r$rows, function(x) num0(x$power, 2), "")), collapse = "; ")),
        sprintf("Likelihood-ratio test (1 df) of each parameter against 0, \u03b1 = %s. Assumes complete, continuous, normally distributed data and a large sample: below a few hundred people, or for ordinal items, missing or non-normal data, confirm with the Monte Carlo method. Power depends on every value in the population model, so rerun it with smaller effects and weaker loadings to see how sensitive the answer is.", num0(r$alpha, 2)),
        refs = c("satorra_saris", "moshagen_bader", "jak_power", "wang_rhemtulla"))))
    } else {
      conv <- min(r$mc$converged)
      finding_list(list(
        finding(if (is.na(r$required)) "attention" else "ok",
          if (is.na(r$required)) sprintf("None of the simulated sample sizes reaches power %s for every chosen parameter", num0(r$target, 2))
          else sprintf("N = %s is the smallest simulated sample size with power %s or more for every chosen parameter", format(r$required, big.mark = ","), num0(r$target, 2)),
          sprintf("%d replications per sample size, \u03b1 = %s, ML estimation of complete, normal data. Missing data raise the required N (by about half with 20%% missing on every indicator in one simulation study).", r$reps, num0(r$alpha, 2)),
          refs = c("muthen_mc", "wolf"),
          plain = if (is.na(r$required)) "Try larger sample sizes." else NULL),
        if (!is.null(r$second)) {
          x <- r$second$mc[r$second$mc$id %in% r$ids, ]
          pw <- paste(sprintf("%s %s", x$id, num0(x$power, 2)), collapse = "; ")
          if (isTRUE(r$second$holds)) finding("ok", sprintf("The result holds with a second seed at N = %s", format(r$second$n, big.mark = ",")),
            sprintf("Power: %s; bias and coverage within the criteria.", pw), refs = c("muthen_mc", "wolf"))
          else finding("attention", sprintf("With a second seed, N = %s falls short", format(r$second$n, big.mark = ",")),
            sprintf("Power: %s, or bias or coverage outside the criteria. The minimum N is unstable near this value.", pw),
            "Treat the required N as a range and plan for the next larger simulated size.", refs = c("muthen_mc", "wolf"))
        },
        if (conv < .95) finding("attention", sprintf("Only %.0f%% of the fits converged at the smallest sample size", 100 * conv),
          "Non-convergence is itself a reason for a larger sample."),
        { pr <- mc_problems(r$mc, r$ids)
          if (nrow(pr)) finding("attention", sprintf("Bias or coverage outside the usual criteria at N = %s", paste(sort(unique(pr$n)), collapse = ", ")),
            "Estimates within 5% of the population value, standard errors within 5% of the spread of the estimates, and 95% intervals covering the population value between 90% and 98% of the time; a sample where these fail is too small even if power is high.",
            refs = c("muthen_mc", "wolf"))
          else finding("ok", "Bias and coverage meet the usual criteria at every simulated size",
            "Estimates within 5%, standard errors within 5%, 95% interval coverage between .90 and .98.", refs = c("muthen_mc", "wolf")) }))
    }
  })
  output$param_table <- renderDT({
    r <- rv$power_params; req(r)
    tab <- if (r$method == "analytic") data.frame(Parameter = vapply(r$rows, `[[`, "", "param"),
        N = vapply(r$rows, function(x) format(x$n, big.mark = ","), ""), Power = vapply(r$rows, function(x) num0(x$power, 3), ""), check.names = FALSE)
      else {
        mc <- r$mc[r$mc$id %in% r$ids, ]
        data.frame(Parameter = mc$id, N = mc$n, `Population value` = num(mc$population, 3), `Mean estimate` = num(mc$mean_estimate, 3),
                   `Bias` = ifelse(is.na(mc$bias), "\u2014", sprintf("%.1f%%", 100 * mc$bias)),
                   `SE bias` = ifelse(is.na(mc$se_bias), "\u2014", sprintf("%.1f%%", 100 * mc$se_bias)),
                   Coverage = num0(mc$coverage, 2), Power = num0(mc$power, 3), Converged = sprintf("%.0f%%", 100 * mc$converged), check.names = FALSE)
      }
    datatable(tab, options = list(dom = "t", ordering = FALSE, pageLength = 200, columnDefs = list(list(className = "dt-right", targets = seq_len(ncol(tab) - 1)))), rownames = FALSE)
  })
  output$mc_curve <- renderPlot({
    r <- rv$power_params; req(r, r$method == "montecarlo", length(r$ns) > 1)
    mc <- r$mc[r$mc$id %in% r$ids, ]
    power_curve_plot(split(data.frame(n = mc$n, power = mc$power), mc$id), target = r$target, mark = r$required)
  }, res = 100)
  })
}

# Power against sample size, one line per series (a named list of data frames with n and power).
power_curve_plot <- function(series, target = .80, mark = NA) {
  colours <- rep(c("#33526B", "#A65A34", "#6F5F9E", "#5E8A6A", "#8A7A3D"), length.out = length(series))
  rng <- range(unlist(lapply(series, `[[`, "n")))
  graphics::par(mar = c(4, 4.2, 1, 1), family = "sans", cex.axis = .9)
  graphics::plot(NA, xlim = rng, ylim = c(0, 1), xlab = "Sample size (N)", ylab = "Power", bty = "l", las = 1, yaxt = "n")
  graphics::axis(2, at = seq(0, 1, .2), labels = c("0", ".2", ".4", ".6", ".8", "1"), las = 1)   # no leading zero (APA)
  graphics::abline(h = target, lty = 2, col = "#8A8F99")
  if (!is.na(mark)) graphics::abline(v = mark, lty = 3, col = "#8A8F99")
  for (i in seq_along(series)) graphics::lines(series[[i]]$n, series[[i]]$power, col = colours[i], lwd = 2, type = if (nrow(series[[i]]) < 20) "b" else "l", pch = 19)
  if (length(series) > 1) graphics::legend("bottomright", legend = names(series), col = colours, lwd = 2, bty = "n", cex = .85)
}
