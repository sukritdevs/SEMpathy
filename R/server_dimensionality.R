#' @include app_init.R
NULL

server_dimensionality <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  # ── Tab 3⑤: Dimensionality / model comparison ─────────────────────────────

  output$dim_subfactor_select_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput(session$ns("dim_subfactors"), "Scales to compare (two or more)",
                       choices = names(rv$latent_vars), inline = TRUE)
  })

  observeEvent(input$run_dim_compare_btn, {
    req(rv$df, rv$latent_vars, input$dim_subfactors)
    sel <- input$dim_subfactors
    if (length(sel) < 2) {
      showNotification("Select at least 2 sub-factors to compare.", type = "warning"); return()
    }

    gen_name <- trimws(input$dim_general_name %||% "General"); if (!nzchar(gen_name)) gen_name <- "General"
    hi_name  <- trimws(input$dim_higher_name  %||% "Higher");  if (!nzchar(hi_name))  hi_name  <- "Higher"
    gen_name <- lavaan_safe_name(gen_name)
    hi_name  <- lavaan_safe_name(hi_name)
    if (gen_name %in% sel || hi_name %in% sel || gen_name == hi_name) {
      showNotification(
        "General/second-order factor names must differ from the selected sub-factors and from each other.",
        type = "warning")
      return()
    }

    subfactor_items <- rv$latent_vars[sel]

    dup_items <- check_dimensionality_item_overlap(subfactor_items)
    if (length(dup_items) > 0) {
      showNotification(
        paste0("These items appear in more than one selected factor, which violates the bifactor/second-order ",
               "'independent cluster basis' assumption: ", paste(dup_items, collapse = ", "),
               ". Choose sub-factors with non-overlapping items."),
        type = "error", duration = 25)
      return()
    }

    small_factors <- names(subfactor_items)[sapply(subfactor_items, length) < 3]
    if (length(small_factors) > 0) {
      showNotification(
        sprintf("Note: %s have fewer than 3 items each — bifactor/second-order estimates can be unstable with so few indicators per specific factor (Wolf, Harrington, Clark, & Miller, 2013).",
                paste(small_factors, collapse = ", ")),
        type = "warning", duration = 20)
    }

    models <- build_dimensionality_models(subfactor_items, gen_name, hi_name)

    fits <- list(); errs <- list()
    withProgress(message = "Fitting 4 competing structures...", value = 0.05, {
      for (i in seq_along(models)) {
        nm <- names(models)[i]
        setProgress(i / length(models) * 0.9, detail = nm)
        res <- fit_cfa(models[[nm]], rv$df, rv$ordinal_cols, rv$estimator %||% "WLSMV",
                       rv$missing_choice %||% "pairwise", orthogonal = FALSE)
        if (inherits(res, "lavaan")) fits[[nm]] <- res else errs[[nm]] <- res$error
      }
      setProgress(1)
    })

    if (length(errs) > 0) {
      for (nm in names(errs))
        showNotification(sprintf("%s model failed: %s", nm, errs[[nm]]), type = "warning", duration = 20)
    }
    if (length(fits) == 0) {
      showNotification("All 4 models failed to fit — see warnings above.", type = "error"); return()
    }

    stuck <- names(fits)[!vapply(fits, lavaan::lavInspect, logical(1), "converged")]
    if (length(stuck))
      showNotification(paste("Did not converge (no fit indices or tests involving these):",
                             paste(stuck, collapse = ", ")), type = "warning", duration = 20)

    fit_table <- get_dimensionality_fit_table(fits)
    lrt_table <- run_dimensionality_lrt(fits)

    ecv_result <- NULL; puc <- NA_real_; omega_tbl <- NULL; omega_h <- NA_real_
    if (!is.null(fits[["Bifactor"]])) {
      ecv_result <- compute_ecv(fits[["Bifactor"]], gen_name, subfactor_items)
      puc        <- compute_puc(subfactor_items)
      omega_tbl  <- if ("Bifactor" %in% stuck) list(error = "the bifactor model did not converge.")
                    else get_model_implied_reliability(fits[["Bifactor"]])
      if (is.data.frame(omega_tbl) && "ω_h (hierarchical)" %in% names(omega_tbl)) {
        gen_row <- omega_tbl[omega_tbl$Factor == gen_name, ]
        if (nrow(gen_row) == 1) omega_h <- gen_row[["ω_h (hierarchical)"]]
      }
    }

    verdict <- interpret_dimensionality(
      fit_table, lrt_table,
      if (!is.null(ecv_result) && is.null(ecv_result$error)) ecv_result$overall else NA_real_,
      puc, omega_h
    )

    rv$dim_compare <- list(
      models = models, fits = fits, errors = errs,
      fit_table = fit_table, lrt_table = lrt_table,
      ecv_result = ecv_result, puc = puc, omega_tbl = omega_tbl, omega_h = omega_h,
      verdict = verdict, general_name = gen_name, higher_name = hi_name,
      subfactor_items = subfactor_items
    )
    updateSelectInput(session, "dim_diagram_choice", choices = names(fits))
    log_decision(rv, "CFA", "Alternative structures compared", sprintf("%s: %s", paste(sel, collapse = ", "), gsub("_", " ", verdict$verdict)))
  })

  output$dim_fit_table <- renderDT({
    req(rv$dim_compare)
    dt <- datatable(rv$dim_compare$fit_table, options = list(dom = "t", pageLength = 10), rownames = FALSE)
    formatStyle(dt, "Status",
      backgroundColor = styleEqual(c("GOOD", "ACCEPTABLE", "POOR"), c("#e8f5e9", "#fff3e0", "#ffebee")))
  })

  output$dim_lrt_table <- renderDT({
    req(rv$dim_compare, !is.null(rv$dim_compare$lrt_table), nrow(rv$dim_compare$lrt_table) > 0)
    datatable(rv$dim_compare$lrt_table, options = list(dom = "t", pageLength = 10, scrollX = TRUE),
              rownames = FALSE)
  })

  output$dim_ecv_table <- renderDT({
    req(rv$dim_compare, !is.null(rv$dim_compare$ecv_result))
    ecv <- rv$dim_compare$ecv_result
    if (!is.null(ecv$error))
      return(datatable(data.frame(Note = ecv$error), options = list(dom = "t"), rownames = FALSE))
    overall_row <- data.frame(Factor = "OVERALL", ECV = ecv$overall,
                              General_Var = NA, Specific_Var = NA, stringsAsFactors = FALSE)
    datatable(rbind(overall_row, ecv$by_subscale), options = list(dom = "t", pageLength = 10),
              rownames = FALSE)
  })

  output$dim_omega_ui <- renderUI({
    req(rv$dim_compare)
    if (is.null(rv$dim_compare$puc) || is.na(rv$dim_compare$puc))
      return(p(class = "hint", "The bifactor model did not fit, so ECV, PUC and omega could not be computed."))
    omega_h <- rv$dim_compare$omega_h %||% NA_real_
    tagList(
      br(),
      p(tags$b("PUC = "), sprintf("%.3f", rv$dim_compare$puc),
        tags$b("  |  ωH (general factor) = "),
        if (is.na(omega_h)) "could not be computed (see the reliability table)" else sprintf("%.3f", omega_h)),
      h6("Model-implied reliability for the bifactor solution:"),
      # session$ns(): this output id is generated server-side, inside a module.
      DTOutput(session$ns("dim_omega_full_table"))
    )
  })

  output$dim_omega_full_table <- renderDT({
    req(rv$dim_compare, rv$dim_compare$omega_tbl)
    tbl <- rv$dim_compare$omega_tbl
    if (!is.data.frame(tbl))
      return(datatable(data.frame(Note = paste("Reliability could not be computed:", tbl$error)),
                       options = list(dom = "t"), rownames = FALSE))
    note <- attr(tbl, "note")
    datatable(tbl, options = list(dom = "t", pageLength = 10, scrollX = TRUE), rownames = FALSE,
              caption = if (!is.null(note)) tags$caption(style = "caption-side: bottom;", note))
  })

  output$dim_interpretation_ui <- renderUI({
    req(rv$dim_compare)
    v       <- rv$dim_compare$verdict
    ecv     <- rv$dim_compare$ecv_result$overall %||% NA_real_   # absent if the bifactor failed
    puc     <- rv$dim_compare$puc %||% NA_real_
    omega_h <- rv$dim_compare$omega_h %||% NA_real_
    n_sub   <- length(rv$dim_compare$subfactor_items)

    headline <- switch(v$verdict,
      unidimensional             = "Recommendation: Unidimensional model",
      essentially_unidimensional = "Recommendation: Essentially unidimensional (bifactor-informed)",
      multidimensional           = "Recommendation: Multidimensional structure",
      "Recommendation: inconclusive — inspect the fit table directly"
    )
    headline_col <- switch(v$verdict,
      unidimensional = "#2e7d32", essentially_unidimensional = "#1565c0",
      multidimensional = "#e65100", "#757575")

    cite <- function(href, text) tags$a(href = href, target = "_blank", style = "color:inherit;", text)

    body <- switch(v$verdict,
      unidimensional = tagList(
        p("The correlated/second-order/bifactor structures did not fit meaningfully better than a single ",
          "general factor",
          if (!is.na(v$dcfi_multi)) sprintf(" (ΔCFI = %.3f vs. the correlated model; ", v$dcfi_multi) else " (",
          "chi-square difference test non-significant and/or below the ΔCFI > .01 threshold, ",
          cite("https://doi.org/10.1207/S15328007SEM0902_5", "Cheung & Rensvold, 2002"), "). ",
          "The more parsimonious unidimensional model is preferred ",
          cite("https://doi.org/10.1177/0049124104268644", "(Burnham & Anderson, 2004)"), "."),
        p(tags$b("Caveat: "), "A non-significant improvement can also reflect low statistical power (small sample, ",
          "few items per sub-factor). If the correlated model's inter-factor correlations are well below 1, the ",
          "sub-dimensions may still be theoretically worth retaining even without a statistically better fit.")
      ),
      essentially_unidimensional = tagList(
        p("Although a multidimensional or bifactor structure fits significantly better statistically, the general ",
          sprintf("factor explains most of the common variance (ECV = %s, PUC = %s%s). ",
                  if (is.na(ecv)) "—" else sprintf("%.2f", ecv),
                  if (is.na(puc)) "—" else sprintf("%.2f", puc),
                  if (!is.na(omega_h)) sprintf(", ωH = %.2f", omega_h) else ""),
          "This pattern is consistent with ", tags$b("essential unidimensionality"), ": a single total score is ",
          "likely still defensible for most purposes, per the ECV ≥ .70 / PUC ≥ .70 heuristic ",
          cite("https://doi.org/10.1037/met0000045", "(Rodriguez, Reise, & Haviland, 2016)"), " and the scoring ",
          "guidance in ", cite("https://doi.org/10.1080/00223891.2012.725437", "Reise, Bonifay, & Haviland (2013)"),
          "."),
        p(tags$b("Caveat: "), "Subscale (group-factor) scores may still carry incremental, reliable information ",
          "beyond the general factor — check ωHS (hierarchical omega subscale), shown in the ω_h column of each ",
          "Subscale row in the reliability table above; values noticeably above 0 suggest that subscale is not ",
          "fully redundant with the total score. For ordinal items, ω is on the latent-response scale.")
      ),
      multidimensional = tagList(
        p("The multidimensional/bifactor structure fits meaningfully better than a single factor (significant χ² ",
          "difference test and/or ΔCFI > .01, ",
          cite("https://doi.org/10.1207/S15328007SEM0902_5", "Cheung & Rensvold, 2002"), "), and the general ",
          sprintf("factor explains only a modest share of common variance (ECV = %s, PUC = %s). ",
                  if (is.na(ecv)) "—" else sprintf("%.2f", ecv),
                  if (is.na(puc)) "—" else sprintf("%.2f", puc)),
          "Scoring and reporting subscales separately (rather than a single total score) is likely more defensible ",
          cite("https://doi.org/10.1080/00223891.2012.725437", "(Reise, Bonifay, & Haviland, 2013)"), "."),
        p(tags$b("Caveat: "), "Bifactor models are statistically less restrictive than correlated-factor models and ",
          "will almost always show equal or better fit for that reason alone — superior bifactor fit alone is not ",
          "proof of a genuine general factor. Weigh AIC/BIC (which penalize complexity) and substantive theory too ",
          cite("https://doi.org/10.1177/2167702616657069", "(Bonifay, Lane, & Reise, 2017)"),
          ". Bifactor solutions can also produce an apparently strong general factor as a statistical artifact when ",
          "the ", tags$i("independent cluster basis"), " (each item loading on exactly one group factor) doesn't ",
          "hold in reality — see ", cite("https://doi.org/10.1037/met0000083", "Eid, Geiser, Koch, & Heene (2017)"),
          ".")
      ),
      p("Not enough information to reach a clear recommendation — inspect the fit table above directly.")
    )

    general_caveats <- div(class = "alert alert-warning", style = "font-size:0.85em;",
      tags$b("General caveats for this comparison:"),
      tags$ul(
        tags$li("AIC/BIC are only meaningful under ML/MLR estimation; with WLSMV they are unavailable."),
        tags$li("Models with more free parameters fit better whether or not they are right: a bifactor model in particular fits almost any data well, because its general and group factors can absorb noise ",
                cite("https://doi.org/10.1207/s15327906mbr4103_1", "(Preacher, 2006)"), ". Prefer the simpler model when fit is similar, and use BIC, which penalises the extra parameters."),
        tags$li("Bifactor and second-order models with fewer than 3 items per group factor, or small samples, are ",
                "prone to non-convergence, negative variances (Heywood cases), or unstable estimates ",
                cite("https://doi.org/10.1177/0013164413495237", "(Wolf, Harrington, Clark, & Miller, 2013)"),
                " — check the Status column above."),
        tags$li("The second-order model is a proportionality-constrained bifactor model ",
                cite("https://doi.org/10.1007/BF02294531", "(Yung, Thissen, & McLeod, 1999)"), " ",
                cite("https://doi.org/10.1207/s15327906mbr4102_5", "(Chen, West, & Sousa, 2006)"),
                ", so the two are nested and compared with a χ² difference test. A significant result means ",
                "the proportionality constraints do not hold."),
        tags$li("The Bifactor-vs-Correlated comparison is ", tags$b("not"), " strictly nested (bifactor forces ",
                "group factors orthogonal, while the correlated model lets them covary freely) — no χ² test is ",
                "shown for that pair; compare via AIC/BIC/CFI/RMSEA instead."),
        if (n_sub == 3)
          tags$li("With three sub-factors, the second-order and correlated-factor models are ",
                  tags$b("equivalent"), " (0 df difference): the data cannot choose between them."),
        if (n_sub == 2)
          tags$li("With two sub-factors, the second-order factor is ", tags$b("not identified"),
                  ": do not interpret the df or fit of the Second-order row, and no difference test is ",
                  "reported for it.")
      )
    )

    tagList(
      div(style = sprintf("border-left:4px solid %s; padding:6px 12px; background:#fafafa;", headline_col),
          tags$b(headline)),
      br(), body, general_caveats
    )
  })

  observe({
    settings <- diagram_settings_from_input(input, "dim")
    isolate(rv$diagram_settings <- utils::modifyList(rv$diagram_settings %||% list(), list(dim = settings)))
  })

  # The comparison may have been made before this output existed (reopened project).
  observeEvent(rv$dim_compare, {
    updateSelectInput(session, "dim_diagram_choice", choices = names(rv$dim_compare$fits))
  })

  output$dim_diagram_plot <- renderPlot({
    req(rv$dim_compare, input$dim_diagram_choice)
    f <- rv$dim_compare$fits[[input$dim_diagram_choice]]
    req(f)
    tryCatch(draw_sem_diagram(f, diagram_settings_from_input(input, "dim"),
                             rv$variable_labels), error = function(e) {
      plot.new(); text(0.5, 0.5, paste("Diagram error:", e$message), cex = 0.9)
    })
  }, height = 600, res = 100)

  output$download_dim_results <- downloadHandler(
    filename = function() paste0("dimensionality_comparison_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = function(file) {
      req(rv$dim_compare)
      tryCatch({
        out_dir <- generate_dimensionality_output_dir(
          rv$dim_compare,
          diagram_settings_from_input(input, "dim"),
          rv$variable_labels
        )
        robust_zip(file, out_dir)
      }, error = function(e) {
        showNotification(paste("Export error:", e$message), type = "error", duration = 20)
        stop(e)
      })
    }
  )

  })
}
