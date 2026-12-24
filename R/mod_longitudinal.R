#' @include helpers_longitudinal.R
NULL

longitudinalUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("LONGITUDINAL", "Longitudinal models",
      "Panel data: RI-CLPM against the CLPM, latent growth curves and the panel GVAR. Intensive longitudinal data: DSEM (multilevel VAR with latent centring)."),
    tabsetPanel(id = ns("lon_tabs"), type = "pills",

      tabPanel("1. Your data", value = "lon_setup",
        div(class = "sem-rail-layout",
          div(class = "sem-rail-main",
            div(class = "sem-card",
              h2("Data structure"),
              uiOutput(ns("shape_detected_ui")),
              uiOutput(ns("shape_choice_ui"))),
            conditionalPanel(sprintf("input['%s'] == 'panel'", ns("lon_shape")),
              div(class = "sem-card",
                h2("Repeated measures"),
                p(class = "hint", "One variable per measure and wave (e.g. composite scores); waves in order."),
                uiOutput(ns("series_ui")))),
            conditionalPanel(sprintf("input['%s'] == 'diary'", ns("lon_shape")),
              div(class = "sem-card",
                h2("Cluster, time and outcome variables"),
                uiOutput(ns("diary_columns_ui")))),
            uiOutput(ns("lon_readiness_ui"))),
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Confirm"),
              p(class = "hint", "Shows the models for this data structure."),
              actionButton(ns("confirm_lon_btn"), "Use these settings", class = "btn-primary btn-block")),
            guide("Panel and intensive longitudinal designs",
              p("With few waves the RI-CLPM separates stable between-person differences (random intercepts) from within-person carry-over and spill-over ",
                cite("hamaker_riclpm", end = "."), " ", cite_narrative("usami"), " place the CLPM, RI-CLPM and related models in one framework."),
              p("With many occasions per person, DSEM estimates person-specific means and dynamics in a multilevel time-series model ",
                cite("asparouhov_dsem", end = ";"), " ", cite_narrative("asparouhov_ild"), " compare models for intensive longitudinal data."),
              p(class = "sem-plain", "Panel data has a few waves per person; diary data has many. The models differ because of that."))))
      ),

      tabPanel("Panel: cross-lagged", value = "lon_panel",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("RI-CLPM"),
              uiOutput(ns("panel_series_summary_ui")),
              checkboxInput(ns("panel_stationary"), "Time-invariant lagged effects", TRUE),
              selectInput(ns("panel_estimator"), "Estimator", c("MLR" = "MLR", "ML" = "ML"), "MLR"),
              selectInput(ns("panel_missing"), "Missing data", c("FIML" = "fiml", "Listwise" = "listwise"), "fiml"),
              actionButton(ns("fit_panel_btn"), "Estimate RI-CLPM and CLPM", class = "btn-primary btn-block"),
              p(class = "hint", "Mulder & Hamaker (2021) specification; the CLPM is fitted for comparison.")),
            guide("RI-CLPM specification",
              p("Each measure is decomposed into a random intercept (stable between-person part) and within-person deviations; lagged effects are estimated among the deviations ",
                cite("hamaker_riclpm", end = "."), " The specification follows ", cite_narrative("mulder_hamaker"),
                ", whose extensions cover multiple indicators, multiple groups and time-invariant predictors."),
              p("Nested models are compared with the scaled \u0394\u03c7\u00b2 ", cite("satorra_bentler", end = ";"),
                " because random-intercept variances lie on the boundary under the CLPM, the test is conservative."),
              p(class = "sem-plain", "The random intercept holds each person's usual level, so the arrows describe what happens when someone is higher than they usually are."))),
          div(class = "sem-rail-main",
            unless_flag("has_panel", empty_state("Not estimated", "Within-person lagged effects, random-intercept variances and the comparison with the CLPM appear here.")),
            when_flag("has_panel",
              div(class = "sem-card",
                h2("Summary"),
                uiOutput(ns("panel_findings_ui")),
                uiOutput(ns("panel_apa_ui"))),
              div(class = "sem-card",
                h2("Lagged effects"),
                uiOutput(ns("panel_diagram_ui")),
                DTOutput(ns("panel_effects_table")),
                p(class = "hint sem-plain", "Autoregressive: a measure predicting itself at the next wave. Cross-lagged: one measure predicting another.")),
              tags$details(class = "sem-card", tags$summary("lavaan syntax"), verbatimTextOutput(ns("panel_syntax"))),
              div(class = "sem-card",
                h2("Model fit"),
                uiOutput(ns("panel_fit_ui"))),
              div(class = "sem-next-row",
                downloadButton(ns("download_panel"), "Download panel results", class = "btn-outline-secondary"))))
        )
      ),

      tabPanel("Panel: growth curves", value = "lon_growth",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Latent growth curve"),
              uiOutput(ns("growth_measures_ui")),
              described_radio(ns("growth_shape"), "Shape of change", lapply(GROWTH_SHAPES, function(g) list(g$label, g$text)), "linear"),
              uiOutput(ns("growth_times_ui")),
              uiOutput(ns("growth_covariates_ui")),
              selectInput(ns("growth_estimator"), "Estimator", c("MLR" = "MLR", "ML" = "ML"), "MLR"),
              selectInput(ns("growth_missing"), "Missing data", c("FIML" = "fiml", "Listwise" = "listwise"), "fiml"),
              actionButton(ns("fit_growth_btn"), "Estimate growth curve", class = "btn-primary btn-block")),
            guide("Latent growth curves",
              p("Each person's repeated scores are described by a starting level (intercept) and a rate of change (slope); the model estimates the average trajectory and how much people differ around it ",
                cite("curran_growth", end = "."), " With two measures, their intercepts and slopes correlate: whether change in one goes with change in the other."),
              p("Growth curves describe change; the RI-CLPM asks what follows what. They answer different questions about the same data."),
              p(class = "sem-plain", "A line per person through their scores: where they start, and how fast they change."))),
          div(class = "sem-rail-main",
            unless_flag("has_growth", empty_state("Not estimated", "The average trajectory, how much people differ around it, and the trajectories themselves appear here.")),
            when_flag("has_growth",
              div(class = "sem-card", h2("Summary"), uiOutput(ns("growth_findings_ui")), uiOutput(ns("growth_apa_ui"))),
              div(class = "sem-card", h2("Trajectories"), plotOutput(ns("growth_plot"), height = "300px"),
                p(class = "hint", "Grey: a sample of people's observed scores. Blue: the model's average trajectory.")),
              div(class = "sem-card", h2("Growth factors"), DTOutput(ns("growth_table"))),
              tags$details(class = "sem-card", tags$summary("Shapes compared"), tableOutput(ns("growth_shape_table"))),
              tags$details(class = "sem-card", tags$summary("lavaan syntax"), verbatimTextOutput(ns("growth_syntax")))))
        )
      ),

      tabPanel("Panel: networks", value = "lon_network",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Panel GVAR"),
              p(class = "hint", "psychonetrics panelgvar (FIML): temporal (PDC), contemporaneous and between-person partial correlation networks."),
              checkboxInput(ns("net_prune"), "Prune edges at \u03b1 = .01", FALSE),
              actionButton(ns("fit_network_btn"), "Estimate panel GVAR", class = "btn-primary btn-block")),
            guide("Panel GVAR",
              p("The panel graphical VAR estimates a temporal network (lagged partial directed correlations), a contemporaneous network and a between-person network, with random intercepts and fixed network parameters ",
                cite("epskamp_panel", end = "."), " It is the network counterpart of the RI-CLPM decomposition."),
              p(class = "sem-plain", "The same data drawn as networks: what follows what, what goes together at the same wave, and how people differ."))),
          div(class = "sem-rail-main",
            uiOutput(ns("network_missing_ui")),
            unless_flag("has_panel_net", empty_state("Not estimated", "Requires at least three waves and two measures.", motif = FALSE)),
            when_flag("has_panel_net",
              div(class = "sem-card",
                h2("Temporal, contemporaneous and between-person networks"),
                plotOutput(ns("network_plot"), height = "360px"),
                uiOutput(ns("network_findings_ui")))))
        )
      ),

      tabPanel("Diary: DSEM", value = "lon_dsem",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("DSEM: multilevel VAR(1)"),
              uiOutput(ns("dsem_vars_summary_ui")),
              described_radio(ns("dsem_preset"), "Random effects",
                lapply(DSEM_PRESETS, function(p) list(p$label, p$text)), "means"),
              tags$details(class = "sem-inline-details sem-dsem-structure",
                tags$summary("Parameter by parameter"),
                uiOutput(ns("dsem_structure_ui"))),
              radioButtons(ns("dsem_run"), "MCMC",
                choices = c("2 chains \u00d7 1,000 (exploratory)" = "quick", "4 chains \u00d7 4,000 (final)" = "report", "Custom" = "custom"), selected = "quick"),
              conditionalPanel(sprintf("input['%s'] == 'custom'", ns("dsem_run")),
                div(class = "sem-inline-form",
                  numericInput(ns("dsem_chains"), "Chains", 4, min = 2, max = 8, width = "90px"),
                  numericInput(ns("dsem_iter"), "Iterations per chain", 4000, min = 200, step = 500, width = "150px"))),
              tags$details(class = "sem-inline-details",
                tags$summary("Person-level variables and floor effects"),
                uiOutput(ns("dsem_person_ui"))),
              p(class = "hint", "Half of each chain is warm-up. Priors: mlts defaults, except that a grand mean far from 0 gets a prior centred on the data."),
              actionButton(ns("run_dsem_btn"), "Run DSEM", class = "btn-primary btn-block")),
            guide("DSEM estimation and diagnostics",
              p("Person means are latent, so the within-person lagged effects are free of the bias that observed person-mean centring introduces in short series ",
                cite("asparouhov_dsem", "hamaker_grasman", end = ";"), " the same logic underlies the latent covariate model ", cite("ludtke_2008", end = "."),
                " On disaggregating within- and between-person effects see ", cite_narrative("wang_maxwell"), "."),
              p("Estimation is by MCMC. Report results only when rank-normalised R\u0302 < 1.01 and bulk and tail ESS are adequate ",
                cite("vehtari_rhat", "gelman_rubin", end = "."), " Cross-lagged effects differ in scale; compare them standardised ",
                cite("schuurman", end = "."), " The run happens in the background."),
              p(class = "sem-plain", "DSEM estimates each person's usual level and dynamics together by drawing many plausible values."))),
          div(class = "sem-rail-main",
            uiOutput(ns("dsem_missing_ui")),
            uiOutput(ns("dsem_progress_ui")),
            when_flag("dsem_waiting", empty_state("Not estimated",
              "Random intercepts only: about a minute on the example diary. Random lagged effects: 20 minutes or more.")),
            when_flag("has_dsem",
              div(class = "sem-card",
                h2("Summary"),
                uiOutput(ns("dsem_findings_ui")),
                uiOutput(ns("dsem_apa_ui"))),
              div(class = "sem-card",
                h2("Posterior summary"),
                DTOutput(ns("dsem_table")),
                p(class = "hint", "Posterior mean, SD, 95% equal-tailed credible interval, R\u0302 and bulk/tail ESS. Hover a symbol for its definition; the mlts name is below it."),
                tags$details(class = "sem-inline-details", tags$summary("Random-effect correlations"), DTOutput(ns("dsem_cor_table")))),
              uiOutput(ns("dsem_ppc_ui")),
              div(class = "sem-card",
                h2("Trace plots"),
                uiOutput(ns("dsem_trace_choice_ui")),
                plotOutput(ns("dsem_trace_plot"), height = "280px"),
                p(class = "hint", "Post-warm-up draws, one line per chain. Chains that overlap in the same band have mixed; a chain at its own level or a slow drift calls for more iterations, whatever R\u0302 says.")),
              div(class = "sem-card",
                h2("Model and parameters"),
                uiOutput(ns("dsem_key_ui")),
                tags$details(class = "sem-inline-details", tags$summary("mlts call"), verbatimTextOutput(ns("dsem_code")))),
              div(class = "sem-next-row",
                downloadButton(ns("download_dsem"), "Download DSEM results", class = "btn-outline-secondary"))))
        )
      )
    ),
    div(class = "sem-footer-bar",
      go_button("tab_data", "Back to Data", "btn-link"),
      go_button("tab_export", "Next: Report", "btn-outline-secondary"))
  )
}

# Lagged effects as columns of waves: carry-over along each row, spill-over across.
panel_diagram <- function(effects, series, waves) {
  if (is.null(effects)) return(NULL)
  k <- names(series)
  w <- 150 * waves; h <- 110 * length(k)
  x <- function(t) 70 + (t - 1) * 150; y <- function(v) 50 + (match(v, k) - 1) * 110
  edge <- function(from, to, t, row) {
    clear <- !is.na(row$p) && row$p < .05
    x1 <- x(t) + 48; y1 <- y(from); x2 <- x(t + 1) - 48; y2 <- y(to)
    colour <- if (row$Beta >= 0) "#33526B" else "#A65A34"
    sprintf('<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="%s" stroke-width="%.1f" %s marker-end="url(#arrow)"/><text x="%d" y="%d" class="lbl">%.2f</text>',
            x1, y1, x2, y2, colour, if (clear) 2.2 else 1.2, if (clear) "" else 'stroke-dasharray="4 4"',
            # A third of the way from the source: the two cross-lags meet in the middle.
            round(x1 + (x2 - x1) * if (from == to) .5 else .3), round(y1 + (y2 - y1) * if (from == to) .5 else .3) - 6, row$Beta)
  }
  parts <- character(0)
  for (t in seq_len(waves - 1)) for (i in seq_len(nrow(effects))) parts <- c(parts, edge(effects$From[i], effects$To[i], t, effects[i, ]))
  for (t in seq_len(waves)) for (v in k) parts <- c(parts, sprintf(
    '<ellipse cx="%d" cy="%d" rx="46" ry="22" class="node"/><text x="%d" y="%d" class="name">%s</text><text x="%d" y="%d" class="wave">wave %d</text>',
    x(t), y(v), x(t), y(v) + 4, htmltools::htmlEscape(v), x(t), y(v) + 38, t))
  HTML(sprintf(paste0('<svg class="sem-panel-diagram" viewBox="0 0 %d %d" role="img" aria-label="Lagged effects between waves">',
    '<defs><marker id="arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse">',
    '<path d="M0,0 L10,5 L0,10 z" fill="#5B6472"/></marker></defs>%s</svg>'), w, h, paste(parts, collapse = "")))
}
