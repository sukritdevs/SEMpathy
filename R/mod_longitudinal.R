#' @include helpers_longitudinal.R
NULL

longitudinalUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("CHANGE OVER TIME", "Does a change in one thing lead to a change in another?",
      "With repeated measurements you can ask what happens within a person over time, not only how people differ. The right model depends on how often you measured."),
    tabsetPanel(id = ns("lon_tabs"), type = "pills",

      tabPanel("1. Your data", value = "lon_setup",
        div(class = "sem-rail-layout",
          div(class = "sem-rail-main",
            div(class = "sem-card",
              h2("How often did you measure?"),
              uiOutput(ns("shape_detected_ui")),
              uiOutput(ns("shape_choice_ui"))),
            conditionalPanel(sprintf("input['%s'] == 'panel'", ns("lon_shape")),
              div(class = "sem-card",
                h2("Which measures were repeated?"),
                p(class = "hint", "Each line is one measure with its waves in order. Use scale scores (for example the mean of a questionnaire) rather than single items."),
                uiOutput(ns("series_ui")))),
            conditionalPanel(sprintf("input['%s'] == 'diary'", ns("lon_shape")),
              div(class = "sem-card",
                h2("Who, when and what"),
                uiOutput(ns("diary_columns_ui")))),
            uiOutput(ns("lon_readiness_ui"))),
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Confirm"),
              p(class = "hint", "SEMpathy then shows the models that suit this kind of data."),
              actionButton(ns("confirm_lon_btn"), "Use these settings", class = "btn-primary btn-block")),
            guide("Why does the shape matter?",
              p(tags$b("Panel data"), " has too few waves per person to estimate each person's own dynamics, but enough people to separate stable differences from change. That is the random-intercept cross-lagged panel model (RI-CLPM)."),
              p(tags$b("Diary data"), " has enough measurements per person to model each person's ups and downs: how long a mood lingers, and what follows what. That is dynamic SEM (DSEM)."),
              refs = c("hamaker_riclpm", "asparouhov_dsem"))))
      ),

      tabPanel("Panel: cross-lagged", value = "lon_panel",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Within people, or between them?"),
              uiOutput(ns("panel_series_summary_ui")),
              checkboxInput(ns("panel_stationary"), "The same effects at every wave", TRUE),
              actionButton(ns("fit_panel_btn"), "Fit the panel models", class = "btn-primary btn-block"),
              p(class = "hint", "Fits the RI-CLPM and the classic CLPM side by side, so you can see what separating stable differences changes.")),
            guide("What is the random intercept?",
              p("Some people are stressed most of the time. The random intercept holds that stable level, so the lagged paths describe what happens when a person is more stressed than ", tags$i("they"), " usually are."),
              p("The classic CLPM has no such part, so a stable link between people can look like one thing causing another."),
              refs = c("hamaker_riclpm", "mulder_hamaker"))),
          div(class = "sem-rail-main",
            unless_flag("has_panel", empty_state("Separate stable differences from change",
              "Fit the models. You will see the lagged effects within people, how much of each measure is stable, and where the classic model would have misled you.")),
            when_flag("has_panel",
              div(class = "sem-card",
                h2("What the panel says"),
                uiOutput(ns("panel_findings_ui"))),
              div(class = "sem-card",
                h2("Lagged effects"),
                uiOutput(ns("panel_diagram_ui")),
                DTOutput(ns("panel_effects_table")),
                p(class = "hint", "Beta is standardised. Carry-over is a measure predicting itself at the next wave; spill-over is one measure predicting another.")),
              div(class = "sem-card",
                h2("Does the model fit?"),
                uiOutput(ns("panel_fit_ui"))),
              div(class = "sem-next-row",
                downloadButton(ns("download_panel"), "Download panel results", class = "btn-outline-secondary"))))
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
              h2("How do moments follow each other?"),
              uiOutput(ns("dsem_vars_summary_ui")),
              described_radio(ns("dsem_preset"), "What may differ between people",
                lapply(DSEM_PRESETS, function(p) list(p$label, p$text)), "means"),
              radioButtons(ns("dsem_run"), "How long to run",
                choices = c("Quick look" = "quick", "For your report (about four times longer)" = "report"), selected = "quick"),
              actionButton(ns("run_dsem_btn"), "Run DSEM", class = "btn-primary btn-block")),
            guide("Why is this Bayesian, and slow?",
              p("DSEM estimates every person's usual level and dynamics at the same time, which is done by drawing many plausible values (MCMC). It runs in the background, so you can keep working."),
              p("Before you report anything, the sampler must have converged. SEMpathy checks this for you."),
              refs = "asparouhov_dsem")),
          div(class = "sem-rail-main",
            uiOutput(ns("dsem_missing_ui")),
            uiOutput(ns("dsem_progress_ui")),
            when_flag("dsem_waiting", empty_state("Model the ups and downs",
              "Choose what may differ between people and press Run. With usual levels only, a quick look on the practice diary takes about a minute; letting carry-over differ takes several.")),
            when_flag("has_dsem",
              div(class = "sem-card",
                h2("What the diary says"),
                uiOutput(ns("dsem_findings_ui"))),
              div(class = "sem-card",
                h2("All estimates"),
                DTOutput(ns("dsem_table")),
                p(class = "hint", "Posterior means with 95% credible intervals. Rhat near 1 and a large ESS mean the estimate is stable.")),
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
