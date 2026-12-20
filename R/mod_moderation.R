#' @include app_init.R
NULL

moderationUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("STEP 5 · MODERATION (OPTIONAL)", "When is the effect stronger or weaker?",
      "Moderation asks whether the effect of X on Y depends on Z. Skip this step if none of your hypotheses say so."),
    uiOutput(ns("mod_stale_ui")),
    tabsetPanel(type = "pills", id = ns("mod_mode_tabs"),

      tabPanel("One effect", value = "mod_single",
        unless_flag("has_sem", empty_state("Fit a structural model first",
          "The interaction is added to the paths you have already drawn.", go_button("tab_sem", "Go to SEM", "btn-primary"))),
        when_flag("has_sem",
          div(class = "sem-rail-layout is-left",
            tags$aside(class = "sem-rail",
              div(class = "sem-card",
                h2("Set up the question"),
                uiOutput(ns("mod_var_selects_ui")),
                selectInput(ns("modsem_method"), "Method", choices = MODSEM_METHOD_CHOICES, selected = DEFAULT_MODSEM_METHOD),
                uiOutput(ns("modsem_method_desc_ui")),
                conditionalPanel(sprintf("input['%s'] == 'lms'", ns("modsem_method")),
                  sliderInput(ns("lms_nodes"), "Quadrature nodes", 12, 64, 24, step = 4),
                  checkboxInput(ns("lms_adaptive"), "Adaptive quadrature", FALSE),
                  checkboxInput(ns("lms_robust_se"), "Robust standard errors", FALSE)),
                conditionalPanel(sprintf("input['%s'] == 'qml'", ns("modsem_method")),
                  checkboxInput(ns("qml_robust_se"), "Robust standard errors", FALSE)),
                actionButton(ns("fit_modsem_btn"), "Test moderation", class = "btn-primary btn-block"),
                p(class = "hint", "Moderation needs complete data: anyone with a missing answer on these items is left out, whatever you chose on the CFA page.")),
              guide("What am I testing?",
                p("Whether the X \u00d7 Z product adds to the prediction of Y. If it does, the effect of X is not one number, and simple slopes describe it at low and high Z."),
                refs = "klein")),
            div(class = "sem-rail-main",
              unless_flag("has_modsem", empty_state("Ask whether it depends",
                "Pick the predictor X, the moderator Z and the outcome Y. SEMpathy adds X \u00d7 Z to your model.")),
              when_flag("has_modsem",
                div(class = "sem-card",
                  h2("The interaction"),
                  uiOutput(ns("modsem_findings_ui")),
                  uiOutput(ns("modsem_rows_ui")),
                  tags$details(class = "sem-inline-details",
                    tags$summary("Full output from modsem"),
                    verbatimTextOutput(ns("modsem_summary")))),
                div(class = "sem-card",
                  div(class = "sem-card-heading",
                    div(h2("Simple slopes"), p(class = "hint", "The effect of X on Y for people low and high on Z (1 SD below and above average).")),
                    actionButton(ns("run_simple_slopes_btn"), "Show simple slopes", class = "btn-outline-primary")),
                  when_flag("has_slopes",
                    uiOutput(ns("slopes_findings_ui")),
                    plotOutput(ns("simple_slopes_plot"), height = "420px"),
                    checkboxInput(ns("slopes_show_mean"), "Show the average level", FALSE),
                    checkboxInput(ns("slopes_show_ci"), "Show 95% intervals", FALSE),
                    uiOutput(ns("simple_slopes_ui")),
                    h3("Do the two slopes differ?"),
                    uiOutput(ns("slope_diff_test_ui")))),
                when_flag("has_slopes",
                  div(class = "sem-card",
                    div(class = "sem-card-heading",
                      div(h2("Where does the effect start?"), p(class = "hint", "The Johnson-Neyman method finds the exact levels of Z at which the effect is significant. It needs standard errors.")),
                      actionButton(ns("run_jn_btn"), "Find the region", class = "btn-outline-primary")),
                    numericInput(ns("jn_alpha"), "Significance level", 0.05, min = 0.001, max = 0.20, step = 0.01, width = "160px"),
                    when_flag("has_jn",
                      uiOutput(ns("jn_result_ui")),
                      plotOutput(ns("jn_plot"), height = "380px")))))
            )
          )
        )
      ),

      # ── Tab B: Multi-Path ──────────────────────────────────────────────────
      tabPanel("Multi-Path", value = "mod_multi",
        br(),
        sidebarLayout(
          sidebarPanel(width = 4,
            h5("Path source"),
            radioButtons(ns("mp_mode"), NULL,
              choices = c("From mediation setup (Tab 4)" = "mediation",
                          "Specify paths manually"       = "manual"),
              selected = "mediation"
            ),
            conditionalPanel(sprintf("input['%s'] == 'manual'", ns("mp_mode")),
              tags$p(class = "hint",
                "Choose the outcome (Y) and which predictors whose paths to Y to moderate.",
                " E.g. TPB: Y = Intention, Xs = Attitude + SN + PBC."),
              uiOutput(ns("mp_manual_y_ui")),
              uiOutput(ns("mp_manual_xs_ui"))
            ),
            hr(),
            h5("Moderator & method"),
            uiOutput(ns("multipath_w_ui")),
            selectInput(ns("multipath_method"), "modsem method:",
              choices = list(
                `Distribution Analytic (DA)` = c(
                  "QML — Quasi-Maximum Likelihood" = "qml",
                  "LMS — Latent Moderated Structural" = "lms"
                ),
                `Product Indicator (PI)` = c(
                  "CA — Constrained Approach"     = "ca",
                  "Double Mean-Centering"         = "dblcent",
                  "UCA — Unconstrained"           = "uca",
                  "RCA — Reliability-Corrected"   = "rca",
                  "PI — Product Indicators (raw)" = "pind"
                )
              ),
              selected = DEFAULT_MODSEM_METHOD
            ),
            br(),
            actionButton(ns("run_multipath_btn"), "Test All Paths",
                         class = "btn-success btn-block")
          ),
          mainPanel(width = 8,
            h5("Paths to be tested:"),
            uiOutput(ns("multipath_paths_preview_ui")),
            hr(),
            h5("Results:"),
            tags$p(class = "hint",
              "Each row tests whether W moderates the effect on that specific path.",
              " Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            DTOutput(ns("multipath_table")),
            br(),
            uiOutput(ns("multipath_slopes_panel_ui"))
          )
        )
      )
    )
  )
}
