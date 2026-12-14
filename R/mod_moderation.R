#' @include app_init.R
NULL

moderationUI <- function(id) {
  ns <- NS(id)
  tagList(
    br(),
    div(class = "alert alert-info",
      tags$b("Moderation needs complete data. "),
      "Any row with a missing value on any item in the model is left out of these analyses,",
      "whatever missing-data option is chosen under CFA > Configure. Results show how many rows were used."
    ),
    tabsetPanel(type = "pills", id = ns("mod_mode_tabs"),

      # ── Tab A: Single Path ──────────────────────────────────────────────────
      tabPanel("Single Path", value = "mod_single",
        br(),
        sidebarLayout(
          sidebarPanel(width = 4,
            h5("Variables"),
            uiOutput(ns("mod_var_selects_ui")),
            hr(),
            h5("Estimation method"),
            tags$p(class = "hint",
              "DA methods estimate the interaction via numerical integration (more accurate).",
              " PI methods build product indicators directly in the lavaan model."),
            selectInput(ns("modsem_method"), NULL,
              choices = list(
                `Distribution Analytic (DA)` = c(
                  "QML — Quasi-Maximum Likelihood (default)" = "qml",
                  "LMS — Latent Moderated Structural"        = "lms"
                ),
                `Product Indicator (PI)` = c(
                  "CA — Constrained Approach"       = "ca",
                  "Double Mean-Centering"           = "dblcent",
                  "UCA — Unconstrained"             = "uca",
                  "RCA — Reliability-Corrected"     = "rca",
                  "PI — Product Indicators (raw)"   = "pind"
                )
              ),
              selected = DEFAULT_MODSEM_METHOD
            ),
            uiOutput(ns("modsem_method_desc_ui")),
            conditionalPanel(sprintf("input['%s'] == 'lms'", ns("modsem_method")),
              sliderInput(ns("lms_nodes"), "Quadrature nodes:", 12, 64, 24, step = 4),
              tags$p(class = "hint",
                "Quadrature nodes control the number of integration points used to approximate",
                " the interaction distribution. More nodes = higher accuracy but slower.",
                " 24 is adequate for most models; increase to 48+ if estimates seem unstable."),
              checkboxInput(ns("lms_adaptive"),
                tags$span("Adaptive quadrature",
                  tags$small(class="hint", " — concentrates nodes where the integrand is largest; often more efficient than fixed quadrature.")),
                FALSE),
              checkboxInput(ns("lms_robust_se"), "Robust SE", FALSE)
            ),
            conditionalPanel(sprintf("input['%s'] == 'qml'", ns("modsem_method")),
              checkboxInput(ns("qml_robust_se"), "Robust SE", FALSE)
            ),
            br(),
            actionButton(ns("fit_modsem_btn"), "Run Latent Moderation",
                         class = "btn-success btn-block"),
            hr(),
            h5("Simple slopes & JN"),
            tags$p(class = "hint",
              "Simple slopes and Johnson-Neyman require standard errors (SEs).",
              " DA methods (QML/LMS) may not provide vcov access — if SEs are unavailable,",
              " switch to a PI method (e.g., Double Mean-Centering) for these analyses."),
            checkboxInput(ns("slopes_show_mean"), "Show mean level (0 SD) line", FALSE),
            checkboxInput(ns("slopes_show_ci"),   "Show 95% CI ribbons", FALSE),
            numericInput(ns("jn_alpha"), "JN alpha:", 0.05, min = 0.001, max = 0.20, step = 0.01),
            actionButton(ns("run_simple_slopes_btn"), "Run Simple Slopes",
                         class = "btn-info btn-block"),
            br(), br(),
            actionButton(ns("run_jn_btn"), "Run Johnson-Neyman", class = "btn-info btn-block")
          ),
          mainPanel(width = 8,
            h5("Latent moderation results:"),
            uiOutput(ns("modsem_rows_ui")),
            verbatimTextOutput(ns("modsem_summary")),
            hr(),
            h5("Simple slopes"),
            tags$p(class = "hint",
              "Tests the effect of X on Y at low (-1 SD), mean (0 SD), and high (+1 SD) levels of Z.",
              " Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            h6("Slope difference test (high vs. low):"),
            uiOutput(ns("slope_diff_test_ui")),
            br(),
            h6("Slopes at each level of Z:"),
            uiOutput(ns("simple_slopes_ui")),
            br(),
            plotOutput(ns("simple_slopes_plot"), height = "420px"),
            hr(),
            h5("Johnson-Neyman: region of significance"),
            tags$p(class = "hint",
              "Identifies the moderator range where the X→Y slope crosses significance.",
              " Requires SEs — works for PI methods; may fail for DA methods."),
            uiOutput(ns("jn_result_ui")),
            plotOutput(ns("jn_plot"), height = "380px"),
            br(),
            div(style = "text-align:right;",
              actionButton(ns("goto_export_btn"), "Next: Export →", class = "btn-primary")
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
