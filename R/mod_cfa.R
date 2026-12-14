#' @include app_init.R
#' @include mod_dimensionality.R
NULL

cfaUI <- function(id) {
  ns <- NS(id)
  tagList(
    tabsetPanel(id = ns("cfa_phase_tabs"), type = "pills",

      tabPanel("① Configure", value = "cfa_configure",
        br(),
        fluidRow(
          column(4,
            h5("Estimator"),
            radioButtons(ns("estimator_choice"), NULL,
              choices  = c("WLSMV" = "WLSMV",
                           "MLR"   = "MLR",
                           "ML"    = "ML",
                           "ULSMV" = "ULSMV"),
              selected = "WLSMV"
            ),
            tags$p(class = "hint",
              tags$b("WLSMV:"), "Weighted Least Squares Mean and Variance adjusted. For ordinal/categorical indicators. Uses polychoric correlations ",
              tags$a(href = "https://doi.org/10.1037/1082-989X.9.4.466", target = "_blank",
                     style = "color:inherit;", "(Flora & Curran, 2004)"), ".", tags$br(),
              tags$b("MLR:"), "Maximum Likelihood with robust (Huber-White) SEs. For continuous data with non-normality ",
              tags$a(href = "https://doi.org/10.1007/978-1-4612-4380-5_15", target = "_blank",
                     style = "color:inherit;", "(Satorra & Bentler, 1994)"), ".", tags$br(),
              tags$b("ML:"), "Standard Maximum Likelihood. Assumes multivariate normality; required for bootstrapping ",
              tags$a(href = "https://doi.org/10.1002/9781118619179", target = "_blank",
                     style = "color:inherit;", "(Bollen, 1989)"), ".", tags$br(),
              tags$b("ULSMV:"), "Unweighted Least Squares Mean and Variance adjusted. Alternative for ordinal data; more stable with sparse cells ",
              tags$a(href = "https://www.statmodel.com", target = "_blank",
                     style = "color:inherit;", "(Muthén & Muthén, 2017)"), "."
            )
          ),
          column(4,
            h5("Missing data"),
            radioButtons(ns("missing_choice"), NULL,
              choices  = c("Pairwise deletion" = "pairwise",
                           "Listwise deletion" = "listwise",
                           "FIML (ML/MLR only)" = "fiml"),
              selected = "pairwise"
            ),
            tags$p(class = "hint",
              tags$b("Pairwise deletion:"), "Uses all available data for each pair of variables. Retains more data but can produce inconsistent covariance matrices ",
              tags$a(href = "https://doi.org/10.1521/9781609381080", target = "_blank",
                     style = "color:inherit;", "(Enders, 2010)"), ".", tags$br(),
              tags$b("Listwise deletion:"), "Removes any case with missing data on any variable. Simple but biased unless data is MCAR ",
              tags$a(href = "https://doi.org/10.1002/9781119013563", target = "_blank",
                     style = "color:inherit;", "(Little & Rubin, 2002)"), ".", tags$br(),
              tags$b("FIML:"), "Full Information Maximum Likelihood — gold standard for missing data. Uses all available information without imputation. Requires ML or MLR ",
              tags$a(href = "https://doi.org/10.1207/S15328007SEM0803_5", target = "_blank",
                     style = "color:inherit;", "(Enders & Bandalos, 2001)"), "."
            )
          ),
          column(4,
            h5("Factor structure"),
            radioButtons(ns("factor_structure"), NULL,
              choices  = c("Correlated factors (default)" = "correlated",
                           "Orthogonal (uncorrelated)"    = "orthogonal",
                           "Higher-order factor"          = "higher_order"),
              selected = "correlated"
            ),
            tags$p(class = "hint",
              tags$b("Correlated:"), "Factors allowed to covary. Default in most social science CFA ",
              tags$a(href = "https://doi.org/10.1521/9781462523153", target = "_blank",
                     style = "color:inherit;", "(Brown, 2015)"), ".", tags$br(),
              tags$b("Orthogonal:"), "Forces factors to be uncorrelated (r = 0). Rarely justified empirically ",
              tags$a(href = "https://doi.org/10.1037/1082-989X.4.3.272", target = "_blank",
                     style = "color:inherit;", "(Fabrigar et al., 1999)"), ".", tags$br(),
              tags$b("Higher-order:"), "A second-order factor explains covariance among first-order factors. Requires ≥ 3 first-order factors ",
              tags$a(href = "https://doi.org/10.1146/annurev-clinpsy-050718-095453", target = "_blank",
                     style = "color:inherit;", "(Markon, 2019)"), "."
            ),
            conditionalPanel(sprintf("input['%s'] == 'higher_order'", ns("factor_structure")),
              h6("Add higher-order factor:"),
              textInput(ns("hof_name_new"), "HOF name:", "HOF"),
              uiOutput(ns("hof_indicators_new_ui")),
              actionButton(ns("add_hof_btn"), "Add HOF", class = "btn-default btn-sm"),
              br(), br(),
              h6("Defined HOFs:"),
              uiOutput(ns("hof_list_ui"))
            )
          )
        ),
        hr(),
        h5("Combine scales into one factor (optional)"),
        fluidRow(
          column(6, uiOutput(ns("combine_scales_from_ui"))),
          column(3, textInput(ns("combined_factor_name"), "New factor name:", "")),
          column(3, br(), actionButton(ns("combine_scales_btn"), "Combine",
                                       class = "btn-default btn-block"))
        ),
        br(),
        div(style = "text-align:right;",
          actionButton(ns("goto_perfactor_btn"), "Next: Per-Factor CFA →", class = "btn-primary")
        )
      ),

      tabPanel("② Per-Factor CFA", value = "cfa_per_factor",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              h5("Select & fit factor"),
              uiOutput(ns("per_factor_select_ui")),
              actionButton(ns("fit_per_factor_btn"), "Fit This Factor",
                           class = "btn-info btn-block"),
              br(),
              h6("Correlation with other factors:"),
              uiOutput(ns("per_factor_corr_ui")),
              hr(),
              h6("Remove item from this factor:"),
              uiOutput(ns("remove_item_ui")),
              hr(),
              h6("Modification indices (within-factor):"),
              DTOutput(ns("per_factor_mi_table")),
              br(),
              uiOutput(ns("per_factor_mi_carry_ui"))
            )
          ),
          column(8,
            h5("Fit results:"),
            uiOutput(ns("per_factor_fit_ui")),
            br(),
            h5("Factor loadings:"),
            tags$p(class = "hint",
              "Beta* = standardized loading. >= .70 Strong | .40-.69 Moderate | < .40 Weak.",
              " Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            DTOutput(ns("per_factor_loadings_table")),
            br(),
            h5("Model-implied reliability (semTools):"),
            tags$p(class = "hint",
              HTML("<b>ω_h:</b> hierarchical omega ≥.50 acceptable. &nbsp;"),
              HTML("<b>ω_t:</b> total omega ≥.70 acceptable. &nbsp;"),
              HTML("<b>AVE:</b> convergent validity — ≥.50 meets Fornell-Larcker criterion.")
            ),
            DTOutput(ns("per_factor_rel_table")),
            br(),
            h5("Overview — all factors:"),
            DTOutput(ns("factor_overview_table")),
            br(),
            div(style = "text-align:right;",
              actionButton(ns("carry_to_joint_btn"), "Carry All Modifications to Joint CFA",
                           class = "btn-primary")
            )
          )
        )
      ),

      tabPanel("③ Joint CFA", value = "cfa_joint",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              h5("Model syntax (editable):"),
              tags$small(class = "hint",
                "Edit directly or use 'Sync from scales' to regenerate."),
              br(), br(),
              textAreaInput(ns("cfa_syntax_edit"), NULL, value = "", rows = 12, width = "100%"),
              # Stacked full-width, not a 6/6 fluidRow: this panel's own column
              # (column(4) of the page) only leaves ~75px per half — enough for
              # neither label without wrapping onto one word per line.
              actionButton(ns("sync_cfa_syntax_btn"), "Sync from scales",
                           class = "btn-default btn-sm btn-block"),
              br(),
              actionButton(ns("fit_joint_btn"), "Fit Joint CFA",
                           class = "btn-success btn-block"),
              br(),
              actionButton(ns("run_mi_joint_btn"), "Add Top MI Suggestion",
                           class = "btn-warning btn-block"),
              hr(),
              h6("Joint modification indices:"),
              DTOutput(ns("joint_mi_table"))
            )
          ),
          column(8,
            h5("Fit:"),
            uiOutput(ns("joint_fit_ui")),
            br(),
            h5("Factor loadings (all factors):"),
            tags$p(class = "hint",
              "Beta* = standardized loading. >= .70 Strong | .40-.69 Moderate | < .40 Weak.",
              " Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            DTOutput(ns("joint_loadings_table")),
            br(),
            h5("Model-implied reliability (semTools):"),
            tags$p(class = "hint",
              HTML("<b>α (Cronbach):</b> model-implied alpha ≥.70 acceptable, ≥.80 good, ≥.90 excellent.<br>"),
              HTML("<b>ω_h (hierarchical):</b> variance in the composite due to the general factor alone. ≥.50 acceptable; lower values mean subfactor variance dominates.<br>"),
              HTML("<b>ω_t (total):</b> total composite reliability including all common factors — like alpha but respects factor structure. ≥.70 acceptable, ≥.80 good. Should be ≥ ω_h.<br>"),
              HTML("<b>AVE (Average Variance Extracted):</b> proportion of indicator variance captured by the latent factor vs. measurement error. ≥.50 = convergent validity (Fornell-Larcker, 1981).")
            ),
            DTOutput(ns("model_implied_rel_table")),
            br(),
            fluidRow(
              column(6, checkboxInput(ns("show_cfa_diagram"),
                                      "Show path diagram (uncheck for complex models)", TRUE)),
              column(3, div(style = "text-align:right; margin-top:4px;",
                downloadButton(ns("download_cfa_results"), "Export CFA", class = "btn-default btn-sm")
              )),
              column(3, div(style = "text-align:right; margin-top:4px;",
                actionButton(ns("proceed_to_sem_btn"), "Proceed to SEM", class = "btn-primary")
              ))
            ),
            conditionalPanel(sprintf("input['%s'] == true", ns("show_cfa_diagram")),
              tags$details(class = "sem-diagram-settings",
                tags$summary("Customize path diagram"),
                diagram_settings_inputs(ns, "cfa")),
              plotOutput(ns("cfa_path_diagram"), height = "680px", width = "100%")
            )
          )
        )
      ),

      # ── Tab 3④: CFA-level Invariance ──────────────────────────────────────
      tabPanel("④ Invariance",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              h5("Settings"),
              selectInput(ns("cfa_inv_group_var"), "Grouping variable:",
                          choices = character(0)),
              radioButtons(ns("cfa_inv_scope"), "Test model:",
                           choices = c("Joint CFA"   = "joint",
                                       "Per-factor"  = "factor"),
                           selected = "joint"),
              conditionalPanel(sprintf("input['%s'] == 'factor'", ns("cfa_inv_scope")),
                uiOutput(ns("cfa_inv_factor_ui"))
              ),
              br(),
              actionButton(ns("run_cfa_inv_btn"), "Run Invariance Tests",
                           class = "btn-info btn-block"),
              br(),
              tags$p(class = "hint",
                "Tests: Configural → Metric → Scalar → Strict.",
                " For continuous indicators, each step adds equality constraints (loadings, then",
                " intercepts, then residuals). For ordinal/categorical indicators, Scalar constrains",
                " thresholds instead of intercepts, and Strict switches to 'theta' parameterization so",
                " residual variances are meaningfully constrained ",
                tags$a(href = "https://doi.org/10.1080/10705511.2019.1602776", target = "_blank",
                       style = "color:inherit;", "(Svetina, Rutkowski, & Rutkowski, 2020)"),
                ". Δχ² and ΔCFI determine the highest supportable level.")
            )
          ),
          column(8,
            h5("Fit indices by model:"),
            DTOutput(ns("cfa_inv_fit_table")),
            br(),
            h5("Difference tests:"),
            tags$p(class = "hint",
              "Primary criterion: ΔCFI > .01 = non-invariance (chi-sq is sensitive to N and should not be used as the sole criterion).",
              " Failed steps highlighted in yellow — steps following a failure cannot be interpreted.",
              "  Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            DTOutput(ns("cfa_inv_diff_table")),
            br(),
            h5("Interpretation:"),
            uiOutput(ns("cfa_inv_interpret_ui")),
            br(),
            uiOutput(ns("cfa_struct_compare_ui"))
          )
        )
      ),

      # ── Tab 3⑤: Dimensionality / model comparison ─────────────────────────
      tabPanel("⑤ Dimensionality", value = "cfa_dimensionality",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              h5("Compare competing structures for a scale"),
              tags$p(class = "hint",
                "Select 2+ already-defined factors that represent sub-dimensions of one overall ",
                "construct (e.g. subscales of a single questionnaire). Items must not be shared ",
                "across the selected factors (independent cluster basis)."),
              uiOutput("dim_subfactor_select_ui"),
              textInput("dim_general_name", "General/overall factor name:", "General"),
              textInput("dim_higher_name",  "Second-order factor name:",    "Higher"),
              actionButton("run_dim_compare_btn", "Run Model Comparison", class = "btn-success btn-block"),
              hr(),
              tags$p(class = "hint",
                tags$b("Models fitted:"), tags$br(),
                "1. ", tags$b("Unidimensional"), " — all items load on one general factor.", tags$br(),
                "2. ", tags$b("Correlated (oblique)"), " — sub-factors kept separate, allowed to correlate.", tags$br(),
                "3. ", tags$b("Second-order"), " — sub-factors load onto a single higher-order factor.", tags$br(),
                "4. ", tags$b("Bifactor"), " — a general factor plus orthogonal group factors; every item loads on both."
              )
            )
          ),
          column(8,
            h5("Fit comparison"),
            DTOutput("dim_fit_table"),
            tags$p(class = "hint",
              "AIC/BIC are only available under ML/MLR estimation (shown as — otherwise). Lower is better; ",
              "a difference of ~4-7 indicates considerably less support for the higher-AIC model, >10 = essentially none ",
              tags$a(href = "https://doi.org/10.1177/0049124104268644", target = "_blank", style = "color:inherit;",
                     "(Burnham & Anderson, 2004)"), "."),
            br(),
            h5("Nested model comparisons (χ² difference tests)"),
            tags$p(class = "hint",
              "Reported only where one model is a genuine constrained special case of the other — see the note ",
              "below. Bifactor vs. Correlated/Second-order is ", tags$b("not"), " nested, so no χ² test is shown for ",
              "those pairs ",
              tags$a(href = "https://doi.org/10.1207/s15327906mbr4102_5", target = "_blank", style = "color:inherit;",
                     "(Chen, West, & Sousa, 2006)"), "."),
            DTOutput("dim_lrt_table"),
            br(),
            h5("Bifactor-specific indices"),
            tags$p(class = "hint",
              tags$b("ECV"), " (Explained Common Variance): proportion of common variance attributable to the ",
              "general factor. ",
              tags$a(href = "https://doi.org/10.1037/met0000045", target = "_blank", style = "color:inherit;",
                     "(Rodriguez, Reise, & Haviland, 2016)"), tags$br(),
              tags$b("PUC"), " (Percentage of Uncontaminated Correlations): share of item-pair correlations ",
              "reflecting only one common factor. When PUC is high (≥ ~.70-.80), ECV can be trusted as a signal of ",
              "essential unidimensionality ",
              tags$a(href = "https://doi.org/10.1037/met0000045", target = "_blank", style = "color:inherit;",
                     "(Rodriguez et al., 2016)"), ".", tags$br(),
              tags$b("ωH"), " (omega hierarchical): reliability of the general-factor variance in the total score ",
              tags$a(href = "https://doi.org/10.1007/s11336-003-0974-7", target = "_blank", style = "color:inherit;",
                     "(Zinbarg, Revelle, Yovel, & Li, 2005)"), "; see also the fuller treatment in ",
              tags$a(href = "https://doi.org/10.1080/00273171.2012.715555", target = "_blank", style = "color:inherit;",
                     "Reise (2012)"), "."
            ),
            DTOutput("dim_ecv_table"),
            uiOutput("dim_omega_ui"),
            br(),
            h5("Interpretation & recommendation"),
            uiOutput("dim_interpretation_ui"),
            br(),
            h5("Path diagrams"),
            selectInput("dim_diagram_choice", "Show diagram for:", choices = character(0)),
            tags$details(class = "sem-diagram-settings",
              tags$summary("Customize path diagram"),
              diagram_settings_inputs("dim")),
            plotOutput("dim_diagram_plot", height = "600px"),
            br(),
            downloadButton("download_dim_results", "Export Dimensionality Comparison (ZIP)",
                           class = "btn-default")
          )
        )
      )
    )
  )
}
