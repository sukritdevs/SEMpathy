#' @include app_init.R
#' @include mod_dimensionality.R
NULL

diagram_settings_inputs <- function(prefix) {
  id <- function(suffix) paste0(prefix, "_diagram_", suffix)
  div(class = "diagram-settings-grid",
    selectInput(id("layout"), "Layout", choices = c("Tree" = "tree2", "Tree (classic)" = "tree",
      "Circle" = "circle", "Spring" = "spring"), selected = "tree2"),
    selectInput(id("labels"), "Edge labels", choices = c("Standardized" = "std", "Unstandardized" = "est",
      "Parameter names" = "name", "None" = "no"), selected = "std"),
    sliderInput(id("edge_size"), "Edge label size", min = 0.4, max = 1.4, value = 0.72, step = 0.05),
    sliderInput(id("node_size"), "Observed node size", min = 2, max = 10, value = 5, step = 0.5),
    sliderInput(id("latent_size"), "Latent node size", min = 4, max = 14, value = 9, step = 0.5),
    sliderInput(id("label_length"), "Node label limit (0 = full)", min = 0, max = 40, value = 24, step = 2),
    checkboxInput(id("residuals"), "Show residuals", FALSE),
    checkboxInput(id("intercepts"), "Show intercepts", FALSE),
    checkboxInput(id("fade"), "Fade weaker paths", FALSE)
  )
}

cfaUI <- function() {
  tabPanel("3 · CFA", value = "tab_cfa",
    tabsetPanel(id = "cfa_phase_tabs", type = "pills",

      tabPanel("① Configure", value = "cfa_configure",
        br(),
        fluidRow(
          column(4,
            h5("Estimator"),
            radioButtons("estimator_choice", NULL,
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
            radioButtons("missing_choice", NULL,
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
            radioButtons("factor_structure", NULL,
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
            conditionalPanel("input.factor_structure == 'higher_order'",
              h6("Add higher-order factor:"),
              textInput("hof_name_new", "HOF name:", "HOF"),
              uiOutput("hof_indicators_new_ui"),
              actionButton("add_hof_btn", "Add HOF", class = "btn-default btn-sm"),
              br(), br(),
              h6("Defined HOFs:"),
              uiOutput("hof_list_ui")
            )
          )
        ),
        hr(),
        h5("Combine scales into one factor (optional)"),
        fluidRow(
          column(6, uiOutput("combine_scales_from_ui")),
          column(3, textInput("combined_factor_name", "New factor name:", "")),
          column(3, br(), actionButton("combine_scales_btn", "Combine",
                                       class = "btn-default btn-block"))
        ),
        br(),
        div(style = "text-align:right;",
          actionButton("goto_perfactor_btn", "Next: Per-Factor CFA →", class = "btn-primary")
        )
      ),

      tabPanel("② Per-Factor CFA", value = "cfa_per_factor",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              h5("Select & fit factor"),
              uiOutput("per_factor_select_ui"),
              actionButton("fit_per_factor_btn", "Fit This Factor",
                           class = "btn-info btn-block"),
              br(),
              h6("Correlation with other factors:"),
              uiOutput("per_factor_corr_ui"),
              hr(),
              h6("Remove item from this factor:"),
              uiOutput("remove_item_ui"),
              hr(),
              h6("Modification indices (within-factor):"),
              DTOutput("per_factor_mi_table"),
              br(),
              uiOutput("per_factor_mi_carry_ui")
            )
          ),
          column(8,
            h5("Fit results:"),
            uiOutput("per_factor_fit_ui"),
            br(),
            h5("Factor loadings:"),
            tags$p(class = "hint",
              "Beta* = standardized loading. >= .70 Strong | .40-.69 Moderate | < .40 Weak.",
              " Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            DTOutput("per_factor_loadings_table"),
            br(),
            h5("Model-implied reliability (semTools):"),
            tags$p(class = "hint",
              HTML("<b>ω_h:</b> hierarchical omega ≥.50 acceptable. &nbsp;"),
              HTML("<b>ω_t:</b> total omega ≥.70 acceptable. &nbsp;"),
              HTML("<b>AVE:</b> convergent validity — ≥.50 meets Fornell-Larcker criterion.")
            ),
            DTOutput("per_factor_rel_table"),
            br(),
            h5("Overview — all factors:"),
            DTOutput("factor_overview_table"),
            br(),
            div(style = "text-align:right;",
              actionButton("carry_to_joint_btn", "Carry All Modifications to Joint CFA",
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
              textAreaInput("cfa_syntax_edit", NULL, value = "", rows = 12, width = "100%"),
              fluidRow(
                column(6, actionButton("sync_cfa_syntax_btn", "Sync from scales",
                                       class = "btn-default btn-sm btn-block")),
                column(6, actionButton("fit_joint_btn", "Fit Joint CFA",
                                       class = "btn-success btn-block"))
              ),
              br(),
              actionButton("run_mi_joint_btn", "Add Top MI Suggestion",
                           class = "btn-warning btn-block"),
              hr(),
              h6("Joint modification indices:"),
              DTOutput("joint_mi_table")
            )
          ),
          column(8,
            h5("Fit:"),
            uiOutput("joint_fit_ui"),
            br(),
            h5("Factor loadings (all factors):"),
            tags$p(class = "hint",
              "Beta* = standardized loading. >= .70 Strong | .40-.69 Moderate | < .40 Weak.",
              " Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            DTOutput("joint_loadings_table"),
            br(),
            h5("Model-implied reliability (semTools):"),
            tags$p(class = "hint",
              HTML("<b>α (Cronbach):</b> model-implied alpha ≥.70 acceptable, ≥.80 good, ≥.90 excellent.<br>"),
              HTML("<b>ω_h (hierarchical):</b> variance in the composite due to the general factor alone. ≥.50 acceptable; lower values mean subfactor variance dominates.<br>"),
              HTML("<b>ω_t (total):</b> total composite reliability including all common factors — like alpha but respects factor structure. ≥.70 acceptable, ≥.80 good. Should be ≥ ω_h.<br>"),
              HTML("<b>AVE (Average Variance Extracted):</b> proportion of indicator variance captured by the latent factor vs. measurement error. ≥.50 = convergent validity (Fornell-Larcker, 1981).")
            ),
            DTOutput("model_implied_rel_table"),
            br(),
            fluidRow(
              column(6, checkboxInput("show_cfa_diagram",
                                      "Show path diagram (uncheck for complex models)", TRUE)),
              column(3, div(style = "text-align:right; margin-top:4px;",
                downloadButton("download_cfa_results", "Export CFA", class = "btn-default btn-sm")
              )),
              column(3, div(style = "text-align:right; margin-top:4px;",
                actionButton("proceed_to_sem_btn", "Proceed to SEM", class = "btn-primary")
              ))
            ),
            conditionalPanel("input.show_cfa_diagram == true",
              tags$details(class = "sem-diagram-settings",
                tags$summary("Customize path diagram"),
                diagram_settings_inputs("cfa")),
              plotOutput("cfa_path_diagram", height = "680px", width = "100%")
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
              selectInput("cfa_inv_group_var", "Grouping variable:",
                          choices = character(0)),
              radioButtons("cfa_inv_scope", "Test model:",
                           choices = c("Joint CFA"   = "joint",
                                       "Per-factor"  = "factor"),
                           selected = "joint"),
              conditionalPanel("input.cfa_inv_scope == 'factor'",
                uiOutput("cfa_inv_factor_ui")
              ),
              br(),
              actionButton("run_cfa_inv_btn", "Run Invariance Tests",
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
            DTOutput("cfa_inv_fit_table"),
            br(),
            h5("Difference tests:"),
            tags$p(class = "hint",
              "Primary criterion: ΔCFI > .01 = non-invariance (chi-sq is sensitive to N and should not be used as the sole criterion).",
              " Failed steps highlighted in yellow — steps following a failure cannot be interpreted.",
              "  Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            DTOutput("cfa_inv_diff_table"),
            br(),
            h5("Interpretation:"),
            uiOutput("cfa_inv_interpret_ui"),
            br(),
            uiOutput("cfa_struct_compare_ui")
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
