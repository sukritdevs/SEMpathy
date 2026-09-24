options(shiny.maxRequestSize = 300 * 1024^2)  # 300 MB upload limit

library(shiny)
library(DT)
library(lavaan)
tryCatch(library(semPlot), error = function(e) NULL)  # optional: not available in WebAssembly
library(modsem)

# Auto-install optional packages that degrade gracefully if missing
for (.pkg in c("readr", "nortest", "psych", "semTools", "ggplot2", "officer", "flextable")) {
  if (!requireNamespace(.pkg, quietly = TRUE))
    install.packages(.pkg, repos = "https://cran.r-project.org", quiet = TRUE)
}
rm(.pkg)

source("config.R")
source("R/helpers.R")

is_lav <- function(x) inherits(x, "lavaan")
`%||%`  <- function(a, b) if (!is.null(a)) a else b

# Add a row-number column so users can always sort back to original order
add_row_order <- function(df) cbind(`#` = seq_len(nrow(df)), df)

# Standard DT options with original-order column
dt_with_order <- function(df, ...) {
  datatable(add_row_order(df),
    options = list(dom = "lfrtip", pageLength = 25,
                   order = list(list(0, "asc"))),  # sort by # col by default
    rownames = FALSE, ...)
}

style_sig <- function(dt_obj, col_name = "Sig") {
  formatStyle(dt_obj, col_name,
    color      = styleEqual(c("***","**","*","✗","—"),
                             c("#1b5e20","#1b5e20","#1b5e20","#c62828","#aaaaaa")),
    fontWeight = "bold"
  )
}

MODSEM_DESC <- list(
  qml     = "Quasi-Maximum Likelihood: approximates the interaction distribution. Fast and suitable for most models.",
  lms     = "Latent Moderated Structural Equations: exact distribution-analytic estimation via Gauss-Hermite integration. More accurate than QML but notably slower.",
  ca      = "Constrained Approach: uses reliability-based equality constraints on product indicators. Assumes multivariate normality.",
  dblcent = "Double Mean-Centering: mean-centers both item indicators and their products, reducing multicollinearity with main effects.",
  uca     = "Unconstrained Approach: product indicator variances estimated freely; more flexible than CA but potentially less efficient.",
  rca     = "Reliability-Corrected Approach: corrects for measurement error using supplied reliability coefficients.",
  pind    = "Product Indicators (raw): simplest PI method using uncentered cross-products. Sensitive to multicollinearity."
)

SEMPATHY_CSS <- "
  .navbar { background-color: #1a237e !important; border-color: #1a237e !important; }
  .navbar-default .navbar-brand,
  .navbar-default .navbar-nav > li > a {
    color: #ffffff !important;
  }
  .navbar-default .navbar-nav > li > a:hover {
    color: #ffffff !important;
    background-color: #283593 !important;
  }
  .navbar-default .navbar-nav > .active > a,
  .navbar-default .navbar-nav > .active > a:hover,
  .navbar-default .navbar-nav > .active > a:focus {
    color: #ffffff !important;
    background-color: #3949ab !important;
  }
  h4 { color: #1a237e; font-size: 15px; font-weight: bold; margin-top: 16px;
       border-bottom: 2px solid #e8eaf6; padding-bottom: 4px; }
  h5 { color: #283593; font-size: 13px; font-weight: 600; }
  h6 { color: #3f51b5; font-size: 12px; font-weight: 600; }
  .hint { font-size: 11px; color: #757575; font-style: italic; }
  .well { border-color: #e8eaf6; }
  .result-card { background: #fafafa; border: 1px solid #e8eaf6;
                 border-radius: 6px; padding: 12px 16px; margin-bottom: 10px; }
"

# ── UI ─────────────────────────────────────────────────────────────────────────

ui <- navbarPage(
  title = tags$span(
    tags$b("SEMpathy"),
    tags$span(style = "font-size:12px; font-weight:normal; margin-left:8px; color:#c5cae9;",
              "you've got this \\(^o^)/")
  ),
  id    = "main_tabs",
  header = tags$head(
    tags$style(HTML(SEMPATHY_CSS)),
    tags$script(HTML("
      $(document).on('click', '.navbar-nav > li > a', function() {
        setTimeout(function() { window.scrollTo({top:0,behavior:'smooth'}); }, 150);
      });
      Shiny.addCustomMessageHandler('scrollTop', function(msg) {
        window.scrollTo({top:0,behavior:'smooth'});
      });
    "))
  ),

  # ── Tab 1: Data ────────────────────────────────────────────────────────────
  tabPanel("1 · Data", value = "tab_data",
    sidebarLayout(
      sidebarPanel(
        h4("Data Upload"),
        fileInput("file_upload", "Upload data file (CSV / Excel)",
                  accept = c(".csv", ".xlsx", ".xls")),
        hr(),
        h5("Column types"),
        checkboxGroupInput("ordinal_cols", "Mark columns as ordinal:", choices = NULL),
        br(),
        actionButton("confirm_data_btn", "Confirm & Go to Scales",
                     class = "btn-primary btn-block"),
        hr(),
        h5("Restore session"),
        fileInput("restore_session_file", NULL, accept = ".rds",
                  placeholder = "Upload .rds session file"),
        checkboxInput("restore_include_data", "Session file contains data (restore df too)", TRUE)
      ),
      mainPanel(
        h4("Data Preview"),
        uiOutput("data_summary_ui"),
        DTOutput("data_preview")
      )
    )
  ),

  # ── Tab 2: Scales (with sub-tabs) ─────────────────────────────────────────
  tabPanel("2 · Scales", value = "tab_scales",
    tabsetPanel(id = "scales_tabs", type = "pills",

      # Sub-tab 1: Scales & Reliability (existing content)
      tabPanel("① Scales & Reliability",
        br(),
        sidebarLayout(
          sidebarPanel(
            actionButton("confirm_scales_btn", "① Confirm Scales",
                         class = "btn-primary btn-block"),
            tags$p(class = "hint", "Confirms scale definitions and applies reverse coding.",
                   " Do this first — reliability and everything downstream is computed",
                   " from the confirmed scales."),
            hr(),
            h5("Reliability analysis"),
            radioButtons("reliability_type", NULL,
              choices  = c("Cronbach's alpha only" = "alpha",
                           "McDonald's omega only"  = "omega",
                           "Both"                   = "both"),
              selected = "both"
            ),
            actionButton("calc_reliability_btn", "② Calculate Reliability",
                         class = "btn-info btn-block"),
            br(),
            fluidRow(
              column(6,
                actionButton("goto_totals_btn", "Next: Totals →",
                             class = "btn-default btn-block btn-sm")
              ),
              column(6,
                actionButton("goto_cfa_from_scales_btn", "Skip to CFA →",
                             class = "btn-default btn-block btn-sm")
              )
            ),
            hr(),
            h5("Create custom latent variable"),
            textInput("custom_lv_name", "Factor name:", placeholder = "e.g. CustomFactor"),
            uiOutput("custom_lv_items_ui"),
            actionButton("add_custom_lv_btn", "+ Add custom LV",
                         class = "btn-default btn-block")
          ),
          mainPanel(
            uiOutput("reverse_coding_ui"),
            uiOutput("lv_accordion_ui"),
            uiOutput("reliability_results_ui")
          )
        )
      ),

      # Sub-tab 2: Compute Totals
      tabPanel("② Compute Totals", value = "tab_scales_totals",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              h5("Scale totals"),
              p(class = "hint",
                "Compute mean and/or sum scores for each latent variable's items.",
                " New columns are added to the dataset."),
              br(),
              h6("Latent variables defined:"),
              uiOutput("totals_lv_list_ui"),
              br(),
              radioButtons("totals_type", "Compute:",
                choices  = c("Mean scores" = "mean", "Sum scores" = "sum",
                             "Both mean and sum" = "both"),
                selected = "mean"
              ),
              br(),
              actionButton("compute_totals_btn", "Compute & Add to Dataset",
                           class = "btn-success btn-block"),
              br(),
              downloadButton("download_totals_btn", "Download Dataset with Totals",
                             class = "btn-default btn-block")
            )
          ),
          column(8,
            h5("Added columns preview"),
            p(class = "hint", "Showing newly added total columns only."),
            DTOutput("totals_preview_table"),
            br(),
            div(style = "text-align:right;",
              actionButton("goto_desc_btn", "Next: Descriptives →",
                           class = "btn-primary")
            )
          )
        )
      ),

      # Sub-tab 3: Descriptives
      tabPanel("③ Descriptives", value = "tab_scales_desc",
        br(),
        fluidRow(
          column(4,
            wellPanel(
              h5("Variable selection"),
              p(class = "hint",
                "Select which latent variable totals (or raw items) to include in descriptive analyses.",
                " Run 'Compute Totals' first to see computed scores here."),
              uiOutput("desc_var_select_ui"),
              br(),
              actionButton("run_desc_btn", "Run Descriptive Analyses",
                           class = "btn-info btn-block")
            )
          ),
          column(8,
            h5("Descriptive Statistics"),
            p(class = "hint",
              "N, Mean, SD, Median, Min, Max, Skewness, and excess Kurtosis for each variable.",
              " Skew_flag: |skew| > 2 flagged. Kurt_flag: excess kurtosis > 7 = Severe, > 3 = Moderate."),
            DTOutput("desc_stats_table"),
            br(),
            h5("Pearson Correlations"),
            p(class = "hint",
              "Zero-order Pearson correlations. p-values computed via t-distribution (two-tailed).",
              " Upper triangle shows r; lower triangle blank for clarity."),
            DTOutput("pearson_cor_table"),
            br(),
            h5("Spearman Correlations"),
            p(class = "hint",
              "Rank-based Spearman correlations. More robust to outliers and non-normality than Pearson.",
              " Recommended when data are ordinal or skewed."),
            DTOutput("spearman_cor_table"),
            br(),
            h5("Normality Tests"),
            p(class = "hint",
              "Shapiro-Wilk (SW): most powerful for small samples (optimal n < 50; reliable up to ~200).",
              " With larger samples (n > 200), SW routinely flags trivially small departures as significant —",
              " in psychological research, focus on skewness and kurtosis magnitudes rather than the SW p-value when n > 200.",
              " R's implementation is limited to n ≤ 5000.",
              " Anderson-Darling: powerful across sample sizes, especially sensitive to tail deviations (requires nortest).",
              " Kolmogorov-Smirnov: least powerful; included for completeness.",
              " Sig = Yes when p < .05 (reject normality)."),
            p(class = "hint",
              tags$b("SK_Normal:"), " magnitude-based flag — 'No' if |skewness| > 2 or |excess kurtosis| > 7",
              " (same thresholds as the Descriptives table).", tags$br(),
              tags$b("Z_skew / Z_kurt:"), " skewness/SE(skewness) and kurtosis/SE(kurtosis); SES and SEK are the",
              " respective standard errors under normality. ", tags$b("Z_sig"), " = 'No' if either |z| exceeds the",
              " sample-size-adjusted critical value: ±1.96 for n < 50, ±3.29 for 50 ≤ n < 300. For n ≥ 300 the",
              " z-test is not shown ('—') because SE shrinks with N and trivial deviations become 'significant' —",
              " the same reasoning already applied to SW above at n > 200 — rely on SK_Normal instead ",
              tags$a(href = "https://doi.org/10.5395/rde.2013.38.1.52", target = "_blank", style = "color:inherit;",
                     "(Kim, 2013)"), "."),
            DTOutput("normality_table"),
            br(),
            h5("Directional correlation tests"),
            p(class = "hint",
              "One-tailed p-values testing each correlation in the specified direction.",
              " Auto mode tests each pair in the direction of the observed r.",
              " * = p < .05 one-tailed.",
              " Note: dividing a two-tailed p by 2 gives the one-tailed p only when the sign of r matches the hypothesised direction."),
            radioButtons("cor_dir_mode", NULL,
              choices = c(
                "Auto (test each pair in its observed direction)" = "auto",
                "All positive (H₁: r > 0)"                  = "positive",
                "All negative (H₁: r < 0)"                  = "negative"
              ),
              selected = "auto", inline = TRUE
            ),
            h6("Pearson — directional"),
            DTOutput("pearson_dir_table"),
            br(),
            h6("Spearman — directional"),
            DTOutput("spearman_dir_table"),
            br(),
            div(style = "text-align:right;",
              actionButton("goto_cfa_from_desc_btn", "Next: CFA →",
                           class = "btn-primary")
            )
          )
        )
      )
    )
  ),

  # ── Tab 3: CFA ─────────────────────────────────────────────────────────────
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
            plotOutput("dim_diagram_plot", height = "600px"),
            br(),
            downloadButton("download_dim_results", "Export Dimensionality Comparison (ZIP)",
                           class = "btn-default")
          )
        )
      )
    )
  ),

  # ── Tab 4: SEM ─────────────────────────────────────────────────────────────
  tabPanel("4 · SEM", value = "tab_sem",
    fluidRow(
      column(5,
        wellPanel(
          h5("Visual path builder"),
          fluidRow(
            column(5, uiOutput("sem_path_pred_ui")),
            column(2,
              br(),
              actionButton("add_path_btn", "Path",   class = "btn-info btn-block"),
              br(), br(),
              actionButton("add_cov_btn",  "Cov",    class = "btn-default btn-block")
            ),
            column(5, uiOutput("sem_path_out_ui"))
          ),
          hr(),
          tags$small(tags$b("Added paths:")),
          uiOutput("gui_paths_display"),
          actionButton("clear_gui_paths_btn", "Clear", class = "btn-link btn-sm")
        ),
        h6("lavaan structural syntax (editable — source of truth for fitting):"),
        textAreaInput("sem_paths", NULL, value = "", rows = 7, width = "100%"),
        br(),
        fluidRow(
          column(4, actionButton("fit_sem_btn",    "Fit SEM",
                                  class = "btn-success btn-block")),
          column(4, actionButton("run_sem_mi_btn", "Add Top MI",
                                  class = "btn-warning btn-block")),
          column(4, actionButton("undo_sem_mi_btn", "Undo Last MI",
                                  class = "btn-danger btn-block"))
        ),
        uiOutput("sem_mi_added_ui"),
        br(),
        h6("Structural modification indices:"),
        DTOutput("sem_mi_table")
      ),
      column(7,
        h5("Model fit:"),
        uiOutput("sem_fit_ui"),
        br(),
        h5("Structural path coefficients:"),
        tags$p(class = "hint",
          "B = unstandardized  |  Beta = standardized (std.all)  |  Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
        DTOutput("sem_paths_table"),
        br(),

        # Model registry / comparison
        div(class = "result-card",
          h5("Model Registry & Comparison"),
          fluidRow(
            column(7, textInput("model_name", "Model name:", placeholder = "e.g. Baseline")),
            column(5, br(), actionButton("save_model_btn", "Save Current Model",
                                         class = "btn-default btn-block"))
          ),
          br(),
          h6("Saved models:"),
          DTOutput("model_registry_table"),
          br(),
          h6("Likelihood-Ratio Test (nested models only):"),
          fluidRow(
            column(5, uiOutput("lrt_model1_ui")),
            column(5, uiOutput("lrt_model2_ui")),
            column(2, br(), actionButton("lrt_btn", "Run LRT", class = "btn-info btn-block"))
          ),
          uiOutput("lrt_result_ui")
        ),

        hr(),
        h5("Mediation — indirect effects"),
        tags$p(class = "hint",
          "Define X -> M -> Y chains. Indirect effects estimated via bootstrap CI.",
          " Note: bootstrapping is slow (30 s to several minutes).",
          " WLS-family estimators (WLSMV/ULSMV/WLS/DWLS) will automatically switch to MLR for bootstrapping."),

        wellPanel(
          h6("Mediation type:"),
          radioButtons("med_type", NULL,
            choices  = c("Simple (1 mediator)"              = "simple",
                         "Parallel (2+ mediators)"          = "parallel",
                         "Serial (X -> M1 -> M2 -> Y)"      = "serial"),
            selected = "simple", inline = TRUE
          ),
          br(),
          conditionalPanel("input.med_type == 'simple'",
            fluidRow(
              column(4, uiOutput("med_x_ui")),
              column(4, uiOutput("med_m_ui")),
              column(4, uiOutput("med_y_ui"))
            )
          ),
          conditionalPanel("input.med_type == 'parallel'",
            fluidRow(
              column(4, uiOutput("par_med_x_ui")),
              column(4, uiOutput("par_med_ms_ui")),
              column(4, uiOutput("par_med_y_ui"))
            )
          ),
          conditionalPanel("input.med_type == 'serial'",
            fluidRow(
              column(3, uiOutput("ser_med_x_ui")),
              column(3, uiOutput("ser_med_m1_ui")),
              column(3, uiOutput("ser_med_m2_ui")),
              column(3, uiOutput("ser_med_y_ui"))
            )
          ),
          br(),
          h6("Model syntax preview:"),
          verbatimTextOutput("med_syntax_preview", placeholder = TRUE),
          br(),
          checkboxInput("med_use_bootstrap",
            "Use bootstrap confidence intervals (recommended)",
            value = TRUE),
          p(class = "hint",
            "Bootstrap CIs are more accurate for indirect effects under non-normality, but require",
            " the plain ML estimator and can be slow (200 samples × dataset size).",
            " Uncheck for delta-method SEs — faster, keeps your chosen estimator, but less reliable for non-normal data."),
          conditionalPanel("input.med_use_bootstrap",
            numericInput("n_bootstrap", "Bootstrap samples:", 200, min = 50, max = 5000, step = 50)
          ),
          fluidRow(
            column(6),
            column(3, br(),
              actionButton("add_med_path_btn", "+ Add path", class = "btn-default btn-block")
            ),
            column(3, br(),
              actionButton("clear_med_paths_btn", "Clear all", class = "btn-link btn-sm")
            )
          ),
          uiOutput("med_paths_display_ui"),
          br(),
          actionButton("run_mediation_btn", "Run Mediation",
                       class = "btn-success btn-block")
        ),
        uiOutput("mediation_results_ui"),
        br(),
        # ── SEM-level invariance ───────────────────────────────────────────────
        hr(),
        div(class = "result-card",
          h5("Measurement Invariance (SEM level)"),
          tags$p(class = "hint",
            "Tests whether the full SEM (measurement + structure) holds equally across groups.",
            " Configural → Metric → Scalar → Strict. Requires at least 2 groups in your data.",
            " Set up your SEM model above first.",
            " Scalar/Strict constrain thresholds instead of intercepts (with 'theta' parameterization)",
            " when your indicators are ordinal/categorical ",
            tags$a(href = "https://doi.org/10.1080/10705511.2019.1602776", target = "_blank",
                   style = "color:inherit;", "(Svetina, Rutkowski, & Rutkowski, 2020)"), "."),
          fluidRow(
            column(5,
              selectInput("sem_inv_group_var", "Grouping variable:",
                          choices = character(0))
            ),
            column(4,
              radioButtons("sem_inv_type", "Invariance at:",
                           choices = c("CFA (measurement only)" = "cfa",
                                       "Full SEM"               = "sem"),
                           selected = "sem", inline = FALSE)
            ),
            column(3, br(), br(),
              actionButton("run_sem_inv_btn", "Run Invariance",
                           class = "btn-info btn-block")
            )
          ),
          br(),
          uiOutput("sem_inv_fit_ui"),
          uiOutput("sem_inv_diff_ui"),
          uiOutput("sem_inv_interpret_ui"),
          # Post-invariance structural comparison
          uiOutput("sem_struct_compare_ui")
        ),

        fluidRow(
          column(8, checkboxInput("show_sem_diagram",
                                   "Show path diagram (uncheck for complex models)", TRUE)),
          column(4, div(style = "text-align:right; margin-top:4px;",
            actionButton("proceed_to_mod_btn", "Proceed to Moderation", class = "btn-primary")
          ))
        ),
        conditionalPanel("input.show_sem_diagram == true",
          plotOutput("sem_path_diagram", height = "680px", width = "100%")
        )
      )
    )
  ),

  # ── Tab 5: Moderation ──────────────────────────────────────────────────────
  tabPanel("5 · Moderation", value = "tab_moderation",
    br(),
    tabsetPanel(type = "pills", id = "mod_mode_tabs",

      # ── Tab A: Single Path ──────────────────────────────────────────────────
      tabPanel("Single Path", value = "mod_single",
        br(),
        sidebarLayout(
          sidebarPanel(width = 4,
            h5("Variables"),
            uiOutput("mod_var_selects_ui"),
            hr(),
            h5("Estimation method"),
            tags$p(class = "hint",
              "DA methods estimate the interaction via numerical integration (more accurate).",
              " PI methods build product indicators directly in the lavaan model."),
            selectInput("modsem_method", NULL,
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
            uiOutput("modsem_method_desc_ui"),
            conditionalPanel("input.modsem_method == 'lms'",
              sliderInput("lms_nodes", "Quadrature nodes:", 12, 64, 24, step = 4),
              tags$p(class = "hint",
                "Quadrature nodes control the number of integration points used to approximate",
                " the interaction distribution. More nodes = higher accuracy but slower.",
                " 24 is adequate for most models; increase to 48+ if estimates seem unstable."),
              checkboxInput("lms_adaptive",
                tags$span("Adaptive quadrature",
                  tags$small(class="hint", " — concentrates nodes where the integrand is largest; often more efficient than fixed quadrature.")),
                FALSE),
              checkboxInput("lms_robust_se", "Robust SE", FALSE)
            ),
            conditionalPanel("input.modsem_method == 'qml'",
              checkboxInput("qml_robust_se", "Robust SE", FALSE)
            ),
            br(),
            actionButton("fit_modsem_btn", "Run Moderation",
                         class = "btn-success btn-block"),
            hr(),
            h5("Simple slopes & JN"),
            tags$p(class = "hint",
              "Simple slopes and Johnson-Neyman require standard errors (SEs).",
              " DA methods (QML/LMS) may not provide vcov access — if SEs are unavailable,",
              " switch to a PI method (e.g., Double Mean-Centering) for these analyses."),
            checkboxInput("slopes_show_mean", "Show mean level (0 SD) line", FALSE),
            checkboxInput("slopes_show_ci",   "Show 95% CI ribbons", FALSE),
            numericInput("jn_alpha", "JN alpha:", 0.05, min = 0.001, max = 0.20, step = 0.01),
            actionButton("run_simple_slopes_btn", "Run Simple Slopes",
                         class = "btn-info btn-block"),
            br(), br(),
            actionButton("run_jn_btn", "Run Johnson-Neyman", class = "btn-info btn-block")
          ),
          mainPanel(width = 8,
            h5("Moderation results:"),
            verbatimTextOutput("modsem_summary"),
            hr(),
            h5("Simple slopes"),
            tags$p(class = "hint",
              "Tests the effect of X on Y at low (-1 SD), mean (0 SD), and high (+1 SD) levels of Z.",
              " Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            h6("Slope difference test (high vs. low):"),
            uiOutput("slope_diff_test_ui"),
            br(),
            h6("Slopes at each level of Z:"),
            uiOutput("simple_slopes_ui"),
            br(),
            plotOutput("simple_slopes_plot", height = "420px"),
            hr(),
            h5("Johnson-Neyman: region of significance"),
            tags$p(class = "hint",
              "Identifies the moderator range where the X→Y slope crosses significance.",
              " Requires SEs — works for PI methods; may fail for DA methods."),
            uiOutput("jn_result_ui"),
            plotOutput("jn_plot", height = "380px"),
            br(),
            div(style = "text-align:right;",
              actionButton("goto_export_btn", "Next: Export →", class = "btn-primary")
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
            radioButtons("mp_mode", NULL,
              choices = c("From mediation setup (Tab 4)" = "mediation",
                          "Specify paths manually"       = "manual"),
              selected = "mediation"
            ),
            conditionalPanel("input.mp_mode == 'manual'",
              tags$p(class = "hint",
                "Choose the outcome (Y) and which predictors whose paths to Y to moderate.",
                " E.g. TPB: Y = Intention, Xs = Attitude + SN + PBC."),
              uiOutput("mp_manual_y_ui"),
              uiOutput("mp_manual_xs_ui")
            ),
            hr(),
            h5("Moderator & method"),
            uiOutput("multipath_w_ui"),
            selectInput("multipath_method", "modsem method:",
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
            actionButton("run_multipath_btn", "Test All Paths",
                         class = "btn-success btn-block")
          ),
          mainPanel(width = 8,
            h5("Paths to be tested:"),
            uiOutput("multipath_paths_preview_ui"),
            hr(),
            h5("Results:"),
            tags$p(class = "hint",
              "Each row tests whether W moderates the effect on that specific path.",
              " Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
            DTOutput("multipath_table"),
            br(),
            uiOutput("multipath_slopes_panel_ui")
          )
        )
      )
    )
  ),

  # ── Tab 6: Export ───────────────────────────────────────────────────────────
  tabPanel("6 · Export", value = "tab_export",
    br(),
    h4("Results Export"),
    fluidRow(
      column(4,
        wellPanel(
          h6("SEM results"),
          downloadButton("download_results", "Download SEM ZIP", class = "btn-primary btn-block")
        )
      ),
      column(4,
        wellPanel(
          h6("CFA results only"),
          downloadButton("download_cfa_zip", "Download CFA ZIP", class = "btn-default btn-block")
        )
      ),
      column(4,
        wellPanel(
          h6("Replication script"),
          tags$p(class = "hint",
            "A standalone, runnable .R script reproducing whichever analyses you've run this",
            " session (reverse coding, scales, reliability, descriptives, CFA, dimensionality",
            " comparison, SEM, mediation, moderation, invariance) — for your methods appendix",
            " or a public repository."),
          downloadButton("download_replication_script", "Download Replication Script (.R)",
                         class = "btn-default btn-block")
        )
      )
    ),
    hr(),
    h4("Publication-Ready Report"),
    tags$p(class = "hint",
      "Generates an APA 7-style Method/Results write-up (Word .docx) covering whichever analyses",
      " you've run — descriptives, reliability, CFA (+ dimensionality comparison), SEM, mediation,",
      " moderation, and invariance — with formatted tables and auto-drafted interpretive text.",
      " Treat this as a strong first draft: review all numbers and wording, and adjust page",
      " margins/font/spacing to your target journal's exact style before submission."),
    downloadButton("download_apa_report", "Download APA Report (.docx)", class = "btn-success"),
    hr(),
    h4("Session Save / Restore"),
    tags$p(class = "hint",
      "Save all model specifications and results to an .rds file for later use.",
      " The 'with data' version includes the full dataset (larger file, local use only).",
      " The 'without data' version saves only model specs — you must re-upload the data file on restore."),
    fluidRow(
      column(4,
        downloadButton("save_session_with_data",    "Save session (with data)",
                       class = "btn-success btn-block")
      ),
      column(4,
        downloadButton("save_session_without_data", "Save session (no data)",
                       class = "btn-default btn-block")
      )
    )
  )
)

# ── Server ─────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  rv <- reactiveValues(
    df                  = NULL,
    ordinal_cols        = character(0),
    latent_vars         = list(),
    lv_parents          = list(),
    estimator           = "WLSMV",
    missing_choice      = "pairwise",
    orthogonal          = FALSE,
    higher_order        = FALSE,
    factor_fits         = list(),
    factor_extras       = list(),
    cfa_fit             = NULL,
    cfa_extra           = character(0),
    cfa_model           = "",
    sem_fit             = NULL,
    sem_model           = "",
    sem_extra           = character(0),
    sem_model_history   = list(),
    modsem_result       = NULL,
    reliability_results = NULL,
    simple_slopes       = NULL,
    jn_result           = NULL,
    gui_paths           = character(0),
    reverse_flagged     = NULL,
    med_paths           = list(),
    med_result          = NULL,
    totals_added        = character(0),
    desc_result         = NULL,
    pearson_result      = NULL,
    spearman_result     = NULL,
    normality_result    = NULL,
    model_registry      = list(),
    multipath_result    = NULL,
    multipath_fits      = list(),
    mp_slopes           = NULL,
    mp_jn               = NULL,
    mp_diff_test        = NULL,
    mp_slope_path_obj   = NULL,
    removed_items       = list(),
    invariance_result   = NULL,
    # Feature 1: hidden variables in Scales tab
    hidden_vars         = character(0),
    # Manually-added custom latent variables (not derived from column-prefix scale
    # groups). Tracked separately so 'Confirm Scales' can preserve them instead of
    # wiping them out when it rebuilds latent_vars from auto-detected groups.
    custom_lvs          = list(),
    # Feature 2: multiple higher-order factors
    hof_definitions     = list(),
    # Feature 3: per-factor correlation settings
    factor_corr_settings = list(),
    # Feature 5: correlation hypotheses (kept for session restore compatibility)
    cor_hypotheses      = list(),
    # Accordion state: character vector of currently expanded factor names
    lv_expanded         = character(0),
    # Original unmodified data frame (for idempotent reverse coding)
    df_original         = NULL,
    # Dimensionality / model comparison (unidimensional vs correlated vs
    # second-order vs bifactor) results — see cfa_dimensionality tab
    dim_compare         = NULL,
    # Items reverse-coded on last 'Confirm Scales' (for the replication script export)
    reversed_items      = character(0),
    # Pairwise "do NOT correlate with" overrides for Per-Factor CFA (Feature 3
    # extension) — named list: factor name -> character vector of other factor
    # names it should be constrained orthogonal to
    factor_pair_settings = list()
  )

  # ── Tab 1 ─────────────────────────────────────────────────────────────────

  observeEvent(input$file_upload, {
    req(input$file_upload)
    df <- tryCatch(read_data_file(input$file_upload$datapath),
                   error = function(e) { showNotification(e$message, type = "error"); NULL })
    if (is.null(df)) return()
    rv$df          <- df
    rv$df_original <- df
    rv$ordinal_cols <- detect_ordinal_candidates(df)
    updateCheckboxGroupInput(session, "ordinal_cols",
                             choices = names(df), selected = rv$ordinal_cols)
    # Populate grouping variable choices for invariance testing
    updateSelectInput(session, "cfa_inv_group_var", choices = names(df))
    updateSelectInput(session, "sem_inv_group_var", choices = names(df))
  })

  observeEvent(input$restore_session_file, {
    req(input$restore_session_file)
    saved <- tryCatch(readRDS(input$restore_session_file$datapath),
                      error = function(e) { showNotification(paste("Restore failed:", e$message),
                                                              type = "error"); NULL })
    if (is.null(saved)) return()
    skip <- c("df")
    if (isTRUE(input$restore_include_data)) skip <- character(0)
    for (nm in setdiff(names(saved), skip)) {
      tryCatch(rv[[nm]] <- saved[[nm]], error = function(e) NULL)
    }
    if (!is.null(rv$cfa_model) && nzchar(rv$cfa_model))
      updateTextAreaInput(session, "cfa_syntax_edit", value = rv$cfa_model)
    showNotification("Session restored.", type = "message")
  })

  output$data_summary_ui <- renderUI({
    req(rv$df)
    wellPanel(
      fluidRow(
        column(4, strong("Rows: "),               nrow(rv$df)),
        column(4, strong("Cols: "),               ncol(rv$df)),
        column(4, strong("Ordinal candidates: "), length(rv$ordinal_cols))
      )
    )
  })

  output$data_preview <- renderDT(
    req(rv$df) |> (\(d) head(d, 50))(),
    options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE
  )

  nav_and_scroll <- function(tab) {
    updateNavbarPage(session, "main_tabs", selected = tab)
    session$sendCustomMessage("scrollTop", list())
  }

  # ── Extra navigation buttons ──────────────────────────────────────────────
  observeEvent(input$goto_desc_btn, {
    updateTabsetPanel(session, "scales_tabs", selected = "tab_scales_desc")
    session$sendCustomMessage("scrollTop", list())
  })
  observeEvent(input$goto_cfa_from_desc_btn, { nav_and_scroll("tab_cfa") })
  observeEvent(input$goto_perfactor_btn, {
    updateTabsetPanel(session, "cfa_phase_tabs", selected = "cfa_per_factor")
    session$sendCustomMessage("scrollTop", list())
  })
  observeEvent(input$goto_export_btn, { nav_and_scroll("tab_export") })

  observeEvent(input$confirm_data_btn, {
    req(rv$df)
    rv$ordinal_cols <- input$ordinal_cols %||% character(0)
    nav_and_scroll("tab_scales")
  })

  # ── Tab 2: Scales & Reliability ───────────────────────────────────────────

  scale_groups_r <- reactive({
    req(rv$df)
    get_prefix_groups(rv$df)$scale_groups
  })

  observe({
    sg <- scale_groups_r()
    req(length(sg) > 0)
    rv$reverse_flagged <- check_reverse_coding(rv$df, sg)
  })

  output$reverse_coding_ui <- renderUI({
    flagged <- rv$reverse_flagged
    if (is.null(flagged) || nrow(flagged) == 0) return(NULL)
    items_by_scale <- split(flagged$Item, flagged$Scale)
    boxes <- lapply(names(items_by_scale), function(sc) {
      items <- items_by_scale[[sc]]
      wellPanel(style = "background:#fff8e1; border-left:4px solid #f9a825; margin-bottom:8px;",
        tags$b(paste("Potential reverse-coded items —", sc, ":")),
        checkboxGroupInput(paste0("reverse_", sc), NULL,
                           choices = items, selected = items, inline = TRUE),
        tags$small(class = "hint",
          "Checked items will be reversed (min + max - x) when you click Confirm Scales.")
      )
    })
    tagList(
      div(class = "alert alert-warning",
          tags$b("Reverse coding check:"),
          " Items flagged by R/r suffix in name or negative mean inter-item correlation."),
      tagList(boxes), hr()
    )
  })

  # ── Unified LV accordion ─────────────────────────────────────────────────────
  output$lv_accordion_ui <- renderUI({
    sg     <- scale_groups_r()
    custom <- rv$custom_lvs
    if (length(sg) == 0 && length(custom) == 0)
      return(p("Upload data first. No detectable scale prefixes found."))

    hidden   <- rv$hidden_vars
    expanded <- rv$lv_expanded

    active_prefixes <- names(sg)[!names(sg) %in% hidden]
    hidden_prefixes <- names(sg)[ names(sg) %in% hidden]

    make_active_card <- function(i, prefix) {
      items       <- sg[[prefix]]
      is_expanded <- prefix %in% expanded
      safe_id     <- make.names(prefix)
      toggle_id   <- paste0("lv_toggle_", safe_id)
      hide_id     <- paste0("hide_var_",  safe_id)

      other_items <- unique(unlist(sg[names(sg) != prefix]))
      avail_extra <- setdiff(names(rv$df %||% list()), c(items, other_items))

      header <- fluidRow(
        column(10,
          actionButton(toggle_id,
            label = paste0(if (is_expanded) "▼ " else "► ", prefix,
                           " — ", length(items), " items"),
            class = "btn-link",
            style = "font-weight:bold; font-size:13px; padding:0; text-align:left; color:#1a237e;"
          )
        ),
        column(2,
          div(style = "text-align:right;",
            actionButton(hide_id, "Hide", class = "btn-xs btn-default")
          )
        )
      )

      body <- if (is_expanded) {
        tagList(
          textInput(paste0("lv_name_", i), "LV name:", value = prefix),
          checkboxGroupInput(paste0("lv_items_", i), "Items to include:",
                             choices = items, selected = items, inline = TRUE),
          if (length(avail_extra) > 0) {
            tagList(
              checkboxInput(paste0("lv_add_items_open_", safe_id),
                            "+ Add more items from dataset", FALSE),
              conditionalPanel(
                condition = sprintf("input['lv_add_items_open_%s'] == true", safe_id),
                checkboxGroupInput(paste0("lv_extra_items_", safe_id),
                                   "Dataset columns not in any scale:",
                                   choices = avail_extra, inline = TRUE)
              )
            )
          } else NULL,
          checkboxInput(paste0("lv_include_", i), "Include this scale", TRUE),
          checkboxInput(paste0("lv_multi_", i),
                        "✓ This scale has multiple sub-factors", FALSE),
          conditionalPanel(
            condition = sprintf("input['lv_multi_%d'] == true", i),
            helpText("One sub-factor per line:  SubfactorName: item1, item2, item3"),
            textAreaInput(paste0("lv_subfactors_", i), NULL, rows = 3, width = "100%",
              value = paste0(prefix, "_F1: ",
                             paste(head(items, ceiling(length(items)/2)), collapse = ", "),
                             "\n", prefix, "_F2: ",
                             paste(tail(items, floor(length(items)/2)), collapse = ", "))
            )
          )
        )
      } else NULL

      div(class = "result-card", style = "margin-bottom:6px;", header, body)
    }

    make_hidden_card <- function(prefix) {
      items   <- sg[[prefix]]
      safe_id <- make.names(prefix)
      show_id <- paste0("show_var_", safe_id)
      div(style = "opacity:0.55; margin-bottom:4px;", class = "result-card",
        fluidRow(
          column(10,
            tags$s(tags$b(prefix)),
            tags$small(class = "hint",
                       paste0(" (", length(items), " items) — hidden"))
          ),
          column(2,
            div(style = "text-align:right;",
              actionButton(show_id, "Show", class = "btn-xs btn-info")
            )
          )
        )
      )
    }

    active_cards <- lapply(seq_along(active_prefixes), function(k) {
      prefix <- active_prefixes[k]
      i      <- which(names(sg) == prefix)
      make_active_card(i, prefix)
    })

    hidden_section <- if (length(hidden_prefixes) > 0) {
      tagList(
        hr(),
        h6(paste0("Hidden scales (", length(hidden_prefixes),
                  ") — click Show to restore:")),
        tagList(lapply(hidden_prefixes, make_hidden_card))
      )
    } else NULL

    custom_cards <- lapply(names(custom), function(nm) {
      items   <- custom[[nm]]
      safe_id <- make.names(nm)
      div(class = "result-card", style = "margin-bottom:6px; background:#eef1fb; border-left:4px solid #3949ab;",
        fluidRow(
          column(10,
            tags$b(style = "color:#1a237e;", nm),
            tags$small(class = "hint", sprintf(" — %d items (custom, manually added)", length(items)))
          ),
          column(2,
            div(style = "text-align:right;",
              actionButton(paste0("remove_custom_lv_", safe_id), "Remove", class = "btn-xs btn-danger")
            )
          )
        ),
        tags$small(style = "color:#555;", paste(items, collapse = ", "))
      )
    })
    custom_section <- if (length(custom_cards) > 0) {
      tagList(h6("Custom latent variables (manually added):"), tagList(custom_cards), hr())
    } else NULL

    tagList(
      h5("Scale configuration"),
      custom_section,
      tagList(active_cards),
      hidden_section
    )
  })

  observeEvent(input$confirm_scales_btn, {
    sg <- scale_groups_r()
    if (length(sg) == 0 && length(rv$custom_lvs) == 0) {
      showNotification("No scales detected.", type = "warning"); return()
    }

    # Always start from the original data so repeated confirms don't double-reverse
    df <- rv$df_original %||% rv$df
    reversed <- character(0)
    for (prefix in names(sg)) {
      to_rev <- input[[paste0("reverse_", prefix)]]
      for (col in to_rev) if (col %in% names(df)) {
        df[[col]] <- reverse_item(df[[col]])
        reversed  <- c(reversed, col)
      }
    }
    rv$df <- df
    rv$reversed_items <- reversed

    lv_new <- list(); lv_parents <- list()
    for (i in seq_along(sg)) {
      prefix   <- names(sg)[i]
      # Hidden scales are treated as excluded, same as unchecking Include
      included <- isTRUE(input[[paste0("lv_include_", i)]]) && !prefix %in% rv$hidden_vars
      if (!included) next
      items_sel <- input[[paste0("lv_items_", i)]] %||% character(0)
      multi     <- isTRUE(input[[paste0("lv_multi_", i)]])
      if (multi) {
        raw_text <- input[[paste0("lv_subfactors_", i)]] %||% ""
        for (line in strsplit(raw_text, "\n")[[1]]) {
          parts <- strsplit(trimws(line), "\\s*:\\s*")[[1]]
          if (length(parts) == 2) {
            sf_name  <- trimws(parts[1])
            sf_items <- Filter(function(x) nchar(x) > 0,
                               trimws(strsplit(parts[2], "\\s*,\\s*")[[1]]))
            sf_items <- sf_items[sf_items %in% names(df)]
            if (nchar(sf_name) > 0 && length(sf_items) >= 2) {
              lv_new[[sf_name]]     <- sf_items
              lv_parents[[sf_name]] <- prefix
            }
          }
        }
      } else {
        lv_name <- trimws(input[[paste0("lv_name_", i)]]) %||% prefix
        if (nchar(lv_name) == 0) lv_name <- prefix
        if (length(items_sel) >= 2) lv_new[[lv_name]] <- items_sel
      }
    }

    # Merge in manually-added custom latent variables so they survive re-confirmation
    # instead of being wiped out by the rebuild above (which only covers auto-detected
    # column-prefix scale groups).
    for (nm in names(rv$custom_lvs)) {
      items <- rv$custom_lvs[[nm]]
      items <- items[items %in% names(df)]
      if (length(items) >= 2) lv_new[[nm]] <- items
    }

    if (length(lv_new) == 0) {
      showNotification("No valid scales defined.", type = "warning"); return()
    }
    rv$latent_vars   <- lv_new
    rv$lv_parents    <- lv_parents
    rv$factor_fits   <- list()
    rv$factor_extras <- list()
    rv$cfa_fit       <- NULL
    showNotification(sprintf("%d latent variable(s) confirmed. Click 'Calculate Reliability' or proceed to next step.", length(lv_new)), type = "message")
  })

  observeEvent(input$calc_reliability_btn, {
    req(rv$latent_vars, rv$df)
    if (length(rv$latent_vars) == 0) {
      showNotification("Confirm scales first before calculating reliability.", type = "warning"); return()
    }
    rel_method <- input$reliability_type %||% "both"
    withProgress(message = "Calculating reliability...", value = 0.5, {
      rv$reliability_results <- run_reliability(rv$df, rv$latent_vars, rel_method)
    })
    session$sendCustomMessage("scrollTop", list())
    showNotification("Reliability calculated. Results shown below.", type = "message")
  })

  observeEvent(input$goto_totals_btn, {
    updateTabsetPanel(session, "scales_tabs", selected = "tab_scales_totals")
    session$sendCustomMessage("scrollTop", list())
  })
  observeEvent(input$goto_cfa_from_scales_btn, { nav_and_scroll("tab_cfa") })

  output$reliability_results_ui <- renderUI({
    req(rv$reliability_results)
    tagList(hr(), h6("Reliability results"), DTOutput("reliability_table_inline"))
  })

  output$reliability_table_inline <- renderDT({
    req(rv$reliability_results)
    res <- rv$reliability_results
    if (!is.null(res$Error)) return(datatable(data.frame(Message = res$Error[1])))
    display <- data.frame(
      Factor   = res$Factor,
      N        = res$N_Items,
      Alpha    = ifelse(is.na(res$Alpha), "—", sprintf("%.3f", res$Alpha)),
      `95% CI` = res$Alpha_95_CI,
      Rating_a = sapply(res$Alpha, interpret_reliability),
      Omega    = ifelse(is.na(res$Omega), "—", sprintf("%.3f", res$Omega)),
      Rating_w = sapply(res$Omega, interpret_reliability),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    datatable(add_row_order(display),
              options = list(dom = "t", pageLength = 30, order = list(list(0, "asc"))),
              rownames = FALSE)
  })

  # Feature 1: Custom LV items selector
  output$custom_lv_items_ui <- renderUI({
    req(rv$df)
    checkboxGroupInput("custom_lv_items", "Items:", choices = names(rv$df), inline = FALSE)
  })

  observeEvent(input$add_custom_lv_btn, {
    nm    <- trimws(input$custom_lv_name %||% "")
    items <- input$custom_lv_items
    if (!nzchar(nm)) { showNotification("Enter a factor name.", type = "warning"); return() }
    if (is.null(items) || length(items) < 2) {
      showNotification("Select at least 2 items.", type = "warning"); return()
    }
    if (nm %in% names(scale_groups_r())) {
      showNotification("That name matches an auto-detected scale prefix. Choose a different name.",
                        type = "warning")
      return()
    }
    # Track separately (survives 'Confirm Scales') and reflect immediately in latent_vars.
    rv$custom_lvs[[nm]]  <- items
    rv$latent_vars[[nm]] <- items
    showNotification(paste("Added custom LV:", nm), type = "message")
  })

  # Remove a custom LV (button rendered inside the accordion, see lv_accordion_ui)
  observe({
    custom <- rv$custom_lvs
    for (nm in names(custom)) {
      local({
        lv_name <- nm
        safe_id <- make.names(lv_name)
        observeEvent(input[[paste0("remove_custom_lv_", safe_id)]], {
          rv$custom_lvs[[lv_name]]  <- NULL
          rv$latent_vars[[lv_name]] <- NULL
          showNotification(paste("Removed custom LV:", lv_name), type = "message")
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
      })
    }
  })

  # Accordion toggle / hide / show observers (driven by scale_groups_r)
  observe({
    sg <- scale_groups_r()
    for (prefix in names(sg)) {
      local({
        pfx     <- prefix
        safe_id <- make.names(pfx)
        tid     <- paste0("lv_toggle_", safe_id)
        hid     <- paste0("hide_var_",  safe_id)
        sid     <- paste0("show_var_",  safe_id)
        observeEvent(input[[tid]], {
          if (pfx %in% rv$lv_expanded)
            rv$lv_expanded <- setdiff(rv$lv_expanded, pfx)
          else
            rv$lv_expanded <- c(rv$lv_expanded, pfx)
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
        observeEvent(input[[hid]], {
          rv$hidden_vars <- unique(c(rv$hidden_vars, pfx))
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
        observeEvent(input[[sid]], {
          rv$hidden_vars <- setdiff(rv$hidden_vars, pfx)
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
      })
    }
  })

  # When extra items are selected, append them to the main items checkgroup
  observe({
    sg <- scale_groups_r()
    for (prefix in names(sg)) {
      local({
        pfx      <- prefix
        i_local  <- which(names(sg) == pfx)
        safe_id  <- make.names(pfx)
        extra_id <- paste0("lv_extra_items_", safe_id)
        items_id <- paste0("lv_items_", i_local)
        observeEvent(input[[extra_id]], {
          extra <- input[[extra_id]]
          if (length(extra) == 0) return()
          current  <- input[[items_id]] %||% sg[[pfx]]
          all_chk  <- union(sg[[pfx]], extra)
          selected <- union(current, extra)
          updateCheckboxGroupInput(session, items_id,
            choices  = all_chk,
            selected = selected,
            inline   = TRUE)
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
      })
    }
  })

  # ── Tab 2: Compute Totals ─────────────────────────────────────────────────

  output$totals_lv_list_ui <- renderUI({
    req(rv$latent_vars)
    nms <- names(rv$latent_vars)
    if (length(nms) == 0) return(p(class = "hint", "No latent variables defined yet."))
    tags$ul(lapply(nms, function(nm) {
      tags$li(sprintf("%s (%d items)", nm, length(rv$latent_vars[[nm]])))
    }))
  })

  observeEvent(input$compute_totals_btn, {
    req(rv$df, rv$latent_vars)
    type <- input$totals_type %||% "mean"
    result <- compute_scale_totals(rv$df, rv$latent_vars, type)
    rv$df <- result$df
    rv$totals_added <- result$added
    showNotification(
      sprintf("Added %d column(s): %s", length(result$added),
              paste(result$added, collapse = ", ")),
      type = "message", duration = 8
    )
  })

  output$totals_preview_table <- renderDT({
    req(rv$df, length(rv$totals_added) > 0)
    cols <- rv$totals_added[rv$totals_added %in% names(rv$df)]
    if (length(cols) == 0) return(datatable(data.frame(Info = "No totals computed yet.")))
    preview <- head(rv$df[, cols, drop = FALSE], 50)
    datatable(preview, options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE)
  })

  output$download_totals_btn <- downloadHandler(
    filename = function() paste0("sempathy_data_totals_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content  = function(file) {
      req(rv$df)
      write.csv(rv$df, file, row.names = FALSE)
    }
  )

  # ── Tab 2: Descriptives ───────────────────────────────────────────────────

  output$desc_var_select_ui <- renderUI({
    req(rv$df)
    all_num  <- names(rv$df)[sapply(rv$df, is.numeric)]
    tot_cols <- character(0)
    if (length(rv$totals_added) > 0)
      tot_cols <- rv$totals_added[rv$totals_added %in% all_num]

    lv_items <- character(0)
    if (length(rv$latent_vars) > 0) {
      lv_items <- unique(unlist(rv$latent_vars, use.names = FALSE))
      lv_items <- lv_items[lv_items %in% all_num]
    }
    other_num <- setdiff(all_num, c(tot_cols, lv_items))

    # Build flat named vector (more reliable than nested list in all Shiny versions)
    make_group <- function(label, vars) {
      if (length(vars) == 0) return(character(0))
      setNames(vars, paste0("[", label, "] ", vars))
    }
    flat_choices <- c(
      make_group("Scale total", tot_cols),
      make_group("Other", other_num),
      make_group("Scale item", lv_items)
    )
    if (length(flat_choices) == 0) {
      return(p(class = "hint", "No numeric variables found. Upload data and compute totals first."))
    }

    selected_default <- if (length(tot_cols) > 0) tot_cols
                        else head(unname(flat_choices), min(8, length(flat_choices)))

    tagList(
      checkboxGroupInput("desc_vars", NULL, choices = flat_choices,
                         selected = selected_default),
      fluidRow(
        column(6, actionButton("desc_sel_all_btn",  "Select all",  class = "btn-xs btn-default btn-block")),
        column(6, actionButton("desc_desel_all_btn","Deselect all",class = "btn-xs btn-default btn-block"))
      )
    )
  })

  observeEvent(input$desc_sel_all_btn, {
    req(rv$df)
    all_num <- names(rv$df)[sapply(rv$df, is.numeric)]
    updateCheckboxGroupInput(session, "desc_vars", selected = all_num)
  })
  observeEvent(input$desc_desel_all_btn, {
    updateCheckboxGroupInput(session, "desc_vars", selected = character(0))
  })

  observeEvent(input$run_desc_btn, {
    req(rv$df)
    vars <- input$desc_vars
    if (is.null(vars) || length(vars) == 0) {
      showNotification("Select at least one variable.", type = "warning"); return()
    }
    withProgress(message = "Computing descriptive statistics...", value = 0.3, {
      rv$desc_result     <- get_descriptive_stats(rv$df, vars)
      setProgress(0.5)
      rv$pearson_result  <- get_correlations(rv$df, vars, "pearson")
      setProgress(0.7)
      rv$spearman_result <- get_correlations(rv$df, vars, "spearman")
      setProgress(0.85)
      rv$normality_result <- run_normality_tests(rv$df, vars)
      setProgress(1.0)
    })
    showNotification("Descriptive analyses complete.", type = "message")
  })

  output$desc_stats_table <- renderDT({
    req(rv$desc_result)
    if (nrow(rv$desc_result) == 0) return(datatable(data.frame(Info = "No data.")))
    datatable(rv$desc_result, options = list(scrollX = TRUE, dom = "t", pageLength = 30),
              rownames = FALSE) |>
      formatStyle("Skew_flag",
        backgroundColor = styleEqual(c("Flag", "OK", "—"),
                                     c("#fff3e0", "#e8f5e9", "#ffffff"))) |>
      formatStyle("Kurt_flag",
        backgroundColor = styleEqual(c("Severe", "Moderate", "OK", "—"),
                                     c("#ffebee", "#fff3e0", "#e8f5e9", "#ffffff")))
  })

  # Helper to render a correlation matrix as a DT with color
  render_cor_table <- function(cor_result) {
    if (is.null(cor_result) || is.null(cor_result$r)) {
      return(datatable(data.frame(Info = "Run descriptive analyses first.")))
    }
    r   <- cor_result$r
    p   <- cor_result$p
    n   <- nrow(r)
    nms <- rownames(r)
    # Build display: upper triangle shows "r [sig]", diagonal is "—", lower blank
    display <- as.data.frame(matrix("", nrow = n, ncol = n + 1,
                                    dimnames = list(NULL, c("Variable", nms))))
    display[, "Variable"] <- nms
    for (i in seq_len(n)) {
      for (j in seq_len(n)) {
        if (i == j) {
          display[i, j + 1] <- "—"
        } else if (j > i) {
          r_val <- r[i, j]
          p_val <- if (!is.null(p)) p[i, j] else NA
          sig   <- if (!is.na(p_val)) {
            if      (p_val < .001) "***"
            else if (p_val < .01)  "**"
            else if (p_val < .05)  "*"
            else                   ""
          } else ""
          # APA: no leading zero
          r_str <- sub("^0\\.", ".", sub("^-0\\.", "-.", sprintf("%.2f", r_val)))
          display[i, j + 1] <- paste0(r_str, sig)
        }
      }
    }
    datatable(display, options = list(scrollX = TRUE, dom = "t", pageLength = 30),
              rownames = FALSE)
  }

  output$pearson_cor_table  <- renderDT({ render_cor_table(rv$pearson_result)  })
  output$spearman_cor_table <- renderDT({ render_cor_table(rv$spearman_result) })

  output$normality_table <- renderDT({
    req(rv$normality_result)
    if (nrow(rv$normality_result) == 0) return(datatable(data.frame(Info = "No data.")))
    datatable(rv$normality_result, options = list(scrollX = TRUE, dom = "t", pageLength = 30),
              rownames = FALSE) |>
      formatStyle("SW_sig",
        color = styleEqual(c("Yes", "No", "—"), c("#c62828", "#1b5e20", "#aaaaaa")),
        fontWeight = "bold") |>
      formatStyle("AD_sig",
        color = styleEqual(c("Yes", "No", "—"), c("#c62828", "#1b5e20", "#aaaaaa")),
        fontWeight = "bold") |>
      formatStyle("KS_sig",
        color = styleEqual(c("Yes", "No", "—"), c("#c62828", "#1b5e20", "#aaaaaa")),
        fontWeight = "bold") |>
      # SK_Normal / Z_sig are phrased as "is it normal?", so the color mapping is
      # inverted relative to the *_sig columns above ("is the test significant?").
      formatStyle("SK_Normal",
        color = styleEqual(c("Yes", "No", "—"), c("#1b5e20", "#c62828", "#aaaaaa")),
        fontWeight = "bold") |>
      formatStyle("Z_sig",
        color = styleEqual(c("Yes", "No", "—"), c("#1b5e20", "#c62828", "#aaaaaa")),
        fontWeight = "bold")
  })

  # ── Directional correlation tables ───────────────────────────────────────────
  render_dir_cor_table <- function(cor_result, mode) {
    if (is.null(cor_result) || is.null(cor_result$r))
      return(datatable(data.frame(Info = "Run descriptive analyses first.")))
    r   <- cor_result$r
    p   <- cor_result$p
    n   <- nrow(r)
    nms <- rownames(r)
    display <- as.data.frame(matrix("", n, n + 1,
                                    dimnames = list(NULL, c("Variable", nms))))
    display[, "Variable"] <- nms

    # APA r format: no leading zero, negative sign only for negative values
    apa_r <- function(v) {
      if (is.na(v)) return("—")
      s <- sub("^0\\.", ".", sub("^-0\\.", "-.", sprintf("%.2f", v)))
      s
    }

    for (i in seq_len(n)) {
      for (j in seq_len(n)) {
        if (i == j) { display[i, j + 1] <- "—"; next }
        if (j <= i) next   # upper triangle only
        r_val <- r[i, j]
        p_two <- if (!is.null(p)) p[i, j] else NA

        # One-tailed p depends on mode and observed sign
        p_one <- if (is.na(p_two) || is.na(r_val)) {
          NA
        } else if (mode == "auto") {
          p_two / 2   # test in the observed direction
        } else if (mode == "positive") {
          if (r_val > 0) p_two / 2 else 1 - p_two / 2
        } else {  # negative
          if (r_val < 0) p_two / 2 else 1 - p_two / 2
        }

        sig <- if (!is.na(p_one)) {
          if      (p_one < .001) "***"
          else if (p_one < .01)  "**"
          else if (p_one < .05)  "*"
          else                   ""
        } else ""

        # Coefficient unchanged; stars appended after value
        display[i, j + 1] <- paste0(apa_r(r_val), sig)
      }
    }
    datatable(display, options = list(scrollX = TRUE, dom = "t", pageLength = 30),
              rownames = FALSE)
  }

  output$pearson_dir_table <- renderDT({
    req(rv$pearson_result, rv$pearson_result$r)
    render_dir_cor_table(rv$pearson_result, input$cor_dir_mode %||% "auto")
  })
  output$spearman_dir_table <- renderDT({
    req(rv$spearman_result, rv$spearman_result$r)
    render_dir_cor_table(rv$spearman_result, input$cor_dir_mode %||% "auto")
  })

  # ── Tab 3 ─────────────────────────────────────────────────────────────────

  output$hof_indicators_new_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput("hof_indicators_new", "First-order factors under HOF:",
                       choices = names(rv$latent_vars), selected = NULL)
  })

  observeEvent(input$add_hof_btn, {
    nm   <- trimws(input$hof_name_new %||% "")
    inds <- input$hof_indicators_new %||% character(0)
    if (!nzchar(nm)) { showNotification("Enter HOF name.", type = "warning"); return() }
    if (length(inds) < 2) { showNotification("Select >= 2 indicators.", type = "warning"); return() }
    rv$hof_definitions <- Filter(function(h) h$name != nm, rv$hof_definitions)
    rv$hof_definitions <- c(rv$hof_definitions, list(list(name = nm, indicators = inds)))
    showNotification(paste("HOF added:", nm), type = "message")
  })

  output$hof_list_ui <- renderUI({
    hofs <- rv$hof_definitions
    if (length(hofs) == 0) return(p(class = "hint", "No HOFs defined yet."))
    tagList(lapply(seq_along(hofs), function(i) {
      h <- hofs[[i]]
      div(class = "result-card",
        fluidRow(
          column(8, tags$b(h$name), ": ",
                 tags$small(paste(h$indicators, collapse = " + "))),
          column(4, actionButton(paste0("remove_hof_", i), "Remove",
                                 class = "btn-xs btn-danger"))
        )
      )
    }))
  })

  observe({
    hofs <- rv$hof_definitions
    for (i in seq_along(hofs)) {
      local({
        idx <- i
        observeEvent(input[[paste0("remove_hof_", idx)]], {
          rv$hof_definitions <- rv$hof_definitions[-idx]
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
      })
    }
  })

  output$combine_scales_from_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput("combine_from", "Scales to merge:", names(rv$latent_vars), inline = TRUE)
  })

  observeEvent(input$combine_scales_btn, {
    from <- input$combine_from; nm <- trimws(input$combined_factor_name)
    if (length(from) < 2 || nchar(nm) == 0) {
      showNotification("Select >= 2 scales and provide a name.", type = "warning"); return()
    }
    merged <- unique(unlist(rv$latent_vars[from]))
    lv     <- rv$latent_vars[!names(rv$latent_vars) %in% from]
    lv[[nm]] <- merged
    rv$latent_vars <- lv
    # If any merged-away scale was a manually-added custom LV, drop it from custom_lvs
    # too (and register the merged result there if it's not an auto-detected prefix)
    # so a later 'Confirm Scales' doesn't resurrect the old, now-merged-away variable.
    for (old_nm in from) rv$custom_lvs[[old_nm]] <- NULL
    if (!nm %in% names(scale_groups_r())) rv$custom_lvs[[nm]] <- merged
    showNotification(paste("Merged into", nm), type = "message")
  })

  output$per_factor_select_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("per_factor_choice", NULL, choices = names(rv$latent_vars))
  })

  output$per_factor_corr_ui <- renderUI({
    fac <- input$per_factor_choice
    req(fac)
    safe_id <- make.names(fac)
    cur     <- rv$factor_corr_settings[[fac]] %||% "correlated"
    other_factors <- setdiff(names(rv$latent_vars), fac)
    dont_correlate <- intersect(rv$factor_pair_settings[[fac]] %||% character(0), other_factors)
    correlate_with_default <- setdiff(other_factors, dont_correlate)

    tagList(
      radioButtons(paste0("fcorr_", safe_id),
        label = NULL,
        choices = c("Correlated (default)" = "correlated",
                    "Orthogonal to ALL other factors" = "orthogonal"),
        selected = cur, inline = TRUE),
      conditionalPanel(
        condition = sprintf("input['fcorr_%s'] == 'correlated'", safe_id),
        if (length(other_factors) > 0) tagList(
          tags$small(class = "hint",
            "Fine-tune: uncheck any factor this one should NOT correlate with — that pair will be",
            " constrained to 0 (unchecking on either factor's panel is enough)."),
          checkboxGroupInput(paste0("fcorr_pairs_", safe_id), NULL,
                             choices = other_factors, selected = correlate_with_default, inline = TRUE)
        ) else tags$small(class = "hint", "No other factors defined yet.")
      ),
      actionButton("save_factor_corr_btn", "Save correlation settings", class = "btn-xs btn-default"),
      tags$p(class = "hint", style = "margin-top:4px;",
        "Only applies when the global Factor structure (Configure tab) is not set to 'Orthogonal' —",
        " that setting forces every factor orthogonal regardless of settings here.")
    )
  })

  observeEvent(input$save_factor_corr_btn, {
    fac <- input$per_factor_choice
    req(fac)
    safe_id <- make.names(fac)
    val <- input[[paste0("fcorr_", safe_id)]] %||% "correlated"
    rv$factor_corr_settings[[fac]] <- val

    if (val == "correlated") {
      other_factors  <- setdiff(names(rv$latent_vars), fac)
      checked        <- input[[paste0("fcorr_pairs_", safe_id)]] %||% character(0)
      dont_correlate <- setdiff(other_factors, checked)
      if (length(dont_correlate) > 0) rv$factor_pair_settings[[fac]] <- dont_correlate
      else rv$factor_pair_settings[[fac]] <- NULL
    } else {
      # Blanket orthogonal already covers every pair for this factor.
      rv$factor_pair_settings[[fac]] <- NULL
    }
    showNotification(paste(fac, "correlation settings saved."), type = "message")
  })

  output$remove_item_ui <- renderUI({
    fac <- input$per_factor_choice; req(fac)
    items   <- rv$latent_vars[[fac]]
    removed <- rv$removed_items[[fac]] %||% character(0)
    tagList(
      if (length(items) > 2) tagList(
        h6("Remove item:"),
        selectInput("remove_item_choice", NULL, choices = items),
        actionButton("remove_item_btn", "Remove & Refit", class = "btn-danger btn-sm btn-block")
      ) else tags$small(class = "hint", "Need > 2 items to allow removal."),
      if (length(removed) > 0) tagList(
        br(),
        h6("Re-add removed item:"),
        selectInput("readd_item_choice", NULL, choices = removed),
        actionButton("readd_item_btn", "Re-add & Refit", class = "btn-warning btn-sm btn-block")
      )
    )
  })

  observeEvent(input$readd_item_btn, {
    fac  <- input$per_factor_choice; req(fac)
    item <- input$readd_item_choice; req(item)
    rv$removed_items[[fac]] <- setdiff(rv$removed_items[[fac]] %||% character(0), item)
    rv$latent_vars[[fac]]   <- c(rv$latent_vars[[fac]], item)
    if (fac %in% names(rv$custom_lvs)) rv$custom_lvs[[fac]] <- rv$latent_vars[[fac]]
    items <- rv$latent_vars[[fac]]
    extra <- rv$factor_extras[[fac]] %||% character(0)
    mdl   <- paste(c(paste0(fac, " =~ ", paste(items, collapse = " + ")), extra), collapse = "\n")
    result <- fit_cfa(mdl, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice,
                      isTRUE(input$factor_structure == "orthogonal"))
    rv$factor_fits[[fac]] <- if (is_lav(result)) list(fit = result, model = mdl)
                             else list(error = result$error)
    showNotification(paste("Re-added", item, "to", fac), type = "message")
  })

  observeEvent(input$remove_item_btn, {
    fac  <- input$per_factor_choice; req(fac)
    item <- input$remove_item_choice; req(item)
    cur  <- rv$latent_vars[[fac]]
    if (length(cur) <= 2) {
      showNotification("Cannot remove: factor needs at least 2 items.", type = "warning"); return()
    }
    rv$removed_items[[fac]] <- c(rv$removed_items[[fac]] %||% character(0), item)
    rv$latent_vars[[fac]] <- setdiff(cur, item)
    if (fac %in% names(rv$custom_lvs)) rv$custom_lvs[[fac]] <- rv$latent_vars[[fac]]
    extra <- rv$factor_extras[[fac]] %||% character(0)
    extra <- extra[!grepl(paste0("\\b", item, "\\b"), extra)]
    rv$factor_extras[[fac]] <- extra
    items <- rv$latent_vars[[fac]]
    mdl   <- paste(c(paste0(fac, " =~ ", paste(items, collapse = " + ")), extra), collapse = "\n")
    result <- fit_cfa(mdl, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice,
                      isTRUE(input$factor_structure == "orthogonal"))
    rv$factor_fits[[fac]] <- if (is_lav(result)) list(fit = result, model = mdl)
                             else list(error = result$error)
    showNotification(paste("Removed", item, "and refitted", fac), type = "message")
  })

  observeEvent(input$fit_per_factor_btn, {
    req(rv$df, rv$latent_vars, input$per_factor_choice)
    fac   <- input$per_factor_choice
    items <- rv$latent_vars[[fac]]
    extra <- rv$factor_extras[[fac]] %||% character(0)
    mdl   <- paste(c(paste0(fac, " =~ ", paste(items, collapse = " + ")), extra), collapse = "\n")
    est   <- input$estimator_choice %||% "WLSMV"
    miss  <- input$missing_choice   %||% "pairwise"
    orth  <- isTRUE(input$factor_structure == "orthogonal")
    rv$estimator <- est; rv$missing_choice <- miss
    result <- fit_cfa(mdl, rv$df, rv$ordinal_cols, est, miss, orth)
    rv$factor_fits[[fac]] <- if (is_lav(result)) list(fit = result, model = mdl)
                             else list(error = result$error)
  })

  output$per_factor_fit_ui <- renderUI({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data))        return(p(class = "hint", "Click 'Fit This Factor' above."))
    if (!is.null(fi_data$error)) return(div(class = "alert alert-danger", fi_data$error))
    fit_row_ui(get_fit_indices(fi_data$fit), fac)
  })

  output$per_factor_loadings_table <- renderDT({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data) || !is.null(fi_data$error)) return(datatable(data.frame()))
    ld <- get_factor_loadings(fi_data$fit)
    if (is.null(ld)) return(datatable(data.frame()))
    datatable(add_row_order(ld),
              options = list(dom = "t", pageLength = 30,
                             order = list(list(0, "asc"))),
              rownames = FALSE) |>
      formatStyle("Strength",
        color = styleEqual(c("Strong","Moderate","Weak"), c("#1b5e20","#e65100","#b71c1c")),
        fontWeight = "bold") |>
      style_sig("Sig")
  })

  output$per_factor_rel_table <- renderDT({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data) || !is.null(fi_data$error))
      return(datatable(data.frame(Note = "Fit this factor first."), options = list(dom = "t"), rownames = FALSE))
    res <- get_model_implied_reliability(fi_data$fit)
    if (!is.null(res$error))
      return(datatable(data.frame(Note = res$error), options = list(dom = "t"), rownames = FALSE))
    datatable(res, options = list(dom = "t", pageLength = 10), rownames = FALSE)
  })

  output$per_factor_mi_table <- renderDT({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data) || !is.null(fi_data$error)) return(datatable(data.frame()))
    lv_single <- list(); lv_single[[fac]] <- rv$latent_vars[[fac]]
    mi <- get_within_factor_mi(fi_data$fit, lv_single, rv$factor_extras[[fac]] %||% character(0))
    if (is.null(mi)) return(datatable(data.frame(Info = "No MI > threshold.")))
    dt_with_order(mi)
  })

  output$per_factor_mi_carry_ui <- renderUI({
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data) || !is.null(fi_data$error)) return(NULL)
    lv_single <- list(); lv_single[[fac]] <- rv$latent_vars[[fac]]
    mi <- get_within_factor_mi(fi_data$fit, lv_single, rv$factor_extras[[fac]] %||% character(0))
    if (is.null(mi)) return(NULL)
    actionButton("add_top_per_factor_mi",
                 paste("Add top MI:", mi$Parameter[1]),
                 class = "btn-warning btn-sm btn-block")
  })

  observeEvent(input$add_top_per_factor_mi, {
    fac <- input$per_factor_choice; req(fac)
    fi_data <- rv$factor_fits[[fac]]
    if (is.null(fi_data) || !is.null(fi_data$error)) return()
    lv_single <- list(); lv_single[[fac]] <- rv$latent_vars[[fac]]
    mi <- get_within_factor_mi(fi_data$fit, lv_single, rv$factor_extras[[fac]] %||% character(0))
    if (is.null(mi)) return()
    new_p <- mi$Parameter[1]
    rv$factor_extras[[fac]] <- c(rv$factor_extras[[fac]] %||% character(0), new_p)
    items  <- rv$latent_vars[[fac]]
    mdl    <- paste(c(paste0(fac, " =~ ", paste(items, collapse = " + ")),
                      rv$factor_extras[[fac]]), collapse = "\n")
    result <- fit_cfa(mdl, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice,
                      isTRUE(input$factor_structure == "orthogonal"))
    rv$factor_fits[[fac]] <- if (is_lav(result)) list(fit = result, model = mdl)
                             else list(error = result$error)
  })

  output$factor_overview_table <- renderDT({
    req(rv$latent_vars)
    rows <- lapply(names(rv$latent_vars), function(nm) {
      fi_data <- rv$factor_fits[[nm]]
      if (!is.null(fi_data) && is.null(fi_data$error)) {
        fi <- get_fit_indices(fi_data$fit)
        data.frame(Factor = nm, Items = length(rv$latent_vars[[nm]]),
                   CFI = round(fi$cfi, 3), RMSEA = round(fi$rmsea, 3),
                   Status = evaluate_fit(fi),
                   MIs = length(rv$factor_extras[[nm]] %||% character(0)),
                   stringsAsFactors = FALSE)
      } else {
        data.frame(Factor = nm, Items = length(rv$latent_vars[[nm]]),
                   CFI = NA, RMSEA = NA, Status = "Not fitted", MIs = 0L,
                   stringsAsFactors = FALSE)
      }
    })
    dt_with_order(do.call(rbind, rows))
  })

  observeEvent(input$carry_to_joint_btn, {
    req(rv$latent_vars)
    rv$estimator      <- input$estimator_choice %||% "WLSMV"
    rv$missing_choice <- input$missing_choice   %||% "pairwise"
    rv$orthogonal     <- isTRUE(input$factor_structure == "orthogonal")
    rv$higher_order   <- isTRUE(input$factor_structure == "higher_order")
    rv$cfa_extra      <- unlist(rv$factor_extras, use.names = FALSE) %||% character(0)
    mdl <- build_model_string(rv$latent_vars, rv$cfa_extra)
    for (hof_def in rv$hof_definitions) {
      mdl <- paste0(mdl, "\n", hof_def$name, " =~ ",
                    paste(hof_def$indicators, collapse = " + "))
    }
    # Feature 3: blanket + pairwise orthogonal constraints for per-factor settings
    orth_pairs <- get_orthogonal_pairs(names(rv$latent_vars), rv$factor_corr_settings,
                                       rv$factor_pair_settings)
    orth_lines <- build_orthogonal_lines(orth_pairs)
    if (length(orth_lines) > 0) mdl <- paste(c(mdl, orth_lines), collapse = "\n")
    rv$cfa_model <- mdl
    updateTextAreaInput(session, "cfa_syntax_edit", value = mdl)
    updateTabsetPanel(session, "cfa_phase_tabs", selected = "cfa_joint")
    showNotification("Modifications carried to joint model.", type = "message")
  })

  observeEvent(input$sync_cfa_syntax_btn, {
    req(rv$latent_vars)
    mdl <- build_model_string(rv$latent_vars, rv$cfa_extra)
    for (hof_def in rv$hof_definitions) {
      mdl <- paste0(mdl, "\n", hof_def$name, " =~ ",
                    paste(hof_def$indicators, collapse = " + "))
    }
    # Feature 3: blanket + pairwise orthogonal constraints for per-factor settings
    orth_pairs <- get_orthogonal_pairs(names(rv$latent_vars), rv$factor_corr_settings,
                                       rv$factor_pair_settings)
    orth_lines <- build_orthogonal_lines(orth_pairs)
    if (length(orth_lines) > 0) mdl <- paste(c(mdl, orth_lines), collapse = "\n")
    rv$cfa_model <- mdl
    updateTextAreaInput(session, "cfa_syntax_edit", value = mdl)
    showNotification("Syntax synced from scale definitions.", type = "message")
  })

  observeEvent(input$fit_joint_btn, {
    req(rv$df)
    mdl_txt <- trimws(input$cfa_syntax_edit %||% "")
    if (!nzchar(mdl_txt)) {
      showNotification("CFA syntax is empty. Carry from Phase 2 or type a model.", type = "warning")
      return()
    }
    rv$cfa_model <- mdl_txt
    result <- fit_cfa(mdl_txt, rv$df, rv$ordinal_cols,
                      rv$estimator %||% "WLSMV", rv$missing_choice %||% "pairwise",
                      rv$orthogonal %||% FALSE)
    if (is_lav(result)) {
      rv$cfa_fit <- result
      showNotification("Joint CFA fitted.", type = "message")
    } else showNotification(paste("CFA error:", result$error), type = "error", duration = 20)
  })

  output$joint_fit_ui <- renderUI({
    req(rv$cfa_fit)
    fit_row_ui(get_fit_indices(rv$cfa_fit), "Joint CFA")
  })

  output$joint_loadings_table <- renderDT({
    req(rv$cfa_fit)
    ld <- get_factor_loadings(rv$cfa_fit)
    if (is.null(ld)) return(datatable(data.frame()))
    datatable(add_row_order(ld),
              options = list(dom = "t", pageLength = 50,
                             order = list(list(0, "asc"))),
              rownames = FALSE) |>
      formatStyle("Strength",
        color = styleEqual(c("Strong","Moderate","Weak"), c("#1b5e20","#e65100","#b71c1c")),
        fontWeight = "bold") |>
      style_sig("Sig")
  })

  output$model_implied_rel_table <- renderDT({
    req(rv$cfa_fit)
    res <- get_model_implied_reliability(rv$cfa_fit)
    if (!is.null(res$error))
      return(datatable(data.frame(Note = res$error), options = list(dom = "t"), rownames = FALSE))
    datatable(add_row_order(res),
              options = list(dom = "t", pageLength = 20,
                             order = list(list(0, "asc"))),
              rownames = FALSE)
  })

  output$joint_mi_table <- renderDT({
    req(rv$cfa_fit)
    mi <- get_within_factor_mi(rv$cfa_fit, rv$latent_vars, rv$cfa_extra)
    if (is.null(mi)) return(datatable(data.frame(Info = "No MI > threshold.")))
    dt_with_order(mi)
  })

  observeEvent(input$run_mi_joint_btn, {
    req(rv$cfa_fit)
    mi <- get_within_factor_mi(rv$cfa_fit, rv$latent_vars, rv$cfa_extra)
    if (is.null(mi)) { showNotification("No MI above threshold.", type = "message"); return() }
    new_p        <- mi$Parameter[1]
    rv$cfa_extra <- c(rv$cfa_extra, new_p)
    mdl <- paste(c(rv$cfa_model, new_p), collapse = "\n")
    for (hof_def in rv$hof_definitions) {
      mdl <- paste0(mdl, "\n", hof_def$name, " =~ ",
                    paste(hof_def$indicators, collapse = " + "))
    }
    rv$cfa_model <- mdl
    updateTextAreaInput(session, "cfa_syntax_edit", value = mdl)
    result <- fit_cfa(mdl, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice, rv$orthogonal)
    if (is_lav(result)) {
      rv$cfa_fit <- result
      showNotification(paste("Added:", new_p), type = "message")
    } else showNotification(paste("Error:", result$error), type = "error", duration = 20)
  })

  output$cfa_path_diagram <- renderPlot({
    req(rv$cfa_fit)
    tryCatch(draw_sem_diagram(rv$cfa_fit), error = function(e) {
      plot.new(); text(0.5, 0.5, paste("Diagram error:", e$message), cex = 0.9)
    })
  }, height = 680, res = 100)

  robust_zip <- function(file, out_dir) {
    all_files <- list.files(out_dir, full.names = TRUE)
    if (length(all_files) == 0) { writeLines("No files generated.", file); return() }
    zip_res <- tryCatch(utils::zip(file, files = all_files, flags = "-j"), error = function(e) e)
    if (inherits(zip_res, "error")) {
      if (requireNamespace("zip", quietly = TRUE)) zip::zipr(file, files = all_files)
      else writeLines(c("ZIP failed:", zip_res$message), file)
    }
  }

  cfa_download_handler <- function(file) {
    req(rv$cfa_fit)
    tryCatch({
      out_dir <- generate_cfa_output_dir(rv$cfa_fit, rv$latent_vars, rv$cfa_extra,
                                          rv$estimator, rv$missing_choice)
      robust_zip(file, out_dir)
    }, error = function(e) {
      showNotification(paste("CFA export error:", e$message), type = "error", duration = 20)
      writeLines(c("Export error:", e$message), file)
    })
  }

  output$download_cfa_results <- downloadHandler(
    filename = function() paste0("cfa_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = cfa_download_handler
  )

  output$download_cfa_zip <- downloadHandler(
    filename = function() paste0("cfa_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = cfa_download_handler
  )

  observeEvent(input$proceed_to_sem_btn, {
    req(rv$cfa_fit)
    rv$sem_model <- rv$cfa_model
    rv$sem_extra <- character(0)
    rv$gui_paths <- character(0)
    updateTextAreaInput(session, "sem_paths", value = "")
    nav_and_scroll("tab_sem")
  })

  # ── Tab 4: SEM ─────────────────────────────────────────────────────────────

  output$sem_path_pred_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("sem_pred", "From / Predictor(s):", choices = names(rv$latent_vars), multiple = TRUE)
  })

  output$sem_path_out_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("sem_out", "To / Outcome:", choices = rev(names(rv$latent_vars)))
  })

  observeEvent(input$add_path_btn, {
    pred <- input$sem_pred; out <- input$sem_out
    if (is.null(pred) || length(pred) == 0 || is.null(out)) return()
    new_path <- paste0(out, " ~ ", paste(pred, collapse = " + "))
    rv$gui_paths <- c(rv$gui_paths, new_path)
    cur   <- trimws(input$sem_paths %||% "")
    lines <- Filter(nchar, trimws(strsplit(cur, "\n")[[1]]))
    idx   <- grep(paste0("^\\s*", out, "\\s*~\\s"), lines)
    if (length(idx) > 0) {
      old_preds <- trimws(gsub(paste0("^\\s*", out, "\\s*~\\s*"), "", lines[idx[1]]))
      all_preds <- unique(c(trimws(strsplit(old_preds, "\\s*\\+\\s*")[[1]]), pred))
      lines[idx[1]] <- paste0(out, " ~ ", paste(all_preds, collapse = " + "))
    } else lines <- c(lines, new_path)
    updateTextAreaInput(session, "sem_paths", value = paste(lines, collapse = "\n"))
  })

  observeEvent(input$add_cov_btn, {
    pred <- input$sem_pred; out <- input$sem_out
    if (is.null(pred) || length(pred) == 0 || is.null(out)) return()
    # One covariance line per selected variable (excluding self-covariance)
    cov_strs <- vapply(pred[pred != out], function(p) paste0(out, " ~~ ", p), character(1))
    if (length(cov_strs) == 0) {
      showNotification("Select at least one variable different from the outcome for covariance.", type = "warning"); return()
    }
    rv$gui_paths <- c(rv$gui_paths, cov_strs)
    cur   <- trimws(input$sem_paths %||% "")
    lines <- Filter(nchar, trimws(strsplit(cur, "\n")[[1]]))
    updateTextAreaInput(session, "sem_paths", value = paste(c(lines, cov_strs), collapse = "\n"))
  })

  observeEvent(input$clear_gui_paths_btn, {
    rv$gui_paths <- character(0)
    updateTextAreaInput(session, "sem_paths", value = "")
  })

  output$gui_paths_display <- renderUI({
    gp <- rv$gui_paths
    if (length(gp) == 0) return(tags$small(class = "hint", "None yet."))
    tagList(lapply(gp, function(p)
      div(style = "font-family:monospace; font-size:12px; padding:1px 0;", p)
    ))
  })

  observeEvent(input$fit_sem_btn, {
    req(rv$df, rv$latent_vars)
    struct <- trimws(input$sem_paths %||% "")
    if (!nzchar(struct)) { showNotification("Enter structural paths first.", type = "warning"); return() }
    full_model <- paste(c(rv$cfa_model, struct), collapse = "\n")
    rv$sem_model <- full_model
    result <- fit_sem_model(full_model, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice)
    if (is_lav(result)) {
      rv$sem_fit   <- result
      rv$sem_extra <- character(0)
      showNotification("SEM fitted.", type = "message")
    } else showNotification(paste("SEM error:", result$error), type = "error", duration = 20)
  })

  output$sem_fit_ui <- renderUI({
    req(rv$sem_fit)
    fit_row_ui(get_fit_indices(rv$sem_fit), "Full SEM")
  })

  output$sem_paths_table <- renderDT({
    req(rv$sem_fit)
    sp <- get_sem_paths(rv$sem_fit, names(rv$latent_vars))
    if (is.null(sp)) return(datatable(data.frame(Info = "No structural paths found.")))
    dt_with_order(sp) |> style_sig("Sig")
  })

  output$sem_mi_table <- renderDT({
    req(rv$sem_fit)
    mi <- get_structural_mi(rv$sem_fit, names(rv$latent_vars), rv$sem_extra)
    if (is.null(mi)) return(datatable(data.frame(Info = "No structural MI > threshold.")))
    dt_with_order(mi)
  })

  observeEvent(input$run_sem_mi_btn, {
    req(rv$sem_fit)
    mi <- get_structural_mi(rv$sem_fit, names(rv$latent_vars), rv$sem_extra)
    if (is.null(mi)) { showNotification("No MI above threshold.", type = "message"); return() }
    new_p     <- mi$Parameter[1]
    # Save current state to history before modifying
    rv$sem_model_history <- c(rv$sem_model_history,
      list(list(model = rv$sem_model, fit = rv$sem_fit,
                extra = rv$sem_extra, added = new_p)))
    rv$sem_extra <- c(rv$sem_extra, new_p)
    new_model    <- paste(c(rv$sem_model, new_p), collapse = "\n")
    result <- fit_sem_model(new_model, rv$df, rv$ordinal_cols, rv$estimator, rv$missing_choice)
    if (is_lav(result)) {
      rv$sem_fit   <- result
      rv$sem_model <- new_model
      showNotification(paste("Added:", new_p), type = "message")
    } else {
      rv$sem_model_history <- rv$sem_model_history[-length(rv$sem_model_history)]
      rv$sem_extra <- rv$sem_extra[-length(rv$sem_extra)]
      showNotification(paste("Error:", result$error), type = "error", duration = 20)
    }
  })

  observeEvent(input$undo_sem_mi_btn, {
    hist <- rv$sem_model_history
    if (length(hist) == 0) {
      showNotification("Nothing to undo — no modification indices have been added.", type = "warning"); return()
    }
    prev <- hist[[length(hist)]]
    rv$sem_model_history <- hist[-length(hist)]
    rv$sem_model  <- prev$model
    rv$sem_fit    <- prev$fit
    rv$sem_extra  <- prev$extra
    showNotification(paste("Undone:", prev$added), type = "message")
  })

  output$sem_mi_added_ui <- renderUI({
    hist <- rv$sem_model_history
    if (length(hist) == 0) return(NULL)
    added_params <- sapply(hist, `[[`, "added")
    tagList(
      br(),
      div(class = "alert alert-info",
        tags$b("Parameters added via MI (most recent last):"), " ",
        paste(added_params, collapse = " → "),
        " — click 'Undo Last MI' to remove the most recent one."
      )
    )
  })

  # ── Model Registry ─────────────────────────────────────────────────────────

  observeEvent(input$save_model_btn, {
    req(rv$sem_fit)
    nm <- trimws(input$model_name %||% "")
    if (!nzchar(nm)) {
      showNotification("Enter a model name before saving.", type = "warning"); return()
    }
    fi <- get_fit_indices(rv$sem_fit)
    fm_all <- tryCatch(lavaan::fitMeasures(rv$sem_fit, c("aic","bic")), error = function(e) c(aic=NA,bic=NA))
    n_par  <- tryCatch(lavaan::fitMeasures(rv$sem_fit, "npar"), error = function(e) NA_real_)
    entry  <- list(
      name     = nm,
      fit      = rv$sem_fit,
      model    = rv$sem_model,
      cfi      = round(fi$cfi,   3),
      tli      = round(fi$tli,   3),
      rmsea    = round(fi$rmsea, 3),
      srmr     = round(fi$srmr,  3),
      aic      = round(unname(fm_all["aic"]), 2),
      bic      = round(unname(fm_all["bic"]), 2),
      n_params = unname(n_par),
      status   = evaluate_fit(fi)
    )
    rv$model_registry[[nm]] <- entry
    showNotification(paste("Model saved:", nm), type = "message")
  })

  output$model_registry_table <- renderDT({
    reg <- rv$model_registry
    if (length(reg) == 0) return(datatable(data.frame(Info = "No saved models yet.")))
    tbl <- do.call(rbind, lapply(reg, function(e) {
      data.frame(Name = e$name, CFI = e$cfi, TLI = e$tli, RMSEA = e$rmsea,
                 SRMR = e$srmr, AIC = e$aic, BIC = e$bic,
                 N_params = e$n_params, Status = e$status,
                 stringsAsFactors = FALSE)
    }))
    datatable(tbl, options = list(dom = "t", pageLength = 20), rownames = FALSE)
  })

  output$lrt_model1_ui <- renderUI({
    req(rv$model_registry)
    nms <- names(rv$model_registry)
    if (length(nms) < 2) return(p(class = "hint", "Save at least 2 models."))
    selectInput("lrt_m1", "Model 1 (constrained):", choices = nms)
  })

  output$lrt_model2_ui <- renderUI({
    req(rv$model_registry)
    nms <- names(rv$model_registry)
    if (length(nms) < 2) return(NULL)
    selectInput("lrt_m2", "Model 2 (unconstrained):", choices = rev(nms))
  })

  observeEvent(input$lrt_btn, {
    req(rv$model_registry, input$lrt_m1, input$lrt_m2)
    m1_nm <- input$lrt_m1; m2_nm <- input$lrt_m2
    if (m1_nm == m2_nm) { showNotification("Select two different models.", type = "warning"); return() }
    m1 <- rv$model_registry[[m1_nm]]
    m2 <- rv$model_registry[[m2_nm]]
    if (is.null(m1) || is.null(m2)) return()
    result <- tryCatch({
      lrt <- lavaan::lavTestLRT(m1$fit, m2$fit)
      list(table = lrt)
    }, error = function(e) list(error = e$message))
    if (!is.null(result$error)) {
      showNotification(paste("LRT error:", result$error), type = "error", duration = 20)
    } else {
      rv$lrt_result <- list(table = result$table, m1 = m1_nm, m2 = m2_nm)
      showNotification("LRT complete.", type = "message")
    }
  })

  output$lrt_result_ui <- renderUI({
    req(rv$lrt_result)
    lrt_df <- tryCatch(as.data.frame(rv$lrt_result$table), error = function(e) NULL)
    if (is.null(lrt_df)) return(div(class = "alert alert-danger", "LRT result unavailable."))
    tagList(
      br(),
      h6(sprintf("LRT: %s vs. %s", rv$lrt_result$m1, rv$lrt_result$m2)),
      DTOutput("lrt_table")
    )
  })

  output$lrt_table <- renderDT({
    req(rv$lrt_result)
    lrt_df <- tryCatch(as.data.frame(rv$lrt_result$table), error = function(e) NULL)
    if (is.null(lrt_df)) return(datatable(data.frame()))
    # Round numeric columns
    for (col in names(lrt_df)) {
      if (is.numeric(lrt_df[[col]])) lrt_df[[col]] <- round(lrt_df[[col]], 4)
    }
    datatable(lrt_df, options = list(dom = "t", pageLength = 10), rownames = TRUE)
  })

  # ── Mediation UI ───────────────────────────────────────────────────────────

  # Simple mediation selects
  output$med_x_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("med_x", "X (predictor):", choices = names(rv$latent_vars))
  })
  output$med_m_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("med_m", "M (mediator):", choices = names(rv$latent_vars))
  })
  output$med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("med_y", "Y (outcome):", choices = rev(names(rv$latent_vars)))
  })

  # Parallel mediation selects
  output$par_med_x_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("par_med_x", "X (predictor):", choices = names(rv$latent_vars))
  })
  output$par_med_ms_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput("par_med_ms", "M variables (select 2+):", choices = names(rv$latent_vars))
  })
  output$par_med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("par_med_y", "Y (outcome):", choices = rev(names(rv$latent_vars)))
  })

  # Serial mediation selects
  output$ser_med_x_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("ser_med_x", "X:", choices = names(rv$latent_vars))
  })
  output$ser_med_m1_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("ser_med_m1", "M1:", choices = names(rv$latent_vars))
  })
  output$ser_med_m2_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("ser_med_m2", "M2:", choices = rev(names(rv$latent_vars)))
  })
  output$ser_med_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("ser_med_y", "Y:", choices = rev(names(rv$latent_vars)))
  })

  # Syntax preview
  output$med_syntax_preview <- renderText({
    type <- input$med_type %||% "simple"
    lv   <- names(rv$latent_vars)
    if (length(lv) == 0) return("# Define latent variables first.")

    if (type == "simple") {
      x <- input$med_x %||% "X"; m <- input$med_m %||% "M"; y <- input$med_y %||% "Y"
      paste0(m, " ~ a * ", x, "\n",
             y, " ~ b * ", m, " + cp * ", x, "\n",
             "ind := a * b\n",
             "tot := a * b + cp")
    } else if (type == "parallel") {
      x  <- input$par_med_x  %||% "X"
      ms <- input$par_med_ms %||% character(0)
      y  <- input$par_med_y  %||% "Y"
      if (length(ms) == 0) return("# Select at least 2 mediators.")
      lines <- character(0)
      ind_terms <- character(0)
      for (j in seq_along(ms)) {
        lines     <- c(lines, sprintf("%s ~ a%d * %s", ms[j], j, x))
        lines     <- c(lines, sprintf("%s ~ b%d * %s", y, j, ms[j]))
        ind_terms <- c(ind_terms, sprintf("a%d * b%d", j, j))
      }
      lines <- c(lines, sprintf("%s ~ cp * %s", y, x))
      lines <- c(lines, paste0("total_ind := ", paste(ind_terms, collapse = " + ")))
      lines <- c(lines, paste0("tot := ", paste(ind_terms, collapse = " + "), " + cp"))
      paste(lines, collapse = "\n")
    } else if (type == "serial") {
      x  <- input$ser_med_x  %||% "X"
      m1 <- input$ser_med_m1 %||% "M1"
      m2 <- input$ser_med_m2 %||% "M2"
      y  <- input$ser_med_y  %||% "Y"
      paste0(m1, " ~ a * ", x, "\n",
             m2, " ~ d * ", m1, "\n",
             y,  " ~ b * ", m2, " + cp * ", x, "\n",
             "ind_serial := a * d * b\n",
             "tot := a * d * b + cp")
    }
  })

  observeEvent(input$add_med_path_btn, {
    type <- input$med_type %||% "simple"

    if (type == "simple") {
      req(input$med_x, input$med_m, input$med_y)
      x <- input$med_x; m <- input$med_m; y <- input$med_y
      if (x == m || m == y || x == y) {
        showNotification("X, M, and Y must all be different variables.", type = "warning"); return()
      }
      existing <- sapply(rv$med_paths, function(p)
        !is.null(p$type) && p$type == "simple" && p$x == x && p$m == m && p$y == y)
      if (any(existing)) { showNotification("This path is already added.", type = "warning"); return() }
      rv$med_paths <- c(rv$med_paths, list(list(type = "simple", x = x, m = m, y = y)))
      showNotification(sprintf("Added simple: %s -> %s -> %s", x, m, y), type = "message")

    } else if (type == "parallel") {
      req(input$par_med_x, input$par_med_ms, input$par_med_y)
      x <- input$par_med_x; ms <- input$par_med_ms; y <- input$par_med_y
      if (length(ms) < 2) {
        showNotification("Select at least 2 mediators for parallel mediation.", type = "warning"); return()
      }
      rv$med_paths <- c(rv$med_paths, list(list(type = "parallel", x = x, ms = ms, y = y)))
      showNotification(sprintf("Added parallel: %s -> {%s} -> %s", x, paste(ms, collapse=","), y),
                       type = "message")

    } else if (type == "serial") {
      req(input$ser_med_x, input$ser_med_m1, input$ser_med_m2, input$ser_med_y)
      x <- input$ser_med_x; m1 <- input$ser_med_m1; m2 <- input$ser_med_m2; y <- input$ser_med_y
      vars_check <- c(x, m1, m2, y)
      if (length(unique(vars_check)) < 4) {
        showNotification("X, M1, M2, and Y must all be different.", type = "warning"); return()
      }
      rv$med_paths <- c(rv$med_paths, list(list(type = "serial", x = x, m1 = m1, m2 = m2, y = y)))
      showNotification(sprintf("Added serial: %s -> %s -> %s -> %s", x, m1, m2, y),
                       type = "message")
    }
  })

  observeEvent(input$clear_med_paths_btn, { rv$med_paths <- list(); rv$med_result <- NULL })

  output$med_paths_display_ui <- renderUI({
    paths <- rv$med_paths
    if (length(paths) == 0)
      return(tags$small(class = "hint", "No mediation paths defined yet."))
    tagList(
      tags$b("Defined chains:"),
      tagList(lapply(paths, function(p) {
        ptype <- if (!is.null(p$type)) p$type else "simple"
        label <- if (ptype == "simple") {
          sprintf("Simple: %s -> %s -> %s", p$x, p$m, p$y)
        } else if (ptype == "parallel") {
          sprintf("Parallel: %s -> {%s} -> %s", p$x, paste(p$ms, collapse=", "), p$y)
        } else if (ptype == "serial") {
          sprintf("Serial: %s -> %s -> %s -> %s", p$x, p$m1, p$m2, p$y)
        } else "Unknown"
        div(style = "font-family:monospace; font-size:12px; padding:2px 0;", label)
      }))
    )
  })

  observeEvent(input$run_mediation_btn, {
    req(rv$df, rv$cfa_model, length(rv$med_paths) > 0)
    use_boot <- isTRUE(input$med_use_bootstrap)
    n_boot   <- input$n_bootstrap %||% 200L
    withProgress(
      message = if (use_boot) sprintf("Bootstrapping mediation (%d samples)...", n_boot)
                else "Fitting mediation model (delta-method SEs)...",
      detail  = "Please wait.",
      value   = 0.1, {
        result <- run_mediation_sem(rv$cfa_model, rv$df, rv$ordinal_cols,
                                    rv$estimator, rv$missing_choice,
                                    rv$med_paths, n_bootstrap = n_boot,
                                    use_bootstrap = use_boot)
        setProgress(0.95)
      }
    )
    if (!is.null(result$error)) {
      showNotification(paste("Mediation error:", result$error), type = "error", duration = 30)
    } else {
      rv$med_result <- result
      showNotification("Mediation fitted.", type = "message")
    }
  })

  output$mediation_results_ui <- renderUI({
    req(rv$med_result)
    if (!is.null(rv$med_result$error))
      return(div(class = "alert alert-danger", rv$med_result$error))

    # Show estimator note if WLS was overridden
    note_ui <- if (!is.null(rv$med_result$estimator_note)) {
      div(class = "alert alert-info",
          tags$b("Note on estimator: "),
          rv$med_result$estimator_note)
    } else NULL

    tagList(
      note_ui,
      h6(if (isTRUE(rv$med_result$use_bootstrap))
           "Indirect and total effects (bootstrapped 95% BCA CI):"
         else
           "Indirect and total effects (delta-method 95% CI):"),
      tags$p(class = "hint",
        "ind# = indirect; ind#_# = parallel indirect; ind_serial# = serial indirect;",
        " tot# = total. Sig: *** p<.001  ** p<.01  * p<.05  X ns"),
      DTOutput("mediation_table")
    )
  })

  output$mediation_table <- renderDT({
    req(rv$med_result, !is.null(rv$med_result$table))
    datatable(add_row_order(rv$med_result$table),
              options = list(dom = "t", pageLength = 20, order = list(list(0, "asc"))),
              rownames = FALSE) |>
      style_sig("Sig")
  })

  output$sem_path_diagram <- renderPlot({
    req(rv$sem_fit)
    tryCatch(draw_sem_diagram(rv$sem_fit), error = function(e) {
      plot.new(); text(0.5, 0.5, paste("Diagram error:", e$message), cex = 0.9)
    })
  }, height = 680, res = 100)

  observeEvent(input$proceed_to_mod_btn, { nav_and_scroll("tab_moderation") })

  # ── Tab 5: Moderation ──────────────────────────────────────────────────────

  output$mod_var_selects_ui <- renderUI({
    req(rv$latent_vars)
    nms <- names(rv$latent_vars)

    # Try to pre-select X and Y from the fitted SEM model
    default_x <- nms[1]; default_y <- rev(nms)[1]
    if (!is.null(rv$sem_model)) {
      lines <- unlist(strsplit(rv$sem_model, "\n"))
      struct <- lines[grepl("~", lines) & !grepl("=~", lines) & nchar(trimws(lines)) > 0]
      if (length(struct) > 0) {
        lhs_vars <- trimws(sub("~.*", "", struct))
        rhs_raw  <- sub(".*~", "", struct)
        rhs_vars <- unique(trimws(unlist(strsplit(gsub("[+*]", " ", rhs_raw), "\\s+"))))
        rhs_vars <- rhs_vars[nchar(rhs_vars) > 0 & rhs_vars %in% nms]
        lhs_vars <- lhs_vars[lhs_vars %in% nms]
        pure_pred <- setdiff(rhs_vars, lhs_vars)
        if (length(pure_pred) > 0) default_x <- pure_pred[1]
        if (length(lhs_vars) > 0) default_y <- lhs_vars[length(lhs_vars)]
      }
    }

    tagList(
      selectInput("mod_x", "Predictor (X):", choices = nms, selected = default_x),
      selectInput("mod_z", "Moderator (Z):", choices = nms),
      selectInput("mod_y", "Outcome (Y):",   choices = nms, selected = default_y)
    )
  })

  output$modsem_method_desc_ui <- renderUI({
    method <- input$modsem_method %||% DEFAULT_MODSEM_METHOD
    desc   <- MODSEM_DESC[[method]] %||% ""
    if (nchar(desc) == 0) return(NULL)
    p(class = "hint", desc)
  })

  observeEvent(input$fit_modsem_btn, {
    req(rv$df, rv$sem_model, input$mod_x, input$mod_z, input$mod_y)
    method    <- input$modsem_method %||% DEFAULT_MODSEM_METHOD
    mod_mdl   <- inject_interaction(rv$sem_model, input$mod_y, input$mod_x, input$mod_z)
    nodes     <- if (method == "lms") (input$lms_nodes %||% 24L) else 24L
    robust_se <- if (method == "lms") isTRUE(input$lms_robust_se)
                 else if (method == "qml") isTRUE(input$qml_robust_se) else FALSE
    adapt_q   <- if (method == "lms") isTRUE(input$lms_adaptive) else FALSE

    withProgress(
      message = paste("Running", toupper(method), "moderation analysis..."),
      detail  = "This may take 30 seconds to several minutes. Please wait.",
      value   = 0.1, {
        result <- run_modsem(mod_mdl, rv$df, method, nodes, robust_se, adapt_q)
        setProgress(0.95)
      }
    )

    if (is.list(result) && !is.null(result[["error"]])) {
      showNotification(paste("modsem error:", result[["error"]]), type = "error", duration = 30)
    } else {
      rv$modsem_result <- list(fit = result, method = method, model_string = mod_mdl,
                               x = input$mod_x, z = input$mod_z, y = input$mod_y)
      rv$simple_slopes <- NULL; rv$jn_result <- NULL
      showNotification("Moderation model fitted.", type = "message")
    }
  })

  output$modsem_summary <- renderPrint({
    req(rv$modsem_result)
    cat(summarise_modsem(rv$modsem_result$fit, rv$modsem_result$method))
  })

  observeEvent(input$run_simple_slopes_btn, {
    req(rv$modsem_result)
    slopes <- run_simple_slopes(rv$modsem_result$fit,
                                rv$modsem_result$x, rv$modsem_result$z, rv$modsem_result$y)
    if (!is.null(slopes$error)) {
      showNotification(slopes$error, type = "error", duration = 25)
      rv$simple_slopes <- NULL
    } else {
      rv$simple_slopes <- slopes
      showNotification("Simple slopes computed.", type = "message")
    }
  })

  output$slope_diff_test_ui <- renderUI({
    req(rv$simple_slopes)
    ss  <- rv$simple_slopes
    dt  <- run_difference_test(ss)
    bfmt <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
    pfmt <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)

    note <- if (is.na(dt$se_delta))
      tags$small(class = "hint",
        "SE unavailable — difference test requires vcov() access (use PI methods for full SE output).",
        " The interaction beta_XZ itself can be read from the moderation summary above.")
    else NULL

    tagList(DTOutput("slope_diff_table"), note)
  })

  output$slope_diff_table <- renderDT({
    req(rv$simple_slopes)
    ss <- rv$simple_slopes; dt <- run_difference_test(ss)
    bfmt <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
    pfmt <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)
    tbl <- data.frame(
      Test      = "Slope(high) - Slope(low)",
      `2xb_XZ`  = bfmt(dt$delta),
      SE        = bfmt(dt$se_delta),
      t         = bfmt(dt$t_delta),
      p         = pfmt(dt$p_delta),
      Sig       = sig_stars(dt$p_delta),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    datatable(tbl, options = list(dom = "t"), rownames = FALSE) |> style_sig("Sig")
  })

  output$simple_slopes_ui <- renderUI({
    req(rv$simple_slopes)
    ss     <- rv$simple_slopes
    bfmt   <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
    pfmt   <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)
    has_se <- !is.na(ss$se_low)

    levels_to_show <- if (isTRUE(input$slopes_show_mean))
      c("low","mean","high") else c("low","high")

    labels <- c(
      low  = sprintf("Low %s (-1 SD)", ss$z_var),
      mean = sprintf("Mean %s (0 SD)",  ss$z_var),
      high = sprintf("High %s (+1 SD)", ss$z_var)
    )
    slopes_v <- c(low = ss$slope_low, mean = ss$slope_mean, high = ss$slope_high)
    ses_v    <- c(low = ss$se_low,    mean = ss$se_mean,    high = ss$se_high)
    ts_v     <- c(low = ss$t_low,     mean = ss$t_mean,     high = ss$t_high)
    ps_v     <- c(low = ss$p_low,     mean = ss$p_mean,     high = ss$p_high)

    note <- if (!has_se)
      "Note: SEs unavailable for DA methods (LMS/QML) without VCV access. Slope estimates remain valid."
    else
      sprintf("b_XZ (interaction) = %.3f. Slope = b_X + b_XZ * Z_level.", ss$b_xz)

    tagList(DTOutput("ss_table"), br(), p(class = "hint", note))
  })

  output$ss_table <- renderDT({
    req(rv$simple_slopes)
    ss <- rv$simple_slopes
    bfmt <- function(v) if (is.na(v)) "—" else sprintf("%.3f", v)
    pfmt <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)

    levels_to_show <- if (isTRUE(input$slopes_show_mean))
      c("low","mean","high") else c("low","high")

    labels <- c(
      low  = sprintf("Low %s (-1 SD)", ss$z_var),
      mean = sprintf("Mean %s (0 SD)",  ss$z_var),
      high = sprintf("High %s (+1 SD)", ss$z_var)
    )
    slopes_v <- c(low = ss$slope_low, mean = ss$slope_mean, high = ss$slope_high)
    ses_v    <- c(low = ss$se_low,    mean = ss$se_mean,    high = ss$se_high)
    ts_v     <- c(low = ss$t_low,     mean = ss$t_mean,     high = ss$t_high)
    ps_v     <- c(low = ss$p_low,     mean = ss$p_mean,     high = ss$p_high)

    tbl <- data.frame(
      `Moderator level` = labels[levels_to_show],
      `Slope (b_X)`     = sapply(slopes_v[levels_to_show], bfmt),
      SE                = sapply(ses_v[levels_to_show], bfmt),
      t                 = sapply(ts_v[levels_to_show], bfmt),
      p                 = sapply(ps_v[levels_to_show], pfmt),
      Sig               = sapply(ps_v[levels_to_show], sig_stars),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    datatable(tbl, options = list(dom = "t"), rownames = FALSE) |> style_sig("Sig")
  })

  output$simple_slopes_plot <- renderPlot({
    req(rv$simple_slopes)
    tryCatch(
      plot_simple_slopes(rv$simple_slopes,
                         rv$simple_slopes$x_var, rv$simple_slopes$z_var, rv$simple_slopes$y_var,
                         show_mean = isTRUE(input$slopes_show_mean),
                         show_ci   = isTRUE(input$slopes_show_ci)),
      error = function(e) { plot.new(); text(0.5, 0.5, e$message, cex = 1.0) }
    )
  })

  observeEvent(input$run_jn_btn, {
    req(rv$simple_slopes)
    alpha <- input$jn_alpha %||% 0.05
    jn    <- run_johnson_neyman(rv$simple_slopes, alpha = alpha)
    rv$jn_result <- jn
    if (!is.null(jn$error)) {
      showNotification(jn$error, type = "warning", duration = 20)
    } else {
      pts <- jn$jn_points
      msg <- if (is.null(pts) || length(pts) == 0)
        "J-N analysis complete: no significance transition points found."
      else
        sprintf("J-N points at %s (alpha = %.2f).",
                paste(sprintf("%.3f", pts), collapse = " and "), alpha)
      showNotification(msg, type = "message", duration = 10)
    }
  })

  output$jn_result_ui <- renderUI({
    req(rv$jn_result)
    jn <- rv$jn_result
    if (!is.null(jn$error)) return(div(class = "alert alert-warning", jn$error))
    pts <- jn$jn_points
    if (is.null(pts) || length(pts) == 0) {
      return(p(class = "hint",
               "No J-N transition points found. The effect of X on Y may be non-significant",
               " throughout the observed range of Z, or significant everywhere."))
    }
    bfmt <- function(v) sprintf("%.4f", v)
    p(style = "font-size:12px;",
      tags$b("Johnson-Neyman significance boundary points: "),
      paste(bfmt(pts), collapse = " and "),
      sprintf(" (alpha = %.3f, z_crit = +/-%.2f).", jn$alpha, jn$z_crit),
      " The shaded green region in the plot below shows where X->Y is significant at this alpha level."
    )
  })

  output$jn_plot <- renderPlot({
    req(rv$jn_result, rv$simple_slopes, rv$modsem_result)
    z_var <- rv$modsem_result$z
    z_obs <- if (!is.null(rv$df) && z_var %in% names(rv$df)) rv$df[[z_var]] else NULL
    tryCatch(
      plot_johnson_neyman(rv$jn_result, z_var,
                          rv$modsem_result$x, rv$modsem_result$y, z_obs),
      error = function(e) { plot.new(); text(0.5, 0.5, e$message, cex = 0.9) }
    )
  })

  # ── Multi-path moderation test ──────────────────────────────────────────────

  # W-only moderator select for multi-path (paths come from rv$med_paths)
  output$multipath_w_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("multipath_w", "W (moderator):", choices = names(rv$latent_vars))
  })

  output$mp_manual_y_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("mp_manual_y", "Outcome (Y):", choices = rev(names(rv$latent_vars)))
  })

  output$mp_manual_xs_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("mp_manual_xs", "Predictors (X) — paths to Y to moderate:",
                choices = names(rv$latent_vars), multiple = TRUE)
  })

  # Preview of paths that will be tested
  output$multipath_paths_preview_ui <- renderUI({
    mode <- input$mp_mode %||% "mediation"
    if (mode == "manual") {
      y_var <- input$mp_manual_y; xs <- input$mp_manual_xs
      if (is.null(xs) || length(xs) == 0 || is.null(y_var))
        return(p(class = "hint", "Select an outcome and at least one predictor to see the paths."))
      valid_xs <- xs[xs != y_var]
      if (length(valid_xs) == 0)
        return(p(class = "hint", "Predictors must be different from the outcome."))
      labels <- vapply(valid_xs, function(x)
        sprintf("%s → %s (moderated by W)", x, y_var), character(1))
      tagList(
        p(class = "hint", sprintf("Paths to test (%d total):", length(labels))),
        tags$ul(lapply(labels, tags$li))
      )
    } else {
      if (is.null(rv$med_paths) || length(rv$med_paths) == 0)
        return(p(class = "hint",
                 "No mediation chains defined yet. Set up a mediation model in Tab 4 first."))
      paths  <- enumerate_moderation_paths(rv$med_paths)
      labels <- sapply(paths, `[[`, "label")
      tagList(
        p(class = "hint", sprintf("Paths to test (%d total, from mediation setup):", length(labels))),
        tags$ul(lapply(labels, tags$li))
      )
    }
  })

  observeEvent(input$run_multipath_btn, {
    req(rv$df, rv$cfa_model, input$multipath_w)
    mode   <- input$mp_mode %||% "mediation"
    w      <- input$multipath_w
    method <- input$multipath_method %||% DEFAULT_MODSEM_METHOD

    # Build path list depending on mode
    if (mode == "manual") {
      y_var <- input$mp_manual_y; xs <- input$mp_manual_xs
      if (is.null(xs) || length(xs) == 0) {
        showNotification("Select at least one predictor in manual mode.", type = "warning"); return()
      }
      valid_xs <- xs[xs != y_var & xs != w]
      if (length(valid_xs) == 0) {
        showNotification("Predictors must differ from both the outcome and W.", type = "warning"); return()
      }
      paths <- lapply(valid_xs, function(x)
        list(x = x, y = y_var, label = sprintf("%s → %s", x, y_var)))
    } else {
      if (is.null(rv$med_paths) || length(rv$med_paths) == 0) {
        showNotification("No mediation chains defined. Set up mediation in Tab 4 first.", type = "warning")
        return()
      }
      paths <- enumerate_moderation_paths(rv$med_paths)
      if (length(paths) == 0) {
        showNotification("Could not enumerate paths from mediation setup.", type = "warning"); return()
      }
    }

    if (any(sapply(paths, function(p) p$x == w || p$y == w))) {
      showNotification("W (moderator) must be different from X and Y in each path.", type = "warning"); return()
    }

    results <- list()
    fits    <- list()
    withProgress(
      message = sprintf("Testing W on %d paths...", length(paths)),
      detail  = "Running separate modsem models. Please wait.",
      value   = 0.05, {
        for (i in seq_along(paths)) {
          pth <- paths[[i]]
          setProgress(i / length(paths) * 0.9,
                      detail = sprintf("Path %d/%d: %s", i, length(paths), pth$label))
          res <- test_moderated_path(rv$cfa_model, rv$df, rv$ordinal_cols,
                                     y_var = pth$y, x_var = pth$x, w_var = w,
                                     modsem_method = method)
          results[[i]] <- res
          fits[[pth$label]] <- list(fit = res$fit, x = pth$x, z = w, y = pth$y, label = pth$label)
        }
        setProgress(1)
      }
    )

    bfmt <- function(v) if (is.null(v) || is.na(v)) "—" else sprintf("%.4f", v)
    pfmt <- function(p) if (is.null(p) || is.na(p)) "—" else if (p < .001) "< .001" else sprintf("%.3f", p)
    tbl_rows <- lapply(seq_along(paths), function(i) {
      lbl <- paths[[i]]$label; res <- results[[i]]
      if (!is.null(res$error))
        data.frame(Path=lbl, `Interaction (b)`="Error", SE=res$error, t="—", p="—", Sig="—",
                   check.names=FALSE, stringsAsFactors=FALSE)
      else
        data.frame(Path=lbl, `Interaction (b)`=bfmt(res$est), SE=bfmt(res$se),
                   t=bfmt(res$t), p=pfmt(res$p), Sig=sig_stars(res$p),
                   check.names=FALSE, stringsAsFactors=FALSE)
    })
    rv$multipath_result <- do.call(rbind, tbl_rows)
    rv$multipath_fits   <- fits
    showNotification("Multi-path moderation test complete.", type = "message")
  })

  output$multipath_table <- renderDT({
    req(rv$multipath_result)
    datatable(rv$multipath_result, options = list(dom = "t", pageLength = 10), rownames = FALSE) |>
      style_sig("Sig")
  })

  # ── Multipath simple slopes panel ─────────────────────────────────────────
  output$multipath_slopes_panel_ui <- renderUI({
    req(rv$multipath_fits, length(rv$multipath_fits) > 0)
    fits <- rv$multipath_fits
    # Only show paths where the fit object is non-null
    valid <- Filter(function(p) !is.null(p$fit), fits)
    if (length(valid) == 0) return(NULL)
    choices <- setNames(names(valid), sapply(valid, `[[`, "label"))
    div(class = "result-card",
      h5("Simple Slopes & Johnson-Neyman for Selected Path"),
      p(class = "hint",
        "Select a path from the multi-path test above to run simple slopes, difference test, and JN analysis."),
      fluidRow(
        column(4, selectInput("mp_slope_path", "Path:", choices = choices)),
        column(3, checkboxInput("mp_slopes_show_ci",   "Show 95% CI ribbons", FALSE)),
        column(3, checkboxInput("mp_slopes_show_mean", "Show mean level (0 SD)", FALSE)),
        column(2, br(), actionButton("mp_run_slopes_btn", "Generate", class = "btn-info btn-block"))
      ),
      uiOutput("mp_slopes_result_ui")
    )
  })

  observeEvent(input$mp_run_slopes_btn, {
    req(rv$multipath_fits, input$mp_slope_path)
    path_key <- input$mp_slope_path
    path_obj <- rv$multipath_fits[[path_key]]
    req(!is.null(path_obj$fit))
    withProgress(message = "Computing simple slopes...", value = 0.2, {
      slopes <- tryCatch(
        run_simple_slopes(path_obj$fit, path_obj$x, path_obj$z, path_obj$y),
        error = function(e) list(error = e$message)
      )
      setProgress(0.6)
      jn <- if (is.null(slopes$error)) {
        tryCatch(run_johnson_neyman(slopes), error = function(e) list(error = e$message))
      } else NULL
      diff_test <- if (is.null(slopes$error)) {
        tryCatch(run_difference_test(slopes), error = function(e) list(error = e$message))
      } else NULL
      setProgress(1)
    })
    rv$mp_slopes       <- slopes
    rv$mp_jn           <- jn
    rv$mp_diff_test    <- diff_test
    rv$mp_slope_path_obj <- path_obj
  })

  output$mp_slopes_result_ui <- renderUI({
    req(rv$mp_slopes)
    if (!is.null(rv$mp_slopes$error))
      return(div(class = "alert alert-danger", rv$mp_slopes$error))
    tagList(
      h6("Simple slopes table:"),
      DTOutput("mp_slopes_table"),
      br(),
      h6("Slope difference test (High vs Low):"),
      uiOutput("mp_diff_test_ui"),
      br(),
      plotOutput("mp_slopes_plot", height = "380px"),
      br(),
      h6("Johnson-Neyman region of significance:"),
      uiOutput("mp_jn_result_ui"),
      plotOutput("mp_jn_plot", height = "380px")
    )
  })

  output$mp_slopes_table <- renderDT({
    req(rv$mp_slopes, is.null(rv$mp_slopes$error))
    s <- rv$mp_slopes
    tbl <- data.frame(
      Level    = c("Low (−1 SD)", "Mean (0 SD)", "High (+1 SD)"),
      Slope    = round(c(s$slope_low, s$slope_mean, s$slope_high), 4),
      SE       = round(c(s$se_low, s$se_mean, s$se_high), 4),
      t        = round(c(s$t_low, s$t_mean, s$t_high), 3),
      p        = sapply(c(s$p_low, s$p_mean, s$p_high),
                        function(p) if(is.na(p)) "—" else if(p<.001) "<.001" else sprintf("%.3f",p)),
      Sig      = sapply(c(s$p_low, s$p_mean, s$p_high), sig_stars),
      stringsAsFactors = FALSE
    )
    if (!isTRUE(input$mp_slopes_show_mean)) tbl <- tbl[tbl$Level != "Mean (0 SD)", ]
    datatable(tbl, options = list(dom = "t"), rownames = FALSE) |> style_sig("Sig")
  })

  output$mp_diff_test_ui <- renderUI({
    req(rv$mp_diff_test)
    dt <- rv$mp_diff_test
    if (!is.null(dt$error)) return(div(class = "alert alert-warning", dt$error))
    p_fmt <- if (is.na(dt$p)) "—" else if (dt$p < .001) "< .001" else sprintf("%.3f", dt$p)
    div(class = "result-card",
      tags$b("Δ slope (High − Low) = "), sprintf("%.4f", dt$delta), br(),
      tags$b("SE = "), sprintf("%.4f", dt$se_delta), br(),
      tags$b("t = "), sprintf("%.3f", dt$t), br(),
      tags$b("p = "), p_fmt, " ", tags$b(sig_stars(dt$p))
    )
  })

  output$mp_slopes_plot <- renderPlot({
    req(rv$mp_slopes, is.null(rv$mp_slopes$error), rv$mp_slope_path_obj)
    p <- rv$mp_slope_path_obj
    plot_simple_slopes(rv$mp_slopes, p$x, p$z, p$y,
                       show_mean = isTRUE(input$mp_slopes_show_mean),
                       show_ci   = isTRUE(input$mp_slopes_show_ci))
  })

  output$mp_jn_result_ui <- renderUI({
    req(rv$mp_jn)
    jn <- rv$mp_jn
    if (!is.null(jn$error)) return(p(class = "hint", jn$error))
    pts <- jn$jn_points
    if (length(pts) == 0) {
      return(p(class = "hint", "No JN transition points found — slope is significant across the entire moderator range."))
    }
    p(sprintf("Transition point(s) at W = %s (α = %.2f). Slope is significant outside this boundary.",
              paste(round(pts, 3), collapse = " and "), jn$alpha))
  })

  output$mp_jn_plot <- renderPlot({
    req(rv$mp_jn, is.null(rv$mp_jn$error), rv$mp_slope_path_obj)
    p <- rv$mp_slope_path_obj
    plot_johnson_neyman(rv$mp_jn, p$z, p$x, p$y,
                        z_obs = if (!is.null(rv$df)) rv$df[[p$z]] else NULL)
  })

  # ── Measurement Invariance — CFA level ────────────────────────────────────

  output$cfa_inv_factor_ui <- renderUI({
    req(rv$latent_vars)
    selectInput("cfa_inv_factor_choice", "Factor to test:",
                choices = names(rv$latent_vars))
  })

  # Helper: build invariance DTs with yellow for failed/problematic rows
  render_inv_fit_dt <- function(fit_tbl) {
    dt <- datatable(fit_tbl, options = list(dom = "t", pageLength = 6), rownames = FALSE)
    if ("Status" %in% names(fit_tbl)) {
      dt <- formatStyle(dt, "Status",
        backgroundColor = styleEqual(c("FAILED"), c("#fff3cd")),
        fontWeight      = styleEqual(c("FAILED"), c("bold")))
    }
    dt
  }
  render_inv_diff_dt <- function(diff_tbl) {
    dt <- datatable(diff_tbl, options = list(dom = "t", pageLength = 4, scrollX = TRUE),
                    rownames = FALSE)
    color_verdict_col <- function(dt, col) {
      if (!col %in% names(diff_tbl)) return(dt)
      vals <- diff_tbl[[col]]
      fail_v <- unique(vals[grepl("FAIL", vals)])
      pass_v <- unique(vals[grepl("PASS", vals)])
      cant_v <- unique(vals[grepl("Cannot|—", vals)])
      all_v  <- c(fail_v, pass_v, cant_v)
      cols_v <- c(rep("#c62828", length(fail_v)), rep("#2e7d32", length(pass_v)),
                  rep("#888888", length(cant_v)))
      if (length(all_v) > 0)
        dt <- formatStyle(dt, col, color = styleEqual(all_v, cols_v), fontWeight = "bold")
      dt
    }
    dt <- color_verdict_col(dt, "CFI verdict")
    dt <- color_verdict_col(dt, "RMSEA verdict")
    dt <- color_verdict_col(dt, "Overall")
    # Chi-sq verdict in orange (informational, N-sensitive)
    if ("χ² verdict" %in% names(diff_tbl)) {
      fail_v <- unique(diff_tbl[["χ² verdict"]][grepl("FAIL", diff_tbl[["χ² verdict"]])])
      if (length(fail_v) > 0)
        dt <- formatStyle(dt, "χ² verdict",
                          color = styleEqual(fail_v, rep("#e65100", length(fail_v))),
                          fontWeight = "bold")
    }
    dt
  }

  observeEvent(input$run_cfa_inv_btn, {
    req(rv$df, input$cfa_inv_group_var)
    group_var <- input$cfa_inv_group_var
    scope     <- input$cfa_inv_scope %||% "joint"

    if (scope == "factor") {
      req(rv$latent_vars, input$cfa_inv_factor_choice)
      fac  <- input$cfa_inv_factor_choice
      items <- rv$latent_vars[[fac]]
      if (length(items) < 2) { showNotification("Factor needs ≥ 2 items.", type="warning"); return() }
      model <- paste0(fac, " =~ ", paste(items, collapse = " + "))
    } else {
      req(rv$cfa_model)
      model <- rv$cfa_model
    }

    withProgress(message = "Running CFA invariance tests (all steps)...", value = 0.1, {
      setProgress(0.15, detail = "Configural model...")
      inv <- run_invariance_tests(model, rv$df, group_var, rv$ordinal_cols,
                                   rv$estimator, rv$missing_choice, type = "cfa")
      setProgress(0.7, detail = "Summarising...")
      summ <- summarise_invariance(inv)
      setProgress(0.95)
    })

    failed_steps <- names(summ$step_errors)
    if (length(failed_steps) > 0) {
      for (nm in failed_steps) {
        showNotification(
          sprintf("Invariance step '%s' failed: %s. Results shown in yellow — interpret with caution.",
                  nm, summ$step_errors[[nm]]),
          type = "warning", duration = 20
        )
      }
    }

    inv_interp <- interpret_invariance(summ$diff_table)
    rv$invariance_result <- c(
      summ[c("fit_table","diff_table","fits")],
      list(conclusion            = inv_interp$text,
           inv_level_decisions   = inv_interp$level_decisions,
           structural_comparison = NULL,
           group_var             = group_var,
           step_errors           = summ$step_errors,
           categorical           = inv$categorical,
           model                 = inv$model,
           type                  = inv$type)
    )
    n_ok    <- sum(rv$invariance_result$fit_table$Status != "FAILED")
    n_total <- nrow(rv$invariance_result$fit_table)
    showNotification(
      sprintf("CFA invariance tests complete (%d/%d steps succeeded).", n_ok, n_total),
      type = if (n_ok == n_total) "message" else "warning"
    )
  })

  output$cfa_inv_fit_table <- renderDT({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    render_inv_fit_dt(rv$invariance_result$fit_table)
  })
  output$cfa_inv_diff_table <- renderDT({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    render_inv_diff_dt(rv$invariance_result$diff_table)
  })
  output$cfa_inv_interpret_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$conclusion)
    txt  <- rv$invariance_result$conclusion
    decs <- rv$invariance_result$inv_level_decisions
    is_cat <- isTRUE(rv$invariance_result$categorical)
    descs_local <- if (is_cat) list(
      Configural = "Same factor structure across groups; loadings/thresholds may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and thresholds equal; latent mean comparisons valid.",
      Strict     = "Loadings, thresholds, and residual variances all equal across groups."
    ) else list(
      Configural = "Same factor structure across groups; loadings/intercepts may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and intercepts equal; latent mean comparisons valid.",
      Strict     = "Loadings, intercepts, and residual variances all equal across groups."
    )
    param_note <- if (is_cat)
      div(class = "alert alert-info", style = "font-size:0.85em; padding:6px 10px;",
        "Ordinal/categorical indicators detected: Scalar constrains ", tags$b("thresholds"),
        " (not intercepts), and Strict uses ", tags$b("'theta' parameterization"),
        " so residual variances are meaningfully constrained ",
        tags$a(href = "https://doi.org/10.1080/10705511.2019.1602776", target = "_blank",
               style = "color:inherit;", "(Svetina, Rutkowski, & Rutkowski, 2020)"), ".")
    else NULL
    make_inv_level_cards <- function(decs) {
      if (is.null(decs)) return(NULL)
      tagList(lapply(names(decs), function(lv) {
        d      <- decs[[lv]]
        status <- d$status %||% "untestable"
        icon_lbl <- switch(status,
          supported         = "✓ Supported (ΔCFI/ΔRMSEA criteria met)",
          supported_caution = "⚠ Criteria met but prior level rejected — see caution",
          rejected          = "✗ Not supported (ΔCFI/ΔRMSEA criteria — NOT Δχ² p-value)",
          untestable        = "— Not testable (model failed or not tested)"
        )
        bg_col     <- switch(status,
          supported         = "#e8f5e9",
          supported_caution = "#fff8e1",
          rejected          = "#ffebee",
          "#f5f5f5")
        border_col <- switch(status,
          supported         = "#2e7d32",
          supported_caution = "#f57f17",
          rejected          = "#c62828",
          "#9e9e9e")
        div(style = sprintf(
              "background:%s; border-left:4px solid %s; padding:8px 12px; margin:4px 0; border-radius:4px;",
              bg_col, border_col),
          tags$b(lv), " — ", icon_lbl, br(),
          tags$small(descs_local[[lv]] %||% ""),
          if (!is.null(d$reason) && nzchar(d$reason))
            tags$small(class = "hint", style = "display:block; margin-top:3px;",
                       paste0("[", d$reason, "]"))
        )
      }))
    }
    level_cards <- make_inv_level_cards(decs)
    crit_note   <- div(class = "alert alert-warning", style = "font-size:0.85em; padding:6px 10px;",
      tags$b("Decision criteria:"),
      " Verdict is based on |ΔCFI| > .01 (Cheung & Rensvold, 2002) and ΔRMSEA > .015 (Chen, 2007). ",
      tags$b("Δχ² p-value is NOT used for the verdict"), " — it is shown for completeness only, ",
      "as it is sensitive to sample size."
    )
    tagList(
      param_note,
      crit_note,
      div(class = "alert alert-info", style = "white-space: pre-wrap;", txt),
      if (!is.null(level_cards)) tagList(h6("Per-level decisions:"), level_cards)
    )
  })

  # Post-invariance structural comparison panel (CFA tab)
  output$cfa_struct_compare_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$group_var)
    has_sem <- !is.null(rv$sem_model) && nzchar(trimws(rv$sem_model))
    div(class = "result-card",
      h6("Compare structural paths across groups (post-invariance moderation test)"),
      if (!has_sem) {
        div(class = "alert alert-warning",
          "No SEM model found. Build and fit a structural model in Tab 4 first, then return here to compare paths across groups.")
      } else {
        tagList(
          tags$p(class = "hint",
            "Tests whether regression paths differ by group (group as moderator).",
            " Uses metric-invariant measurement; constrains structural paths and tests via LRT.",
            " Significant result (p < .05) = structural paths differ across groups."),
          actionButton("run_struct_compare_btn", "Run Structural Comparison",
                       class = "btn-warning btn-block"),
          br(),
          uiOutput("struct_compare_result_ui")
        )
      }
    )
  })

  # ── Measurement Invariance — SEM level ────────────────────────────────────

  observeEvent(input$run_sem_inv_btn, {
    req(rv$df, input$sem_inv_group_var, rv$sem_model)
    group_var <- input$sem_inv_group_var
    inv_type  <- input$sem_inv_type %||% "sem"

    withProgress(message = sprintf("Running %s invariance tests (all steps)...", toupper(inv_type)),
                 value = 0.1, {
      setProgress(0.15, detail = "Configural model...")
      inv <- run_invariance_tests(rv$sem_model, rv$df, group_var, rv$ordinal_cols,
                                   rv$estimator, rv$missing_choice, type = inv_type)
      setProgress(0.7, detail = "Summarising...")
      summ <- summarise_invariance(inv)
      setProgress(0.95)
    })

    failed_steps <- names(summ$step_errors)
    if (length(failed_steps) > 0) {
      for (nm in failed_steps) {
        showNotification(
          sprintf("Invariance step '%s' failed: %s. Shown in yellow — interpret with caution.",
                  nm, summ$step_errors[[nm]]),
          type = "warning", duration = 20
        )
      }
    }

    inv_interp <- interpret_invariance(summ$diff_table)
    rv$invariance_result <- c(
      summ[c("fit_table","diff_table","fits")],
      list(conclusion            = inv_interp$text,
           inv_level_decisions   = inv_interp$level_decisions,
           structural_comparison = NULL,
           group_var             = group_var,
           step_errors           = summ$step_errors,
           categorical           = inv$categorical,
           model                 = inv$model,
           type                  = inv$type)
    )
    n_ok    <- sum(rv$invariance_result$fit_table$Status != "FAILED")
    n_total <- nrow(rv$invariance_result$fit_table)
    showNotification(
      sprintf("Invariance tests complete (%d/%d steps succeeded).", n_ok, n_total),
      type = if (n_ok == n_total) "message" else "warning"
    )
  })

  output$sem_inv_fit_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    tagList(
      h6("Fit indices by model:"),
      DTOutput("sem_inv_fit_table_out"),
      br()
    )
  })
  output$sem_inv_fit_table_out <- renderDT({
    req(rv$invariance_result, rv$invariance_result$fit_table)
    render_inv_fit_dt(rv$invariance_result$fit_table)
  })
  output$sem_inv_diff_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    tagList(
      h6("Difference tests (primary: ΔCFI > .01; chi-sq is sensitive to N — see Note column):"),
      DTOutput("sem_inv_diff_table_out"),
      br()
    )
  })
  output$sem_inv_diff_table_out <- renderDT({
    req(rv$invariance_result, rv$invariance_result$diff_table)
    render_inv_diff_dt(rv$invariance_result$diff_table)
  })
  output$sem_inv_interpret_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$conclusion)
    txt  <- rv$invariance_result$conclusion
    decs <- rv$invariance_result$inv_level_decisions
    is_cat <- isTRUE(rv$invariance_result$categorical)
    descs_local <- if (is_cat) list(
      Configural = "Same factor structure across groups; loadings/thresholds may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and thresholds equal; latent mean comparisons valid.",
      Strict     = "Loadings, thresholds, and residual variances all equal across groups."
    ) else list(
      Configural = "Same factor structure across groups; loadings/intercepts may differ.",
      Metric     = "Factor loadings equal across groups; correlations/regressions comparable.",
      Scalar     = "Loadings and intercepts equal; latent mean comparisons valid.",
      Strict     = "Loadings, intercepts, and residual variances all equal across groups."
    )
    param_note <- if (is_cat)
      div(class = "alert alert-info", style = "font-size:0.85em; padding:6px 10px;",
        "Ordinal/categorical indicators detected: Scalar constrains ", tags$b("thresholds"),
        " (not intercepts), and Strict uses ", tags$b("'theta' parameterization"),
        " so residual variances are meaningfully constrained ",
        tags$a(href = "https://doi.org/10.1080/10705511.2019.1602776", target = "_blank",
               style = "color:inherit;", "(Svetina, Rutkowski, & Rutkowski, 2020)"), ".")
    else NULL
    make_inv_level_cards <- function(decs) {
      if (is.null(decs)) return(NULL)
      tagList(lapply(names(decs), function(lv) {
        d      <- decs[[lv]]
        status <- d$status %||% "untestable"
        icon_lbl <- switch(status,
          supported         = "✓ Supported (ΔCFI/ΔRMSEA criteria met)",
          supported_caution = "⚠ Criteria met but prior level rejected — see caution",
          rejected          = "✗ Not supported (ΔCFI/ΔRMSEA criteria — NOT Δχ² p-value)",
          untestable        = "— Not testable (model failed or not tested)"
        )
        bg_col     <- switch(status,
          supported         = "#e8f5e9",
          supported_caution = "#fff8e1",
          rejected          = "#ffebee",
          "#f5f5f5")
        border_col <- switch(status,
          supported         = "#2e7d32",
          supported_caution = "#f57f17",
          rejected          = "#c62828",
          "#9e9e9e")
        div(style = sprintf(
              "background:%s; border-left:4px solid %s; padding:8px 12px; margin:4px 0; border-radius:4px;",
              bg_col, border_col),
          tags$b(lv), " — ", icon_lbl, br(),
          tags$small(descs_local[[lv]] %||% ""),
          if (!is.null(d$reason) && nzchar(d$reason))
            tags$small(class = "hint", style = "display:block; margin-top:3px;",
                       paste0("[", d$reason, "]"))
        )
      }))
    }
    level_cards <- make_inv_level_cards(decs)
    crit_note   <- div(class = "alert alert-warning", style = "font-size:0.85em; padding:6px 10px;",
      tags$b("Decision criteria:"),
      " Verdict is based on |ΔCFI| > .01 (Cheung & Rensvold, 2002) and ΔRMSEA > .015 (Chen, 2007). ",
      tags$b("Δχ² p-value is NOT used for the verdict"), " — it is shown for completeness only, ",
      "as it is sensitive to sample size."
    )
    tagList(
      h6("Interpretation:"),
      param_note,
      crit_note,
      div(class = "alert alert-info", style = "white-space: pre-wrap;", txt),
      if (!is.null(level_cards)) tagList(h6("Per-level decisions:"), level_cards)
    )
  })
  output$sem_struct_compare_ui <- renderUI({
    req(rv$invariance_result, rv$invariance_result$group_var)
    div(class = "result-card",
      h6("Compare structural paths across groups (post-invariance moderation test)"),
      tags$p(class = "hint",
        "Constrains structural (regression) paths to be equal across groups and tests against the metric model.",
        " Significant LRT (p < .05) means structural paths differ — group acts as moderator."),
      actionButton("run_struct_compare_btn", "Run Structural Comparison",
                   class = "btn-warning btn-block"),
      br(),
      uiOutput("struct_compare_result_ui")
    )
  })

  # Structural comparison observer (shared between CFA and SEM invariance tabs)
  observeEvent(input$run_struct_compare_btn, {
    req(rv$invariance_result, rv$df)
    if (is.null(rv$sem_model) || !nzchar(trimws(rv$sem_model))) {
      showNotification("Build and fit a SEM model in Tab 4 first.", type = "warning")
      return()
    }
    group_var <- rv$invariance_result$group_var
    withProgress(message = "Comparing structural paths across groups...", value = 0.2, {
      sc <- run_structural_comparison(rv$sem_model, rv$df, group_var, rv$ordinal_cols,
                                      rv$estimator, rv$missing_choice)
      setProgress(0.9)
    })
    if (!is.null(sc$error)) {
      showNotification(paste("Structural comparison failed:", sc$error), type = "error")
      return()
    }
    rv$invariance_result$structural_comparison <- sc
    showNotification("Structural comparison complete.", type = "message")
  })

  output$struct_compare_result_ui <- renderUI({
    sc <- rv$invariance_result$structural_comparison
    if (is.null(sc)) return(NULL)
    if (!is.null(sc$error))
      return(div(class = "alert alert-danger", sc$error))

    lrt_ui <- if (!is.null(sc$lrt)) {
      lrt_df <- as.data.frame(sc$lrt)
      p_val2 <- tryCatch(lrt_df[["Pr(>Chisq)"]][2], error = function(e) NA)
      tagList(
        h6("LRT: metric model vs. structurally constrained model"),
        tableOutput("struct_compare_lrt_table"),
        if (!is.na(p_val2) && p_val2 < .05)
          div(class = "alert alert-warning",
              "Significant difference (p < .05): structural paths differ across groups — the grouping variable acts as a moderator.")
        else
          div(class = "alert alert-success",
              "No significant difference: structural paths do not significantly differ across groups.")
      )
    } else p("LRT could not be computed.")

    params_ui <- if (!is.null(sc$params)) {
      struct_params <- sc$params[sc$params$op == "~", ]
      tagList(
        h6("Group-specific structural path coefficients (standardised):"),
        DTOutput("struct_compare_params_dt")
      )
    } else NULL

    tagList(lrt_ui, br(), params_ui)
  })

  output$struct_compare_lrt_table <- renderTable({
    sc <- rv$invariance_result$structural_comparison
    req(!is.null(sc), !is.null(sc$lrt))
    as.data.frame(sc$lrt)
  }, rownames = TRUE)

  output$struct_compare_params_dt <- renderDT({
    sc <- rv$invariance_result$structural_comparison
    req(!is.null(sc), !is.null(sc$params))
    params <- sc$params[sc$params$op == "~", ]
    params <- apa_format_table(params)
    datatable(params, options = list(dom = "t", pageLength = 20), rownames = FALSE)
  })

  # ── Tab 3⑤: Dimensionality / model comparison ─────────────────────────────

  output$dim_subfactor_select_ui <- renderUI({
    req(rv$latent_vars)
    checkboxGroupInput("dim_subfactors", "Sub-factors to compare (select ≥ 2):",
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

    fit_table <- get_dimensionality_fit_table(fits)
    lrt_table <- run_dimensionality_lrt(fits)

    ecv_result <- NULL; puc <- NA_real_; omega_tbl <- NULL; omega_h <- NA_real_
    if (!is.null(fits[["Bifactor"]])) {
      ecv_result <- compute_ecv(fits[["Bifactor"]], gen_name, subfactor_items)
      puc        <- compute_puc(subfactor_items)
      omega_tbl  <- get_model_implied_reliability(fits[["Bifactor"]])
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
    showNotification("Dimensionality comparison complete.", type = "message")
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
    if (is.null(rv$dim_compare$puc) || is.na(rv$dim_compare$puc)) return(NULL)
    tagList(
      br(),
      p(tags$b("PUC = "), sprintf("%.3f", rv$dim_compare$puc),
        if (!is.na(rv$dim_compare$omega_h))
          tagList(tags$b("  |  ωH (general factor) = "), sprintf("%.3f", rv$dim_compare$omega_h))
        else NULL),
      h6("Model-implied reliability for the bifactor solution (semTools):"),
      DTOutput("dim_omega_full_table")
    )
  })

  output$dim_omega_full_table <- renderDT({
    req(rv$dim_compare, rv$dim_compare$omega_tbl, is.data.frame(rv$dim_compare$omega_tbl))
    datatable(rv$dim_compare$omega_tbl, options = list(dom = "t", pageLength = 10), rownames = FALSE)
  })

  output$dim_interpretation_ui <- renderUI({
    req(rv$dim_compare)
    v       <- rv$dim_compare$verdict
    ecv     <- if (!is.null(rv$dim_compare$ecv_result)) rv$dim_compare$ecv_result$overall else NA_real_
    puc     <- rv$dim_compare$puc %||% NA_real_
    omega_h <- rv$dim_compare$omega_h %||% NA_real_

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
          "beyond the general factor — check ωHS (hierarchical omega subscale) for each sub-factor in the table ",
          "above; values noticeably above 0 suggest that subscale is not fully redundant with the total score.")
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
        tags$li("Bifactor and second-order models with fewer than 3 items per group factor, or small samples, are ",
                "prone to non-convergence, negative variances (Heywood cases), or unstable estimates ",
                cite("https://doi.org/10.1177/0013164413495237", "(Wolf, Harrington, Clark, & Miller, 2013)"),
                " — check the Status column above."),
        tags$li("The Bifactor-vs-Correlated and Bifactor-vs-Second-order comparisons are ", tags$b("not"),
                " strictly nested (bifactor forces group factors orthogonal, while the correlated model lets them ",
                "covary freely) — no χ² test is shown for those pairs; compare via AIC/BIC/CFI/RMSEA instead ",
                cite("https://doi.org/10.1207/s15327906mbr4102_5", "(Chen, West, & Sousa, 2006)"), ".")
      )
    )

    tagList(
      div(style = sprintf("border-left:4px solid %s; padding:6px 12px; background:#fafafa;", headline_col),
          tags$b(headline)),
      br(), body, general_caveats
    )
  })

  output$dim_diagram_plot <- renderPlot({
    req(rv$dim_compare, input$dim_diagram_choice)
    f <- rv$dim_compare$fits[[input$dim_diagram_choice]]
    req(f)
    tryCatch(draw_sem_diagram(f), error = function(e) {
      plot.new(); text(0.5, 0.5, paste("Diagram error:", e$message), cex = 0.9)
    })
  }, height = 600, res = 100)

  output$download_dim_results <- downloadHandler(
    filename = function() paste0("dimensionality_comparison_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = function(file) {
      req(rv$dim_compare)
      tryCatch({
        out_dir <- generate_dimensionality_output_dir(rv$dim_compare)
        robust_zip(file, out_dir)
      }, error = function(e) {
        showNotification(paste("Export error:", e$message), type = "error", duration = 20)
        writeLines(c("Export error:", e$message), file)
      })
    }
  )

  # ── Tab 6: Export ──────────────────────────────────────────────────────────

  output$download_results <- downloadHandler(
    filename = function() paste0("sempathy_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content  = function(file) {
      req(rv$sem_fit)
      tryCatch({
        out_dir <- generate_output_dir(
          list(fit = rv$sem_fit, model_string = rv$sem_model %||% "",
               estimator = rv$estimator, missing_method = rv$missing_choice),
          rv$cfa_extra %||% character(0),
          modsem_result     = rv$modsem_result,
          med_result        = rv$med_result,
          multipath_result  = rv$multipath_result,
          slopes_result     = rv$simple_slopes,
          jn_result         = rv$jn_result,
          invariance_result = rv$invariance_result
        )
        robust_zip(file, out_dir)
      }, error = function(e) {
        showNotification(paste("Export error:", e$message), type = "error", duration = 30)
        writeLines(c("Export error — see below:", e$message), file)
      })
    }
  )

  output$download_replication_script <- downloadHandler(
    filename = function() paste0("sempathy_replication_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".R"),
    content  = function(file) {
      tryCatch({
        writeLines(generate_replication_script(rv), file)
      }, error = function(e) {
        showNotification(paste("Replication script export error:", e$message), type = "error", duration = 30)
        writeLines(c("# Export error:", paste("#", e$message)), file)
      })
    }
  )

  output$download_apa_report <- downloadHandler(
    filename = function() paste0("sempathy_apa_report_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".docx"),
    content  = function(file) {
      if (!requireNamespace("officer", quietly = TRUE) || !requireNamespace("flextable", quietly = TRUE)) {
        showNotification(
          "The APA report requires the 'officer' and 'flextable' packages, which are not installed.",
          type = "error", duration = 30)
        writeLines("APA report unavailable: the 'officer' and 'flextable' R packages are not installed on this server.",
                   file)
        return()
      }
      tryCatch({
        generate_apa_report(rv, file)
      }, error = function(e) {
        showNotification(paste("APA report export error:", e$message), type = "error", duration = 30)
      })
    }
  )

  make_session_list <- function(include_data = TRUE) {
    saved <- reactiveValuesToList(rv)
    if (!include_data) saved$df <- NULL
    # Remove non-serializable lavaan objects from model_registry to keep .rds small
    if (!is.null(saved$model_registry)) {
      saved$model_registry <- lapply(saved$model_registry, function(e) {
        e$fit <- NULL; e
      })
    }
    # Same for the dimensionality comparison — drop the 4 fitted lavaan objects;
    # re-run 'Run Model Comparison' after restoring to regenerate diagrams/exports.
    if (!is.null(saved$dim_compare)) {
      saved$dim_compare$fits <- NULL
    }
    saved
  }

  output$save_session_with_data <- downloadHandler(
    filename = function() paste0("sempathy_session_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"),
    content  = function(file) saveRDS(make_session_list(TRUE), file)
  )

  output$save_session_without_data <- downloadHandler(
    filename = function() paste0("sempathy_session_nodata_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"),
    content  = function(file) saveRDS(make_session_list(FALSE), file)
  )

  # ── Shared fit display helper ─────────────────────────────────────────────

  fit_row_ui <- function(fi, label = "") {
    status    <- evaluate_fit(fi)
    badge_col <- switch(status, GOOD = "#2e7d32", ACCEPTABLE = "#e65100", "#c62828")
    s   <- function(v, f = "%.3f") if (is.na(v)) "—" else sprintf(f, v)
    rmsea_str <- if (!is.na(fi$rmsea_lower))
      sprintf("%.3f [%.3f-%.3f]", fi$rmsea, fi$rmsea_lower, fi$rmsea_upper)
    else s(fi$rmsea)
    chi_str <- if (!is.na(fi$chisq))
      sprintf("chi2(%.0f) = %.2f, p = %s", fi$df, fi$chisq,
              if (!is.na(fi$pvalue) && fi$pvalue < .001) "< .001" else s(fi$pvalue))
    else "—"

    # Per-metric color helper: returns green/orange/red based on threshold
    metric_col <- function(val, good_thresh, acc_thresh, higher_is_better = TRUE) {
      if (is.na(val)) return("#888888")
      if (higher_is_better) {
        if (val >= good_thresh) "#2e7d32" else if (val >= acc_thresh) "#e65100" else "#c62828"
      } else {
        if (val <= good_thresh) "#2e7d32" else if (val <= acc_thresh) "#e65100" else "#c62828"
      }
    }
    metric_span <- function(label, val_str, col) {
      div(style = sprintf("border-left:4px solid %s; padding:4px 8px; margin:2px 0;", col),
        tags$b(label), br(),
        span(style = sprintf("color:%s; font-weight:bold;", col), val_str)
      )
    }

    cfi_col   <- metric_col(fi$cfi,   0.95, 0.90, TRUE)
    tli_col   <- metric_col(fi$tli,   0.95, 0.90, TRUE)
    rmsea_col <- metric_col(fi$rmsea, 0.06, 0.08, FALSE)
    srmr_col  <- metric_col(fi$srmr,  0.08, 0.10, FALSE)

    wellPanel(
      fluidRow(
        column(12,
          span(style = sprintf(
            "background:%s; color:#fff; padding:3px 10px; border-radius:4px; font-weight:bold;",
            badge_col), status),
          if (nchar(label) > 0) span(style = "margin-left:10px; font-weight:bold;", label),
          span(style = "margin-left:12px; font-size:11px; color:#888;",
               "Green ≥ good threshold | Orange = acceptable | Red = poor")
        )
      ),
      br(),
      fluidRow(
        column(3, metric_span("CFI", s(fi$cfi), cfi_col)),
        column(3, metric_span("TLI", s(fi$tli), tli_col)),
        column(3, metric_span("RMSEA [90% CI]", rmsea_str, rmsea_col)),
        column(3, metric_span(fi$srmr_label, s(fi$srmr), srmr_col))
      ),
      fluidRow(column(12, tags$b("chi2: "), chi_str)),
      fluidRow(column(12, em(class = "hint", interpret_fit(fi))))
    )
  }
}

shinyApp(ui, server)
