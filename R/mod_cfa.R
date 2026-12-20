#' @include mod_dimensionality.R
NULL

# Radio buttons whose options explain themselves: list(value = c("Label", "when to use it")).
described_radio <- function(inputId, label, options, selected) {
  radioButtons(inputId, label, selected = selected, width = "100%",
    choiceValues = names(options),
    choiceNames = lapply(unname(options), function(o)
      span(class = "sem-option", tags$strong(o[[1]]), span(class = "sem-option-text", o[[2]]))))
}

LOADINGS_HINT <- "Beta is the standardised loading: how strongly the item reflects its factor. .70 or more is strong, .40 to .69 moderate. Stars: *** p < .001, ** p < .01, * p < .05."

cfaUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("STEP 3 · MEASUREMENT MODEL", "Do your questions measure what you think?",
      "Confirmatory factor analysis (CFA) compares the groups you confirmed with the pattern in the answers. Settle this before testing any hypothesis."),
    uiOutput(ns("cfa_stale_ui")),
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
              "(Satorra & Bentler, 1994).", tags$br(),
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
              "(Enders, 2010).", tags$br(),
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
              "(Brown, 2015).", tags$br(),
              tags$b("Orthogonal:"), "Forces factors to be uncorrelated (r = 0). Rarely justified empirically ",
              tags$a(href = "https://doi.org/10.1037/1082-989X.4.3.272", target = "_blank",
                     style = "color:inherit;", "(Fabrigar et al., 1999)"), ".", tags$br(),
              tags$b("Higher-order:"), "A second-order factor explains covariance among first-order factors. Requires ≥ 3 first-order factors ",
              tags$a(href = "https://doi.org/10.1146/annurev-clinpsy-050718-095522", target = "_blank",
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

      tabPanel("Compare groups", value = "cfa_invariance",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Does it work the same for everyone?"),
              p(class = "hint", "Optional, but needed before you compare averages between groups."),
              selectInput(ns("cfa_inv_group_var"), "Column with the groups", choices = character(0)),
              radioButtons(ns("cfa_inv_scope"), "Model to test",
                           choices = c("Joint CFA" = "joint", "One factor" = "factor"), selected = "joint"),
              conditionalPanel(sprintf("input['%s'] == 'factor'", ns("cfa_inv_scope")), uiOutput(ns("cfa_inv_factor_ui"))),
              actionButton(ns("run_cfa_inv_btn"), "Test invariance", class = "btn-primary btn-block")),
            guide("What are the four steps?",
              p(tags$b("Configural:"), " the same questions form the same factors. ", tags$b("Metric:"), " and they count equally. ",
                tags$b("Scalar:"), " and people with the same standing give the same answers. ", tags$b("Strict:"), " and with the same precision."),
              p("Comparing averages needs scalar invariance. For ordinal items, scalar constrains thresholds, and strict uses the 'theta' parameterisation."),
              refs = c("cheung", "chen", "svetina"))),
          div(class = "sem-rail-main",
            unless_flag("has_invariance", empty_state("Check before you compare",
              "Pick the column that holds the groups. The test goes from loose to strict and tells you where it stops holding.")),
            when_flag("has_invariance",
              div(class = "sem-card", h2("How far does it hold?"), uiOutput(ns("cfa_inv_interpret_ui"))),
              tags$details(class = "sem-card",
                tags$summary("See the numbers"),
                h3("Fit of each step"), DTOutput(ns("cfa_inv_fit_table")),
                h3("Change between steps"),
                p(class = "hint", "A drop in CFI of more than .01 means the step does not hold. The chi-square test is shown but not used, because it depends on sample size."),
                DTOutput(ns("cfa_inv_diff_table"))),
              uiOutput(ns("cfa_struct_compare_ui"))))
        )
      ),

      tabPanel("Dimensionality", value = "cfa_dimensionality",
        dimensionalityUI(ns("dim")))
    )
  )
}
