#' @include helpers_ui_system.R
NULL

# Rendered as a sub-tab inside mod_cfa.R's "cfa_phase_tabs" pill-set (see
# cfaUI()'s "⑤ Dimensionality" tabPanel) — this module has no top-level page
# of its own, matching where dimensionality analysis has always lived in the
# workflow. It was previously embedded directly inside mod_cfa.R with no
# separate UI file at all; server_dimensionality.R already existed standalone.
dimensionalityUI <- function(id) {
  ns <- NS(id)
  tagList(
    br(),
    fluidRow(
      column(4,
        wellPanel(
          h5("Compare competing structures for a scale"),
          tags$p(class = "hint",
            "Select 2+ already-defined factors that represent sub-dimensions of one overall ",
            "construct (e.g. subscales of a single questionnaire). Items must not be shared ",
            "across the selected factors (independent cluster basis)."),
          uiOutput(ns("dim_subfactor_select_ui")),
          textInput(ns("dim_general_name"), "General/overall factor name:", "General"),
          textInput(ns("dim_higher_name"),  "Second-order factor name:",    "Higher"),
          actionButton(ns("run_dim_compare_btn"), "Run Model Comparison", class = "btn-success btn-block"),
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
        DTOutput(ns("dim_fit_table")),
        tags$p(class = "hint",
          "AIC/BIC are only available under ML/MLR estimation (shown as — otherwise). Lower is better; ",
          "a difference of ~4-7 indicates considerably less support for the higher-AIC model, >10 = essentially none ",
          tags$a(href = "https://doi.org/10.1177/0049124104268644", target = "_blank", style = "color:inherit;",
                 "(Burnham & Anderson, 2004)"), "."),
        br(),
        h5("Nested model comparisons (χ² difference tests)"),
        tags$p(class = "hint",
          "Reported only where one model is a genuine constrained special case of the other — see the note ",
          "below. Second-order is a proportionality-constrained Bifactor model, so that pair is tested ",
          tags$a(href = "https://doi.org/10.1007/BF02294531", target = "_blank", style = "color:inherit;",
                 "(Yung, Thissen, & McLeod, 1999)"),
          ". Bifactor vs. Correlated is ", tags$b("not"), " nested, so no χ² test is shown for that pair ",
          tags$a(href = "https://doi.org/10.1207/s15327906mbr4102_5", target = "_blank", style = "color:inherit;",
                 "(Chen, West, & Sousa, 2006)"),
          ". With three sub-factors, Second-order and Correlated are equivalent and cannot be tested."),
        DTOutput(ns("dim_lrt_table")),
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
                 "Reise (2012)"), ".", tags$br(),
          tags$b("ωHS"), " (omega hierarchical subscale): reliability of a subscale score that is due to its ",
          "specific factor alone, after the general factor is partialled out. ", tags$b("ωs"), " is the ",
          "subscale's total omega (general + specific) ",
          tags$a(href = "https://doi.org/10.1037/met0000045", target = "_blank", style = "color:inherit;",
                 "(Rodriguez et al., 2016)"), ". For ordinal items these describe the latent response variables."
        ),
        DTOutput(ns("dim_ecv_table")),
        uiOutput(ns("dim_omega_ui")),
        br(),
        h5("Interpretation & recommendation"),
        uiOutput(ns("dim_interpretation_ui")),
        br(),
        h5("Path diagrams"),
        selectInput(ns("dim_diagram_choice"), "Show diagram for:", choices = character(0)),
        tags$details(class = "sem-diagram-settings",
          tags$summary("Customize path diagram"),
          diagram_settings_inputs(ns, "dim")),
        plotOutput(ns("dim_diagram_plot"), height = "600px"),
        br(),
        downloadButton(ns("download_dim_results"), "Export Dimensionality Comparison (ZIP)",
                       class = "btn-default")
      )
    )
  )
}
