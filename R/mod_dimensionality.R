#' @include helpers_ui_system.R
NULL

# Rendered as a sub-tab inside mod_cfa.R's "cfa_phase_tabs" pill-set; this module has no
# top-level page of its own.
dimensionalityUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "sem-rail-layout is-left",
      tags$aside(class = "sem-rail",
        div(class = "sem-card",
          h2("One construct or several?"),
          p(class = "hint", "Optional. Compares four ways your scales could fit together, which tells you whether a total score makes sense."),
          uiOutput(ns("dim_subfactor_select_ui")),
          actionButton(ns("run_dim_compare_btn"), "Compare structures", class = "btn-primary btn-block"),
          tags$details(class = "sem-inline-details",
            tags$summary("Name the broad factors"),
            textInput(ns("dim_general_name"), "General factor", "General"),
            textInput(ns("dim_higher_name"), "Second-order factor", "Higher"))),
        guide("Which four structures?",
          tags$ol(
            tags$li(tags$b("Unidimensional:"), " every item measures one thing."),
            tags$li(tags$b("Correlated:"), " separate scales that are related."),
            tags$li(tags$b("Second-order:"), " one broad factor sits above the scales."),
            tags$li(tags$b("Bifactor:"), " every item measures one general thing plus its own scale.")),
          p("Each item may belong to only one of the scales you pick."), refs = "rodriguez")),
      div(class = "sem-rail-main",
        unless_flag("has_dimensionality", empty_state("Let the structures compete",
          "Tick two or more scales that belong to the same broad construct, then compare. You will get a recommendation with its reasons.")),
        when_flag("has_dimensionality",
          div(class = "sem-card",
            h2("Recommendation"),
            uiOutput(ns("dim_interpretation_ui"))),
          div(class = "sem-card",
            h2("How well each structure fits"),
            DTOutput(ns("dim_fit_table")),
            p(class = "hint",
              "Lower AIC and BIC are better. They exist only for ML and MLR. A gap of 4 to 7 is considerable, and over 10 is decisive ",
              tags$a(href = "https://doi.org/10.1177/0049124104268644", target = "_blank", rel = "noopener", "(Burnham & Anderson, 2004)"), "."),
            h3("Difference tests"),
            DTOutput(ns("dim_lrt_table")),
            guide("Why are some pairs not tested?",
              p("A chi-square difference test needs one model to be a stricter version of the other. Second-order is a constrained bifactor model ",
                tags$a(href = "https://doi.org/10.1007/BF02294531", target = "_blank", rel = "noopener", "(Yung, Thissen, & McLeod, 1999)"),
                ", so that pair is tested. Bifactor and correlated are not nested ",
                tags$a(href = "https://doi.org/10.1207/s15327906mbr4102_5", target = "_blank", rel = "noopener", "(Chen, West, & Sousa, 2006)"), "."),
              p("With three scales, second-order and correlated are the same model in disguise and cannot be told apart."))),
          div(class = "sem-card",
            h2("Is a total score enough?"),
            DTOutput(ns("dim_ecv_table")),
            uiOutput(ns("dim_omega_ui")),
            guide("What are ECV, PUC and \u03c9H?",
              p(tags$b("ECV"), " is the share of common variance that belongs to the general factor. ",
                tags$b("PUC"), " is the share of item pairs that reflect only the general factor. When PUC is .70 to .80 or more, a high ECV can be trusted."),
              p(tags$b("\u03c9H"), " is the reliability of the total score due to the general factor alone. ",
                tags$b("\u03c9HS"), " is what a subscale adds beyond it, and ", tags$b("\u03c9s"), " is the subscale's total reliability. For ordinal items these describe the latent responses."),
              p("See also ", tags$a(href = "https://doi.org/10.1007/s11336-003-0974-7", target = "_blank", rel = "noopener", "Zinbarg et al. (2005)"),
                " and ", tags$a(href = "https://doi.org/10.1080/00273171.2012.715555", target = "_blank", rel = "noopener", "Reise (2012)"), "."),
              refs = "rodriguez")),
          div(class = "sem-card sem-diagram-card",
            h2("Path diagrams"),
            selectInput(ns("dim_diagram_choice"), "Structure to show", choices = character(0)),
            plotOutput(ns("dim_diagram_plot"), height = "600px"),
            tags$details(class = "sem-diagram-settings",
              tags$summary("Change how the diagram looks"),
              diagram_settings_inputs(ns, "dim"))),
          div(class = "sem-next-row",
            downloadButton(ns("download_dim_results"), "Download this comparison", class = "btn-outline-secondary")))
      )
    )
  )
}
