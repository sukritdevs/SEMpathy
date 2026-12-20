#' @include helpers_ui_system.R
NULL

scalesUI <- function(id) {
  ns <- NS(id)
  tagList(
    tabsetPanel(id = ns("scales_tabs"), type = "pills",

      tabPanel("Scales & reliability", value = "tab_scales_main",
        div(class = "sem-step-intro",
          span(class = "sem-eyebrow", "STEP 02 · DEFINE MEASURES"),
          h3("Build and review your measures"),
          p("Confirm detected groups, add custom latent variables, and inspect reliability before modeling.")
        ),
        fluidRow(
          column(4,
            div(class = "sem-card scale-actions-card",
              h4("Confirm and calculate"),
              p(class = "hint", "Confirm applies your scale choices and reverse coding."),
              actionButton(ns("confirm_scales_btn"), "Confirm scales", class = "btn-primary btn-block"),
              hr(),
              h5("Reliability method"),
              radioButtons(ns("reliability_type"), NULL,
                choices = c("Alpha" = "alpha", "Omega" = "omega", "Both" = "both"),
                selected = "both", inline = TRUE
              ),
              actionButton(ns("calc_reliability_btn"), "Calculate reliability", class = "btn-info btn-block"),
              div(class = "scale-next-actions",
                actionButton(ns("goto_totals_btn"), "Compute totals", class = "btn-default btn-sm"),
                actionButton(ns("goto_cfa_from_scales_btn"), "Go to CFA", class = "btn-default btn-sm")
              )
            )
          ),
          column(8,
            div(class = "sem-card custom-lv-builder",
              div(class = "sem-card-heading",
                div(h4("Create a custom latent variable"),
                  p(class = "hint", "Name the measure, then search and select its items. The add button stays with the form.")),
                tags$span(class = "sem-step-badge", "Custom")
              ),
              textInput(ns("custom_lv_name"), "Latent variable name", placeholder = "e.g. Depression"),
              uiOutput(ns("custom_lv_items_ui")),
              actionButton(ns("add_custom_lv_btn"), "Add latent variable", class = "btn-primary"),
              tags$small(class = "hint custom-lv-name-note",
                "Names are converted to lavaan-safe IDs when needed; your item labels remain unchanged.")
            )
          )
        ),
        uiOutput(ns("reverse_coding_ui")),
        div(class = "sem-card scale-config-card",
          div(class = "sem-card-heading",
            div(h4("Detected scales"), p(class = "hint", "Review items, rename factors, or exclude groups before confirming.")),
            tags$span(class = "sem-step-badge", "Review")
          ),
          uiOutput(ns("lv_accordion_ui"))
        ),
        uiOutput(ns("custom_lv_list_ui")),
        uiOutput(ns("reliability_results_ui"))
      ),

      tabPanel("Scale scores", value = "tab_scales_totals",
        unless_flag("has_scales", empty_state("Confirm your scales first", "Scores are added up from the items of each confirmed scale.", motif = FALSE)),
        when_flag("has_scales",
          div(class = "sem-rail-layout is-left",
            tags$aside(class = "sem-rail",
              div(class = "sem-card totals-control-card",
                h2("Compute scores"),
                uiOutput(ns("totals_lv_list_ui")),
                radioButtons(ns("totals_type"), "Type of score",
                  choices = c("Mean" = "mean", "Sum" = "sum", "Both" = "both"), selected = "mean"),
                p(class = "hint", tags$b("Missing answers. "),
                  "A sum is left blank for anyone who skipped even one item of that scale, because adding",
                  "fewer items gives a lower total that cannot be compared with a full one. Blank means",
                  "no score, not zero. A mean uses the items the person did answer."),
                actionButton(ns("compute_totals_btn"), "Compute and add scores", class = "btn-primary btn-block")),
              guide("Do I need scores for SEM?",
                p("No. SEM works from the individual items, and that is its advantage: it separates what the items share from measurement error. Scores mix the two."))),
            div(class = "sem-rail-main",
              unless_flag("has_totals", empty_state("No scores yet", "Computed columns will appear here, with a note about any blanks.", motif = FALSE)),
              when_flag("has_totals",
                div(class = "sem-card totals-preview-card",
                  div(class = "sem-card-heading", h2("New score columns"),
                    downloadButton(ns("download_totals_btn"), "Download data with scores", class = "btn-outline-secondary")),
                  uiOutput(ns("totals_missing_ui")),
                  DTOutput(ns("totals_preview_table")),
                  actionButton(ns("goto_desc_btn"), "Describe these scores", class = "btn-link")))
            )
          )
        )
      ),

      tabPanel("Descriptives", value = "tab_scales_desc",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card desc-control-card",
              h2("Choose variables"),
              uiOutput(ns("desc_var_select_ui")),
              actionButton(ns("desc_sel_all_btn"), "Select all numeric", class = "btn-link"),
              actionButton(ns("desc_desel_all_btn"), "Clear", class = "btn-link"),
              actionButton(ns("run_desc_btn"), "Describe variables", class = "btn-primary btn-block"))),
          div(class = "sem-rail-main",
            unless_flag("has_descriptives", empty_state("Get to know your data",
              "Choose variables on the left to see averages, spread, correlations and how close each one is to a bell shape.", motif = FALSE)),
            when_flag("has_descriptives",
              div(class = "sem-card desc-results-card",
                h2("Descriptive statistics"),
                DTOutput(ns("desc_stats_table"))),
              div(class = "sem-card",
                h2("Pearson correlations"),
                p(class = "hint", "How closely two variables move together in a straight line, from -1 to 1."),
                DTOutput(ns("pearson_cor_table"))),
              tags$details(class = "sem-card",
                tags$summary("Spearman correlations"),
                p(class = "hint", "Based on ranks. Useful for ordinal or skewed variables."),
                DTOutput(ns("spearman_cor_table"))),
              tags$details(class = "sem-card",
                tags$summary("Normality checks"),
                p(class = "hint",
                  "Three tests and a rule of thumb. With a large sample the tests flag almost anything, so look at the size of skew and kurtosis too, and at the z-test column ",
                  tags$a(href = "https://doi.org/10.5395/rde.2013.38.1.52", target = "_blank", rel = "noopener", "(Kim, 2013)"), "."),
                DTOutput(ns("normality_table")),
                guide("Which test is which?",
                  p(tags$b("Shapiro-Wilk (SW)"), " is the standard general-purpose test and works best in small samples. ",
                    tags$b("Kolmogorov-Smirnov (KS)"), " compares the whole shape and is less sensitive. ",
                    tags$b("Anderson-Darling (AD)"), " gives more weight to the tails, where non-normality tends to matter most for SEM."))),
              tags$details(class = "sem-card",
                tags$summary("One-directional correlation tests"),
                radioButtons(ns("cor_dir_mode"), "Predicted direction",
                  choices = c("Observed direction" = "auto", "Positive" = "positive", "Negative" = "negative"),
                  selected = "auto", inline = TRUE),
                h3("Pearson"), DTOutput(ns("pearson_dir_table")),
                h3("Spearman"), DTOutput(ns("spearman_dir_table")))
            )
          )
        )
      )
    )
  )
}
