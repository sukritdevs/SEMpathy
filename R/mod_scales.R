#' @include helpers_ui_system.R
NULL

scalesUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("STEP 2 · SCALES", "Scales and reliability",
      "Indicator sets, reverse keying, internal consistency, composite scores and descriptives."),
    tabsetPanel(id = ns("scales_tabs"), type = "pills",

      tabPanel("Scales and reliability", value = "tab_scales_main",
        div(class = "sem-rail-layout",
          div(class = "sem-rail-main",
            uiOutput(ns("reverse_coding_ui")),
            div(class = "sem-card scale-config-card",
              h2("Indicator sets"),
              p(class = "hint", "Grouped by column-name prefix (SUP1 to SUP4). Open a set to rename it or drop indicators."),
              uiOutput(ns("lv_accordion_ui")),
              tags$details(class = "sem-inline-details",
                tags$summary("Define a scale manually"),
                p(class = "hint", "Use this when the questions of a scale do not share a name."),
                textInput(ns("custom_lv_name"), "Name of the scale", placeholder = "e.g. Depression"),
                uiOutput(ns("custom_lv_items_ui")),
                actionButton(ns("add_custom_lv_btn"), "Add this scale", class = "btn-outline-primary"))
            ),
            uiOutput(ns("custom_lv_list_ui")),
            uiOutput(ns("reliability_results_ui"))
          ),
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Confirm"),
              p(class = "hint", "Applies your choices and any reverse coding. Your original file is never changed, and you can confirm again at any time."),
              actionButton(ns("confirm_scales_btn"), "Confirm scales", class = "btn-primary btn-block")),
            when_flag("has_scales",
              div(class = "sem-card",
                h2("Reliability"),
                radioButtons(ns("reliability_type"), "Coefficient",
                  choices = c("\u03b1 and \u03c9" = "both", "\u03c9" = "omega", "\u03b1" = "alpha"), selected = "both", inline = TRUE),
                actionButton(ns("calc_reliability_btn"), "Calculate reliability", class = "btn-outline-primary btn-block"),
                tags$hr(),
                p(class = "hint", "Optional, for other software or simple analyses:"),
                actionButton(ns("goto_totals_btn"), "Compute composite scores", class = "btn-link"))),
            guide("Indicators and reliability",
              p("At least three indicators per factor keep a single-factor model over-identified. \u03b1 assumes equal loadings ",
                cite("cronbach", "mcneish", end = ";"), " \u03c9 does not ", cite("raykov_1997", "hayes_coutts", end = "."),
                " Very high values can signal redundant item content rather than better measurement."),
              p(class = "sem-plain", "A good scale asks about one thing in different words."))
          )
        )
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
