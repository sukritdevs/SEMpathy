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

      tabPanel("Compute totals", value = "tab_scales_totals",
        div(class = "sem-step-intro",
          span(class = "sem-eyebrow", "STEP 02A · SCORE MEASURES"),
          h3("Compute scale scores"),
          p("Create mean or sum scores from the confirmed numeric items. Scores are added to the working dataset.")
        ),
        fluidRow(
          column(4,
            div(class = "sem-card totals-control-card",
              h4("Score settings"),
              uiOutput(ns("totals_lv_list_ui")),
              radioButtons(ns("totals_type"), "Score type",
                choices = c("Mean" = "mean", "Sum" = "sum", "Both" = "both"), selected = "mean"),
              p(class = "hint", tags$b("Missing answers. "),
                "A sum is left blank for anyone who skipped even one item of that measure, because adding",
                "fewer items gives a lower total that cannot be compared with a full one. Blank means",
                "no score, not zero. A mean uses the items the person did answer."),
              actionButton(ns("compute_totals_btn"), "Compute and add scores", class = "btn-success btn-block"),
              br(),
              downloadButton(ns("download_totals_btn"), "Download updated data", class = "btn-default btn-block")
            )
          ),
          column(8,
            div(class = "sem-card totals-preview-card",
              div(class = "sem-card-heading",
                div(h4("New score columns"), p(class = "hint", "Review the computed columns before continuing.")),
                actionButton(ns("goto_desc_btn"), "Continue to descriptives", class = "btn-primary btn-sm")
              ),
              uiOutput(ns("totals_missing_ui")),
              DTOutput(ns("totals_preview_table"))
            )
          )
        )
      ),

      tabPanel("Descriptives", value = "tab_scales_desc",
        div(class = "sem-step-intro",
          span(class = "sem-eyebrow", "STEP 02B · DESCRIBE AND CHECK"),
          h3("Describe your variables"),
          p("Choose variables once; the run control remains visible while you review the results.")
        ),
        fluidRow(
          column(4,
            div(class = "sem-card desc-control-card",
              div(class = "desc-runbar",
                h4("Analysis setup"),
                actionButton(ns("run_desc_btn"), "Run descriptives", class = "btn-info btn-block")
              ),
              p(class = "hint", "Search for scale scores or individual numeric items."),
              uiOutput(ns("desc_var_select_ui")),
              actionButton(ns("desc_sel_all_btn"), "Select all numeric", class = "btn-xs btn-default"),
              actionButton(ns("desc_desel_all_btn"), "Clear", class = "btn-xs btn-link")
            )
          ),
          column(8,
            div(class = "sem-card desc-results-card",
              h4("Descriptive statistics"),
              p(class = "hint", "N, mean, SD, median, range, skewness, and excess kurtosis."),
              DTOutput(ns("desc_stats_table")),
              h4("Pearson correlations"),
              p(class = "hint", "Zero-order Pearson correlations; the upper triangle shows r and significance."),
              DTOutput(ns("pearson_cor_table")),
              h4("Spearman correlations"),
              p(class = "hint", "Rank-based correlations, useful for ordinal or skewed variables."),
              DTOutput(ns("spearman_cor_table")),
              h4("Normality checks"),
              p(class = "hint",
                "Three significance tests plus a skew/kurtosis rule of thumb, side by side: ",
                tags$strong("Shapiro-Wilk (SW)"), " is the standard general-purpose test and is most powerful for small samples; ",
                tags$strong("Kolmogorov-Smirnov (KS)"), " compares the whole distribution shape but is less sensitive to normality specifically; ",
                tags$strong("Anderson-Darling (AD)"), " is similar to KS but weights deviations in the tails more heavily, where non-normality tends to matter most for SEM. ",
                "All three lose power at large n (almost anything is 'significant'), so also check the skew/kurtosis magnitudes and the z-test column ",
                tags$a(href = "https://doi.org/10.5395/rde.2013.38.1.52", target = "_blank", style = "color:inherit;", "(Kim, 2013)"),
                ", which is designed to be less sample-size-sensitive."),
              DTOutput(ns("normality_table")),
              h4("Directional correlation tests"),
              radioButtons(ns("cor_dir_mode"), NULL,
                choices = c("Observed direction" = "auto", "Positive" = "positive", "Negative" = "negative"),
                selected = "auto", inline = TRUE),
              h6("Pearson"), DTOutput(ns("pearson_dir_table")),
              h6("Spearman"), DTOutput(ns("spearman_dir_table")),
              div(class = "sem-next-row",
                actionButton(ns("goto_cfa_from_desc_btn"), "Continue to CFA", class = "btn-primary"))
            )
          )
        )
      )
    )
  )
}
