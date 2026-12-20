#' @include helpers_examples.R
NULL

dataUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("STEP 1 · DATA", "Bring in your data",
      "One row per person, one column per question. SEMpathy checks the file and tells you what needs attention."),
    # Open until there is data, then folded away (sempathy.js reads data-open-unless).
    tags$details(class = "sem-load", open = NA, `data-open-unless` = "has_data",
      tags$summary("Load a different dataset"),
      div(class = "sem-two-doors",
      div(class = "sem-card",
        h2("Use your own file"),
        fileInput(ns("file_upload"), "CSV or Excel file", accept = c(".csv", ".xlsx", ".xls"), width = "100%"),
        tags$details(class = "sem-inline-details",
          tags$summary("Continue from a saved session file"),
          fileInput(ns("restore_session_file"), "Session or project file", accept = c(".rds", ".sempathy"),
                    placeholder = ".rds or .sempathy", width = "100%"),
          checkboxInput(ns("restore_include_data"), "Use the data stored in the file", TRUE))
      ),
      div(class = "sem-card",
        h2("Or practise first"),
        p(class = "hint", "Simulated data with a known answer, so you can check your own work at the end."),
        div(class = "sem-example-list", lapply(names(EXAMPLES), function(key) example_button(key)))
      )
    )),
    when_flag("has_data",
      div(class = "sem-card",
        h2("Is this data ready?"),
        uiOutput(ns("data_summary_ui")),
        uiOutput(ns("data_readiness_ui"))),
      div(class = "sem-card data-dictionary-card",
        div(class = "sem-card-heading",
          div(h2("Check how each column was read"),
            p(class = "hint", "The level decides which statistics are used later. Click rows to select them (Shift-click for a range), then set their level. Double-click a label to make it readable.")),
          div(class = "ordinal-actions",
            selectInput(ns("bulk_level_choice"), "Set level to",
                        choices = c("Continuous" = "continuous", "Binary" = "binary",
                                    "Ordinal" = "ordinal", "Nominal" = "nominal"),
                        selected = "ordinal", width = "150px"),
            actionButton(ns("apply_level_selected_btn"), "Apply to selected rows", class = "btn-outline-primary"),
            actionButton(ns("auto_detect_level_btn"), "Detect again", class = "btn-link"),
            actionButton(ns("clear_row_selection_btn"), "Clear selection", class = "btn-link")
          )
        ),
        DTOutput(ns("column_dictionary_table")),
        guide("What do the levels mean?",
          p(tags$b("Ordinal"), " is a short list of ordered answers, such as disagree to agree. ",
            tags$b("Continuous"), " is a slider, a score or an age. ", tags$b("Binary"), " has two options."),
          p(tags$b("Nominal"), " categories have no order, such as country. They can split people into groups, but they cannot be questionnaire items."),
          p("The Variable ID is the short name used inside the model. Your labels are used in tables and reports."),
          refs = "rhemtulla")
      ),
      tags$details(class = "sem-card data-preview-card",
        tags$summary("Look at the first 50 rows"),
        DTOutput(ns("data_preview")))
    )
  )
}

# Loads a practice dataset from any page (handled by home_server.R).
example_button <- function(key) {
  example <- EXAMPLES[[key]]
  tags$button(type = "button", class = "sem-example",
    onclick = sprintf("SEMpathy.loadExample('%s')", key),
    span(class = "sem-example-level", example$level),
    tags$strong(example$title),
    span(class = "sem-example-teaches", example$teaches))
}
