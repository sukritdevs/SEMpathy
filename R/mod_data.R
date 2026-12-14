#' @include app_init.R
NULL

dataUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "sem-step-intro",
      span(class = "sem-eyebrow", "STEP 01 · PREPARE YOUR DATA"),
      h3("Bring in your data"),
      p("Preview the file, give columns readable labels, and mark ordinal items in one pass.")
    ),
    fluidRow(
      column(3,
        div(class = "sem-card data-upload-card",
          h4("Upload data"),
          fileInput(ns("file_upload"), "Choose a CSV or Excel file",
                    accept = c(".csv", ".xlsx", ".xls")),
          uiOutput(ns("data_summary_ui")),
          actionButton(ns("confirm_data_btn"), "Continue to scales", class = "btn-primary btn-block")
        ),
        div(class = "sem-card data-restore-card",
          h5("Restore a session"),
          fileInput(ns("restore_session_file"), NULL, accept = ".rds",
                    placeholder = "Choose an .rds session file"),
          checkboxInput(ns("restore_include_data"), "Session file includes data", TRUE)
        )
      ),
      column(9,
        div(class = "sem-card data-preview-card",
          div(class = "sem-card-heading",
            div(h4("Data preview"), p(class = "hint", "First 50 rows. Column headers use your display labels."))
          ),
          DTOutput(ns("data_preview"))
        )
      )
    ),
    div(class = "sem-card data-dictionary-card",
      div(class = "sem-card-heading",
        div(h4("Column names and measurement level"),
          p(class = "hint",
            "Edit a display label by double-clicking it. Select several rows with Ctrl-click or a Shift-click range, then set their measurement level together.")),
        div(class = "ordinal-actions",
          selectInput(ns("bulk_level_choice"), NULL,
                      choices = c("Continuous" = "continuous", "Binary" = "binary",
                                  "Ordinal" = "ordinal", "Nominal" = "nominal"),
                      selected = "ordinal", width = "150px"),
          actionButton(ns("apply_level_selected_btn"), "Apply to selected", class = "btn-sm btn-outline-primary"),
          actionButton(ns("auto_detect_level_btn"), "Auto-detect", class = "btn-sm btn-link"),
          actionButton(ns("clear_row_selection_btn"), "Clear row selection", class = "btn-sm btn-link")
        )
      ),
      DTOutput(ns("column_dictionary_table")),
      tags$small(class = "hint",
        "The short Variable ID is used in lavaan syntax. Your display labels stay readable in tables and exports.",
        "Nominal (unordered, 3+ category) variables aren't valid CFA/SEM indicators as-is — recode them before using them as items.")
    )
  )
}
