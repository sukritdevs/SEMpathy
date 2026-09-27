#' @include app_init.R
NULL

dataUI <- function() {
  tabPanel("1 · Data", value = "tab_data",
    div(class = "sem-step-intro",
      span(class = "sem-eyebrow", "STEP 01 · PREPARE YOUR DATA"),
      h3("Bring in your data"),
      p("Preview the file, give columns readable labels, and mark ordinal items in one pass.")
    ),
    fluidRow(
      column(4,
        div(class = "sem-card data-upload-card",
          h4("Upload data"),
          fileInput("file_upload", "Choose a CSV or Excel file",
                    accept = c(".csv", ".xlsx", ".xls")),
          uiOutput("data_summary_ui"),
          actionButton("confirm_data_btn", "Continue to scales", class = "btn-primary btn-block")
        ),
        div(class = "sem-card data-restore-card",
          h5("Restore a session"),
          fileInput("restore_session_file", NULL, accept = ".rds",
                    placeholder = "Choose an .rds session file"),
          checkboxInput("restore_include_data", "Session file includes data", TRUE)
        )
      ),
      column(8,
        div(class = "sem-card data-preview-card",
          div(class = "sem-card-heading",
            div(h4("Data preview"), p(class = "hint", "First 50 rows. Column headers use your display labels.")),
            tags$span(class = "sem-step-badge", "Preview")
          ),
          DTOutput("data_preview")
        )
      )
    ),
    div(class = "sem-card data-dictionary-card",
      div(class = "sem-card-heading",
        div(h4("Column names and measurement level"),
          p(class = "hint",
            "Edit a display label by double-clicking it. Select several rows with Ctrl-click or a Shift-click range, then apply the type together.")),
        div(class = "ordinal-actions",
          actionButton("mark_ordinal_selected_btn", "Mark ordinal", class = "btn-sm btn-outline-primary"),
          actionButton("mark_continuous_selected_btn", "Mark continuous", class = "btn-sm btn-outline-secondary"),
          actionButton("select_ordinal_candidates_btn", "Select likely ordinal", class = "btn-sm btn-link"),
          actionButton("clear_ordinal_btn", "Clear selection", class = "btn-sm btn-link")
        )
      ),
      DTOutput("column_dictionary_table"),
      tags$small(class = "hint",
        "The short Variable ID is used in lavaan syntax. Your display labels stay readable in tables and exports.")
    )
  )
}
