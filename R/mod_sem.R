#' @include helpers_ui_system.R
NULL

semUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "sem-step-intro",
      span(class = "sem-eyebrow", "STEP 04 · TEST STRUCTURAL RELATIONSHIPS"),
      h3("Structural equation model"),
      p("Specify paths between your latent variables, fit the model, and review the estimates and diagram.")
    ),
    tabsetPanel(id = ns("sem_subtabs"), type = "pills",

      tabPanel("Structural model", value = "sem_structural",
        fluidRow(
          column(5,
            div(class = "sem-card sem-path-builder",
              div(class = "sem-card-heading",
                div(h4("Build paths"), p(class = "hint", "Choose predictors and outcomes to add regression or covariance paths.")),
                tags$span(class = "sem-step-badge", "Builder")
              ),
              fluidRow(
                column(6, uiOutput(ns("sem_path_pred_ui"))),
                column(6, uiOutput(ns("sem_path_out_ui")))
              ),
              div(class = "sem-path-actions",
                actionButton(ns("add_path_btn"), "Add path", class = "btn-info"),
                actionButton(ns("add_cov_btn"), "Add covariance", class = "btn-default")
              ),
              div(class = "sem-path-list-heading",
                tags$strong("Current paths"),
                actionButton(ns("clear_gui_paths_btn"), "Clear", class = "btn-link btn-sm")
              ),
              uiOutput(ns("gui_paths_display"))
            )
          ),
          column(7,
            div(class = "sem-card sem-syntax-card",
              div(class = "sem-card-heading",
                div(h4("Model syntax"), p(class = "hint", "Review or edit lavaan syntax before fitting.")),
                tags$span(class = "sem-step-badge", "Editable")
              ),
              textAreaInput(ns("sem_paths"), NULL, value = "", rows = 8, width = "100%"),
              div(class = "sem-model-actions",
                actionButton(ns("fit_sem_btn"), "Fit structural model", class = "btn-success"),
                actionButton(ns("proceed_to_mod_btn"), "Continue to latent moderation", class = "btn-default")
              ),
              tags$small(class = "hint", "Your measurement model is carried forward from CFA.")
            )
          )
        ),
        div(class = "sem-card sem-fit-results",
          div(class = "sem-card-heading",
            div(h4("Model fit"), p(class = "hint", "Fit indices are interpreted against common guidelines; review them alongside theory and diagnostics."))),
          uiOutput(ns("sem_fit_ui")),
          h4("Structural path estimates"),
          p(class = "hint", "B is unstandardized; Beta is standardized. Stars mark statistical significance."),
          DTOutput(ns("sem_paths_table"))
        ),
        div(class = "sem-card sem-diagram-card",
          div(class = "sem-card-heading",
            div(h4("Path diagram"), p(class = "hint", "Change layout, labels, and node sizes to fit your model.")),
            checkboxInput(ns("show_sem_diagram"), "Show diagram", TRUE)
          ),
          conditionalPanel(sprintf("input['%s'] == true", ns("show_sem_diagram")),
            tags$details(class = "sem-diagram-settings",
              tags$summary("Customize path diagram"),
              diagram_settings_inputs(ns, "sem")),
            plotOutput(ns("sem_path_diagram"), height = "680px", width = "100%")
          )
        ),
        tags$details(class = "sem-card sem-advanced-card",
          tags$summary("Advanced refinement · modification indices"),
          p(class = "hint", "Use modification indices only when the change is defensible for your measurement theory."),
          div(class = "sem-model-actions",
            actionButton(ns("run_sem_mi_btn"), "Add top suggestion", class = "btn-warning"),
            actionButton(ns("undo_sem_mi_btn"), "Undo last change", class = "btn-default")
          ),
          uiOutput(ns("sem_mi_added_ui")),
          DTOutput(ns("sem_mi_table"))
        )
      ),

      tabPanel("Model comparison", value = "sem_comparison",
        div(class = "sem-card sem-model-registry",
          h4("Compare saved models"),
          p(class = "hint", "Save fitted alternatives, then compare nested models with a likelihood-ratio test."),
          fluidRow(
            column(7, textInput(ns("model_name"), "Name this model", placeholder = "e.g. Baseline")),
            column(5, br(), actionButton(ns("save_model_btn"), "Save current model", class = "btn-primary btn-block"))
          ),
          h5("Saved models"),
          DTOutput(ns("model_registry_table")),
          h5("Likelihood-ratio test"),
          p(class = "hint", "Only compare models that are genuinely nested and fitted to the same data."),
          fluidRow(
            column(5, uiOutput(ns("lrt_model1_ui"))),
            column(5, uiOutput(ns("lrt_model2_ui"))),
            column(2, br(), actionButton(ns("lrt_btn"), "Run test", class = "btn-info btn-block"))
          ),
          uiOutput(ns("lrt_result_ui"))
        )
      ),

      tabPanel("Mediation", value = "sem_mediation",
        div(class = "sem-card sem-mediation-card",
          h4("Indirect effects"),
          p(class = "hint", "Define X → M → Y chains. Bootstrap confidence intervals are recommended and can take longer to calculate."),
          radioButtons(ns("med_type"), "Mediation structure",
            choices = c("One mediator" = "simple", "Parallel mediators" = "parallel", "Serial mediators" = "serial"),
            selected = "simple", inline = TRUE),
          conditionalPanel(sprintf("input['%s'] == 'simple'", ns("med_type")),
            fluidRow(column(4, uiOutput(ns("med_x_ui"))), column(4, uiOutput(ns("med_m_ui"))), column(4, uiOutput(ns("med_y_ui"))))) ,
          conditionalPanel(sprintf("input['%s'] == 'parallel'", ns("med_type")),
            fluidRow(column(4, uiOutput(ns("par_med_x_ui"))), column(4, uiOutput(ns("par_med_ms_ui"))), column(4, uiOutput(ns("par_med_y_ui"))))) ,
          conditionalPanel(sprintf("input['%s'] == 'serial'", ns("med_type")),
            fluidRow(column(3, uiOutput(ns("ser_med_x_ui"))), column(3, uiOutput(ns("ser_med_m1_ui"))),
                     column(3, uiOutput(ns("ser_med_m2_ui"))), column(3, uiOutput(ns("ser_med_y_ui"))))) ,
          h5("Syntax preview"),
          verbatimTextOutput(ns("med_syntax_preview"), placeholder = TRUE),
          checkboxInput(ns("med_use_bootstrap"), "Use bootstrap confidence intervals", TRUE),
          conditionalPanel(sprintf("input['%s']", ns("med_use_bootstrap")),
            numericInput(ns("n_bootstrap"), "Bootstrap samples", 200, min = 50, max = 5000, step = 50)),
          tags$small(class = "hint", "Bootstrap uses ML/MLR for indirect effects; disable it for delta-method standard errors."),
          div(class = "sem-model-actions",
            actionButton(ns("add_med_path_btn"), "Add path", class = "btn-default"),
            actionButton(ns("clear_med_paths_btn"), "Clear paths", class = "btn-link"),
            actionButton(ns("run_mediation_btn"), "Run mediation", class = "btn-success")
          ),
          uiOutput(ns("med_paths_display_ui")),
          uiOutput(ns("mediation_results_ui"))
        )
      ),

      tabPanel("Invariance", value = "sem_invariance",
        div(class = "sem-card sem-invariance-card",
          h4("Measurement invariance across groups"),
          p(class = "hint", "Test whether the measurement model or full structural model holds across groups. At least two groups are required."),
          fluidRow(
            column(5, selectInput(ns("sem_inv_group_var"), "Grouping variable", choices = character(0))),
            column(4, radioButtons(ns("sem_inv_type"), "Model tested",
              choices = c("Measurement model" = "cfa", "Full SEM" = "sem"), selected = "sem", inline = TRUE)),
            column(3, br(), actionButton(ns("run_sem_inv_btn"), "Run invariance", class = "btn-info btn-block"))
          ),
          uiOutput(ns("sem_inv_fit_ui")),
          uiOutput(ns("sem_inv_diff_ui")),
          uiOutput(ns("sem_inv_interpret_ui")),
          uiOutput(ns("sem_struct_compare_ui"))
        )
      )
    )
  )
}
