#' @include app_init.R
NULL

semUI <- function() {
  tabPanel("4 · SEM", value = "tab_sem",
    div(class = "sem-step-intro",
      span(class = "sem-eyebrow", "STEP 04 · TEST STRUCTURAL RELATIONSHIPS"),
      h3("Structural equation model"),
      p("Specify paths between your latent variables, fit the model, and review the estimates and diagram.")
    ),
    tabsetPanel(id = "sem_subtabs", type = "pills",

      tabPanel("Model comparison", value = "sem_comparison",
        div(class = "sem-card sem-model-registry",
          h4("Compare saved models"),
          p(class = "hint", "Save fitted alternatives, then compare nested models with a likelihood-ratio test."),
          fluidRow(
            column(7, textInput("model_name", "Name this model", placeholder = "e.g. Baseline")),
            column(5, br(), actionButton("save_model_btn", "Save current model", class = "btn-primary btn-block"))
          ),
          h5("Saved models"),
          DTOutput("model_registry_table"),
          h5("Likelihood-ratio test"),
          p(class = "hint", "Only compare models that are genuinely nested and fitted to the same data."),
          fluidRow(
            column(5, uiOutput("lrt_model1_ui")),
            column(5, uiOutput("lrt_model2_ui")),
            column(2, br(), actionButton("lrt_btn", "Run test", class = "btn-info btn-block"))
          ),
          uiOutput("lrt_result_ui")
        )
      ),

      tabPanel("Mediation", value = "sem_mediation",
        div(class = "sem-card sem-mediation-card",
          h4("Indirect effects"),
          p(class = "hint", "Define X → M → Y chains. Bootstrap confidence intervals are recommended and can take longer to calculate."),
          radioButtons("med_type", "Mediation structure",
            choices = c("One mediator" = "simple", "Parallel mediators" = "parallel", "Serial mediators" = "serial"),
            selected = "simple", inline = TRUE),
          conditionalPanel("input.med_type == 'simple'",
            fluidRow(column(4, uiOutput("med_x_ui")), column(4, uiOutput("med_m_ui")), column(4, uiOutput("med_y_ui")))) ,
          conditionalPanel("input.med_type == 'parallel'",
            fluidRow(column(4, uiOutput("par_med_x_ui")), column(4, uiOutput("par_med_ms_ui")), column(4, uiOutput("par_med_y_ui")))) ,
          conditionalPanel("input.med_type == 'serial'",
            fluidRow(column(3, uiOutput("ser_med_x_ui")), column(3, uiOutput("ser_med_m1_ui")),
                     column(3, uiOutput("ser_med_m2_ui")), column(3, uiOutput("ser_med_y_ui")))) ,
          h5("Syntax preview"),
          verbatimTextOutput("med_syntax_preview", placeholder = TRUE),
          checkboxInput("med_use_bootstrap", "Use bootstrap confidence intervals", TRUE),
          conditionalPanel("input.med_use_bootstrap",
            numericInput("n_bootstrap", "Bootstrap samples", 200, min = 50, max = 5000, step = 50)),
          tags$small(class = "hint", "Bootstrap uses ML/MLR for indirect effects; disable it for delta-method standard errors."),
          div(class = "sem-model-actions",
            actionButton("add_med_path_btn", "Add path", class = "btn-default"),
            actionButton("clear_med_paths_btn", "Clear paths", class = "btn-link"),
            actionButton("run_mediation_btn", "Run mediation", class = "btn-success")
          ),
          uiOutput("med_paths_display_ui"),
          uiOutput("mediation_results_ui")
        )
      ),

      tabPanel("Invariance", value = "sem_invariance",
        div(class = "sem-card sem-invariance-card",
          h4("Measurement invariance across groups"),
          p(class = "hint", "Test whether the measurement model or full structural model holds across groups. At least two groups are required."),
          fluidRow(
            column(5, selectInput("sem_inv_group_var", "Grouping variable", choices = character(0))),
            column(4, radioButtons("sem_inv_type", "Model tested",
              choices = c("Measurement model" = "cfa", "Full SEM" = "sem"), selected = "sem", inline = TRUE)),
            column(3, br(), actionButton("run_sem_inv_btn", "Run invariance", class = "btn-info btn-block"))
          ),
          uiOutput("sem_inv_fit_ui"),
          uiOutput("sem_inv_diff_ui"),
          uiOutput("sem_inv_interpret_ui"),
          uiOutput("sem_struct_compare_ui")
        )
      )
    )
  )
}
