#' @include helpers_power.R
NULL

powerUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("PLAN", "Power and sample size",
      "Before collecting data, or to judge a sample you have: power of the model fit test, and power to detect particular paths and effects."),
    tabsetPanel(id = ns("power_tabs"), type = "pills",

      tabPanel("Model fit (RMSEA)", value = "power_rmsea",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("RMSEA-based power"),
              described_radio(ns("rmsea_test"), "Test", lapply(RMSEA_TESTS, function(t) list(t$label, t$text)), "close"),
              div(class = "sem-inline-form",
                numericInput(ns("rmsea_df"), "Model df", 40, min = 1, step = 1, width = "120px"),
                numericInput(ns("rmsea_alt"), "RMSEA if H0 is false", .08, min = 0, max = .5, step = .01, width = "160px")),
              uiOutput(ns("rmsea_df_from_model_ui")),
              radioButtons(ns("rmsea_find"), "Find", c("The sample size for a given power" = "n", "The power at a given sample size" = "power"), "n"),
              div(class = "sem-inline-form",
                numericInput(ns("rmsea_power"), "Power", .80, min = .5, max = .99, step = .05, width = "100px"),
                numericInput(ns("rmsea_n"), "N", 200, min = 10, step = 10, width = "100px"),
                numericInput(ns("rmsea_alpha"), "\u03b1", .05, min = .001, max = .2, step = .01, width = "90px")),
              actionButton(ns("run_rmsea_btn"), "Calculate", class = "btn-primary btn-block")),
            guide("Power for the fit of the whole model",
              p("The test of exact fit asks whether the model's misfit is zero; tests of close and not-close fit ask whether RMSEA is below or above .05 ",
                cite("maccallum_power", end = "."), " The more degrees of freedom, the smaller the sample needed."),
              p(class = "sem-plain", "How many people you need for the fit statistics to tell a good model from a poor one."))),
          div(class = "sem-rail-main",
            unless_flag("has_power_rmsea", empty_state("Not calculated", "The required sample size or the power, and a power curve across sample sizes, appear here.", motif = FALSE)),
            when_flag("has_power_rmsea",
              div(class = "sem-card", h2("Result"), uiOutput(ns("rmsea_findings_ui")),
                plotOutput(ns("rmsea_curve"), height = "260px")))))
      ),

      tabPanel("Paths and effects", value = "power_params",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Population model"),
              uiOutput(ns("pop_source_ui")),
              textAreaInput(ns("pop_syntax"), "lavaan syntax with a value for every parameter", value = paste(POWER_EXAMPLE, collapse = "\n"),
                            rows = 10, width = "100%"),
              p(class = "hint", "Values on the standardised scale. Filling it from a fitted model uses that model's estimates; change them to the smallest effects you would care about.")),
            div(class = "sem-card",
              h2("Power"),
              uiOutput(ns("pop_params_ui")),
              described_radio(ns("power_method"), "Method", list(
                analytic = list("Analytic (one parameter at a time)", "Likelihood-ratio test of the model with and without the parameter, via semPower. Fast; assumes normal data."),
                montecarlo = list("Monte Carlo simulation", "Simulates data many times at each sample size and refits the model. Slower; also covers indirect effects.")), "analytic"),
              conditionalPanel(sprintf("input['%s'] == 'analytic'", ns("power_method")),
                radioButtons(ns("param_find"), "Find", c("The sample size for a given power" = "n", "The power at a given sample size" = "power"), "n"),
                numericInput(ns("param_n"), "N (for the power at a given N)", 200, min = 10, step = 10, width = "220px")),
              conditionalPanel(sprintf("input['%s'] == 'montecarlo'", ns("power_method")),
                textInput(ns("mc_ns"), "Sample sizes", "100, 200, 300, 500"),
                numericInput(ns("mc_reps"), "Replications per sample size", 500, min = 50, max = 10000, step = 50, width = "220px")),
              div(class = "sem-inline-form",
                numericInput(ns("param_power"), "Target power", .80, min = .5, max = .99, step = .05, width = "120px"),
                numericInput(ns("param_alpha"), "\u03b1", .05, min = .001, max = .2, step = .01, width = "90px")),
              actionButton(ns("run_param_btn"), "Calculate power", class = "btn-primary btn-block")),
            guide("Power for paths, loadings and indirect effects",
              p("The analytic method compares the population model with the same model with the parameter fixed to 0 ",
                cite("satorra_saris", "moshagen_bader", end = "."), " The Monte Carlo method generates data from the population model and counts how often each parameter is significant ",
                cite("muthen_mc", end = ";"), " it also gives power for indirect effects, whose sampling distribution is not normal."),
              p(class = "sem-plain", "Write down the effects you expect, then see how many people you need to detect them."))),
          div(class = "sem-rail-main",
            unless_flag("has_power_params", empty_state("Not calculated", "The required sample size per parameter, or power by sample size from the simulation, appears here.", motif = FALSE)),
            when_flag("has_power_params",
              div(class = "sem-card", h2("Result"), uiOutput(ns("param_findings_ui")), DTOutput(ns("param_table")),
                plotOutput(ns("mc_curve"), height = "280px")))))
      )
    )
  )
}

# A small model to start from when there is no fitted model: two factors and one path.
POWER_EXAMPLE <- c("F1 =~ .7*x1 + .7*x2 + .7*x3", "F2 =~ .7*y1 + .7*y2 + .7*y3", "F2 ~ .3*F1",
                   "F1 ~~ 1*F1", "F2 ~~ .91*F2", paste0(c("x1", "x2", "x3", "y1", "y2", "y3"), " ~~ .51*", c("x1", "x2", "x3", "y1", "y2", "y3")))
