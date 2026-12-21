#' @include helpers_ui_system.R
NULL

MODSEM_METHOD_CHOICES <- list(
  `Estimate the interaction directly` = c(
    "QML: fast, a good first choice" = "qml",
    "LMS: more precise, slower" = "lms"),
  `Build it from products of items` = c(
    "Double mean-centering: gives standard errors for slopes" = "dblcent",
    "CA: constrained" = "ca", "UCA: unconstrained" = "uca",
    "RCA: reliability-corrected" = "rca", "PI: raw products" = "pind")
)

moderationUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("STEP 5 · MODERATION (OPTIONAL)", "Latent moderation",
      "Latent interactions with modsem (LMS, QML and product-indicator methods), simple slopes and Johnson-Neyman intervals."),
    uiOutput(ns("mod_stale_ui")),
    tabsetPanel(type = "pills", id = ns("mod_mode_tabs"),

      tabPanel("One effect", value = "mod_single",
        unless_flag("has_sem", empty_state("Fit a structural model first",
          "The interaction is added to the paths you have already drawn.", go_button("tab_sem", "Go to SEM", "btn-primary"))),
        when_flag("has_sem",
          div(class = "sem-rail-layout is-left",
            tags$aside(class = "sem-rail",
              div(class = "sem-card",
                h2("Specification"),
                uiOutput(ns("mod_var_selects_ui")),
                selectInput(ns("modsem_method"), "Method", choices = MODSEM_METHOD_CHOICES, selected = DEFAULT_MODSEM_METHOD),
                uiOutput(ns("modsem_method_desc_ui")),
                conditionalPanel(sprintf("input['%s'] == 'lms'", ns("modsem_method")),
                  sliderInput(ns("lms_nodes"), "Quadrature nodes", 12, 64, 24, step = 4),
                  checkboxInput(ns("lms_adaptive"), "Adaptive quadrature", FALSE),
                  checkboxInput(ns("lms_robust_se"), "Robust standard errors", FALSE)),
                conditionalPanel(sprintf("input['%s'] == 'qml'", ns("modsem_method")),
                  checkboxInput(ns("qml_robust_se"), "Robust standard errors", FALSE)),
                actionButton(ns("fit_modsem_btn"), "Test moderation", class = "btn-primary btn-block"),
                p(class = "hint", "Moderation needs complete data: anyone with a missing answer on these items is left out, whatever you chose on the CFA page.")),
              guide("Latent interactions and probing",
                p("Distribution-analytic estimators (LMS, QML) model the latent product directly ", cite("klein", end = ";"),
                  " product-indicator methods build it from products of indicators. modsem implements both."),
                p("A significant interaction is probed with conditional (simple) slopes at chosen values of the moderator and the Johnson-Neyman region of significance ",
                  cite("bauer_curran", "preacher_probing", end = "."), " Inference about moderation rests on the interaction term, not on which conditional slopes are significant."),
                p(class = "sem-plain", "Moderation asks whether the effect of X on Y depends on Z."))),
            div(class = "sem-rail-main",
              unless_flag("has_modsem", empty_state("No interaction estimated", "Choose X, Z and Y; X \u00d7 Z is added to the structural model.")),
              when_flag("has_modsem",
                div(class = "sem-card",
                  h2("Interaction effect"),
                  uiOutput(ns("modsem_findings_ui")),
                  uiOutput(ns("modsem_rows_ui")),
                  tags$details(class = "sem-inline-details",
                    tags$summary("Full output from modsem"),
                    verbatimTextOutput(ns("modsem_summary")))),
                div(class = "sem-card",
                  div(class = "sem-card-heading",
                    div(h2("Simple slopes"), p(class = "hint", "The effect of X on Y for people low and high on Z (1 SD below and above average).")),
                    actionButton(ns("run_simple_slopes_btn"), "Show simple slopes", class = "btn-outline-primary")),
                  when_flag("has_slopes",
                    uiOutput(ns("slopes_findings_ui")),
                    plotOutput(ns("simple_slopes_plot"), height = "420px"),
                    checkboxInput(ns("slopes_show_mean"), "Show the average level", FALSE),
                    checkboxInput(ns("slopes_show_ci"), "Show 95% intervals", FALSE),
                    uiOutput(ns("simple_slopes_ui")),
                    h3("Do the two slopes differ?"),
                    uiOutput(ns("slope_diff_test_ui")))),
                when_flag("has_slopes",
                  div(class = "sem-card",
                    div(class = "sem-card-heading",
                      div(h2("Johnson-Neyman interval"), p(class = "hint", "Values of Z at which the conditional effect of X is significant.")),
                      actionButton(ns("run_jn_btn"), "Find the region", class = "btn-outline-primary")),
                    numericInput(ns("jn_alpha"), "Significance level", 0.05, min = 0.001, max = 0.20, step = 0.01, width = "160px"),
                    when_flag("has_jn",
                      uiOutput(ns("jn_result_ui")),
                      plotOutput(ns("jn_plot"), height = "380px")))))
            )
          )
        )
      ),

      tabPanel("Several paths at once", value = "mod_multi",
        div(class = "sem-rail-layout is-left",
          tags$aside(class = "sem-rail",
            div(class = "sem-card",
              h2("Paths"),
              radioButtons(ns("mp_mode"), "Where the paths come from",
                choices = c("My mediation chains" = "mediation", "Pick them here" = "manual"), selected = "mediation"),
              conditionalPanel(sprintf("input['%s'] == 'manual'", ns("mp_mode")),
                uiOutput(ns("mp_manual_y_ui")), uiOutput(ns("mp_manual_xs_ui"))),
              uiOutput(ns("multipath_w_ui")),
              selectInput(ns("multipath_method"), "Method", choices = MODSEM_METHOD_CHOICES, selected = DEFAULT_MODSEM_METHOD),
              actionButton(ns("run_multipath_btn"), "Test all paths", class = "btn-primary btn-block"))),
          div(class = "sem-rail-main",
            div(class = "sem-card",
              h2("Paths to test"),
              uiOutput(ns("multipath_paths_preview_ui"))),
            when_flag("has_multipath",
              div(class = "sem-card",
                h2("Moderated paths"),
                DTOutput(ns("multipath_table")),
                p(class = "hint", "The more paths you test, the likelier it is that one is significant by chance. Say how many you tested.")),
              uiOutput(ns("multipath_slopes_panel_ui")))
          )
        )
      )
    )
  )
}
