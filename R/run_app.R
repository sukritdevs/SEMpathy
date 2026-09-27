#' Run the SEMpathy Shiny application
#'
#' @param onStart Optional function run after the application starts.
#' @param options Options passed to shiny::shinyApp().
#' @param ... Options passed to golem::with_golem_options().
#' @export
run_app <- function(onStart = NULL, options = list(), enableBookmarking = NULL, uiPattern = "/", ...) {
  base::options(DT.fillContainer = FALSE)
  golem::with_golem_options(
    app = shiny::shinyApp(
      ui = app_ui,
      server = app_server,
      onStart = onStart,
      options = options,
      enableBookmarking = enableBookmarking,
      uiPattern = uiPattern
    ),
    golem_opts = list(...)
  )
}
