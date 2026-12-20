#' @include helpers_decision_log.R
NULL

# Method log page: what will readers ask about, and what did you decide along the way?
trailUI <- function(id) {
  ns <- NS(id)
  tagList(
    step_intro("METHOD LOG", "Could someone else repeat this?",
      "SEMpathy writes down each choice as you make it. Add your reasons while you still remember them."),
    div(class = "sem-rail-layout",
      div(class = "sem-rail-main",
        unless_flag("has_log", empty_state("Your choices will be listed here",
          "Scales, reverse coding, estimator, every change to the model. Nothing to fill in: just work, and come back.", motif = FALSE)),
        when_flag("has_log",
          div(class = "sem-card",
            div(class = "sem-card-heading", h2("What you decided"),
              downloadButton(ns("download_log"), "Download log (.csv)", class = "btn-outline-secondary")),
            uiOutput(ns("decision_list_ui"))))),
      tags$aside(class = "sem-rail",
        div(class = "sem-card",
          h2("Before you submit"),
          p(class = "hint", "What readers of an SEM study usually look for ", cite("appelbaum", end = ".")),
          uiOutput(ns("checklist_ui")))))
  )
}

server_trail <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    # Rebuilt when decisions are added, not when a reason is typed: rebuilding then would
    # take the cursor out of the box.
    decisions_key <- reactive(vapply(rv$decision_log %||% list(), function(e) paste(e$id, e$superseded), ""))

    # Open only where a reason is expected; otherwise one quiet line to open.
    reason_box <- function(e) {
      box <- textInput(session$ns(paste0("reason_", e$id)), if (isTRUE(e$needs_reason)) "Why? Readers will ask." else "Why?",
                       value = e$reason, width = "100%")
      if (isTRUE(e$needs_reason) || nzchar(e$reason)) box
      else tags$details(class = "sem-note", tags$summary("Add a note"), box)
    }

    output$decision_list_ui <- renderUI({
      decisions_key()
      log <- isolate(rv$decision_log) %||% list()
      current <- Filter(function(e) !isTRUE(e$superseded), log)
      replaced <- Filter(function(e) isTRUE(e$superseded), log)
      tagList(
        tags$ol(class = "sem-trail", lapply(current, function(e) tags$li(
          span(class = "sem-trail-step", e$step),
          div(tags$strong(e$decision), p(e$choice),
            reason_box(e))))),
        if (length(replaced)) tags$details(class = "sem-inline-details",
          tags$summary(sprintf("%d earlier choice%s you replaced", length(replaced), if (length(replaced) == 1) "" else "s")),
          tags$ul(lapply(replaced, function(e) tags$li(tags$s(paste0(e$step, ": ", e$decision, " \u2013 ", e$choice)))))))
    })

    observed <- character(0)
    observe({
      for (e in rv$decision_log %||% list()) local({
        id <- e$id
        input_id <- paste0("reason_", id)
        if (input_id %in% observed) return()
        observed <<- c(observed, input_id)
        observeEvent(input[[input_id]], {
          entry <- Filter(function(x) identical(as.numeric(x$id), as.numeric(id)), rv$decision_log %||% list())
          if (length(entry) && !identical(entry[[1]]$reason, trimws(input[[input_id]])))
            set_decision_reason(rv, id, input[[input_id]])
        }, ignoreInit = TRUE)
      })
    })

    output$checklist_ui <- renderUI({
      words <- c(done = "Done", todo = "To do", you = "Yours to write")
      tags$ul(class = "sem-checklist", lapply(reporting_checklist(rv), function(item) {
        tags$li(class = paste0("is-", item$state),
          span(class = "sem-check-state", words[[item$state]]),
          div(tags$strong(item$title), p(item$detail),
            if (item$state == "todo" && !identical(item$page, "tab_trail"))
              go_button(item$page, paste("Go to", NAV_PAGES[[item$page]]$label), "btn-link btn-sm")))
      }))
    })

    output$download_log <- downloadHandler(
      filename = function() paste0("sempathy_method_log_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) utils::write.csv(decision_log_df(rv), file, row.names = FALSE, fileEncoding = "UTF-8"))
  })
}
