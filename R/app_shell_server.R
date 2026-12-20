#' @include helpers_project_store.R
#' @include helpers_guidance.R
NULL

# Order of the Back / Next bar. Reference pages are not part of the sequence.
FLOW_PAGES <- c("tab_data", "tab_scales", "tab_cfa", "tab_sem", "tab_moderation", "tab_export")

# Back / Next bar at the foot of each step. Next is solid only when this step is done;
# when the next step is still locked it says what is missing instead of failing silently.
step_footer <- function(rv, page) {
  at <- match(page, FLOW_PAGES)
  if (is.na(at)) return(NULL)
  flags <- app_flags(rv)
  state <- nav_state(rv, page)
  before <- if (at > 1) FLOW_PAGES[at - 1]
  after  <- if (at < length(FLOW_PAGES)) FLOW_PAGES[at + 1]
  name <- function(p) NAV_PAGES[[p]]$label
  open <- !is.null(after) && isTRUE(flags[[paste0("open_", after)]])
  # Moderation is optional, so SEM offers the report as the main way forward.
  skip <- identical(page, "tab_sem") && flags$has_sem
  main <- if (skip) "tab_export" else after
  note <- if (is.null(after)) NULL
    else if (!open) PAGE_GATES[[after]]$title
    else if (state == "stale") "Run this step again before you go on."
    else if (skip) "Moderation is optional."
  div(class = "sem-footer-bar",
    if (!is.null(before)) go_button(before, paste("Back to", name(before)), "btn-link") else span(),
    div(class = "sem-footer-next",
      if (!is.null(note)) span(class = "sem-footer-note", note),
      if (skip) go_button("tab_moderation", "Test moderation", "btn-outline-secondary"),
      if (!is.null(main)) tagAppendAttributes(
        go_button(main, paste("Next:", name(main)), if (open && state == "done") "btn-primary" else "btn-outline-secondary"),
        disabled = if (!open) NA)))
}

app_shell_server <- function(server_env) {
  eval(substitute({
  observeEvent(input$main_nav, {
    updateTabsetPanel(session, "main_tabs", selected = input$main_nav)
    session$sendCustomMessage("scrollTop", list())
  }, ignoreInit = TRUE)

  # Drives every when_flag()/unless_flag() block and page gate (www/js/sempathy.js).
  observe(session$sendCustomMessage("appFlags", app_flags(rv)))

  output$sidebar_nav <- renderUI({
    active <- input$main_tabs %||% "tab_home"
    words <- c(done = "done", stale = "out of date", ready = "ready", locked = "needs an earlier step")
    nav_button <- function(value) {
      page  <- NAV_PAGES[[value]]
      state <- nav_state(rv, value)
      tags$button(
        type = "button", class = paste("sem-nav-item", if (identical(active, value)) "active", paste0("is-", state)),
        `data-value` = value, `data-state` = state,
        `aria-current` = if (identical(active, value)) "page" else NULL,
        title = if (state == "locked") PAGE_GATES[[value]]$title else page$description,
        onclick = sprintf("SEMpathy.go('%s')", value),
        tags$span(class = "sem-nav-icon", `aria-hidden` = "true", page$icon),
        tags$span(class = "sem-nav-label", page$label, if (isTRUE(page$optional)) tags$small("optional")),
        if (state != "none") tagList(
          tags$span(class = paste("sem-status-dot", state), `aria-hidden` = "true"),
          tags$span(class = "visually-hidden", words[[state]]))
      )
    }
    previous <- ""
    tagList(lapply(NAV_PAGE_ORDER, function(value) {
      group <- NAV_PAGES[[value]]$group %||% ""
      heading <- if (nzchar(group) && !identical(group, previous)) div(class = "sem-nav-group-title", group)
      previous <<- group
      tagList(heading, nav_button(value))
    }))
  })

  lapply(FLOW_PAGES, function(page) {
    output[[paste0("footer_", page)]] <- renderUI(step_footer(rv, page))
  })

  output$context_bar <- renderUI({
    page <- NAV_PAGES[[input$main_tabs %||% "tab_home"]]$context_title %||% "SEMpathy"
    dataset <- if (is.null(rv$df)) "No data yet" else {
      # Diary data has many rows per person.
      id <- if (identical(rv$lon$shape, "diary")) rv$lon$id else if (identical(longitudinal_hint(rv$df), "diary")) detect_data_shape(rv$df)$id
      people <- if (!is.null(id) && id %in% names(rv$df)) length(unique(rv$df[[id]])) else nrow(rv$df)
      sprintf("%s people, %s%s columns%s", format(people, big.mark = ","),
              if (people != nrow(rv$df)) paste0(format(nrow(rv$df), big.mark = ","), " rows, ") else "", ncol(rv$df),
              if (!is.null(rv$example_key)) " (practice data)" else "")
    }
    div(class = "sem-context-line", tags$span(class = "sem-context-page", page),
        tags$span(class = "sem-context-data", dataset))
  })

  output$project_chip <- renderUI({
    name <- rv$project_name %||% "Not saved as a project yet"
    when <- rv$last_autosaved
    div(class = "sem-project-chip",
        tags$span(class = "sem-project-name", name),
        tags$span(class = "sem-save-status", if (is.null(when)) "Autosave is on" else paste("Autosaved", format(when, "%H:%M"))))
  })

  }), envir = server_env)
}
