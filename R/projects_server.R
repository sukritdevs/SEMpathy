#' @include helpers_project_store.R
NULL

projects_server <- function(server_env) {
  eval(substitute({
  apply_project_snapshot <- function(snapshot) {
    if (!is.list(snapshot)) return(FALSE)
    migration <- migrate_sem_project_state(snapshot)
    snapshot <- migration$snapshot
    for (name in names(snapshot)) {
      if (name %in% c("last_autosaved")) next
      try(rv[[name]] <- snapshot[[name]], silent = TRUE)
    }
    rv$df_original <- rv$df_original %||% rv$df
    if (!is.null(rv$df)) {
      if (is.null(rv$variable_labels) || !length(rv$variable_labels))
        rv$variable_labels <- stats::setNames(names(rv$df), names(rv$df))
    }
    # cfa_inv_group_var / sem_inv_group_var / cfa_syntax_edit / sem_paths all
    # populate themselves reactively (see server_cfa.R / server_sem.R) from the
    # rv fields this snapshot just restored, above.
    if (isTRUE(migration$names_changed))
      showNotification("Column IDs were updated for lavaan. Refit restored models before exporting results.",
                       type = "warning", duration = 10)
    invisible(TRUE)
  }

  save_named_project <- function(name) {
    name <- trimws(name %||% "")
    if (!nzchar(name)) return(FALSE)
    snapshot <- make_session_list(rv, TRUE)
    snapshot$project_name <- name
    save_project_snapshot(snapshot, name)
    rv$project_name <- name
    rv$last_autosaved <- Sys.time()
    projects_version(projects_version() + 1L)
    TRUE
  }

  show_save_project_modal <- function() {
    showModal(modalDialog(
      title = "Save this analysis",
      tags$p("Give this project a name. SEMpathy stores the dataset, model specifications and available results in this installation's project folder."),
      textInput("project_name_input", "Project name", value = rv$project_name %||% "", placeholder = "e.g., Validation study — Wave 1"),
      footer = tagList(modalButton("Cancel"), actionButton("save_project_confirm", "Save project", class = "btn-primary")),
      easyClose = TRUE
    ))
  }

  show_projects_modal <- function() {
    showModal(modalDialog(
      title = "Projects",
      div(class = "sem-project-modal-intro", "Named projects live in this SEMpathy installation's data folder. Download a .sempathy file to move a project to another computer."),
      textInput("project_name_input", "Save current analysis as", value = rv$project_name %||% "", placeholder = "Project name"),
      actionButton("save_project_confirm", "Save project", class = "btn-primary"),
      tags$hr(),
      uiOutput("saved_projects_ui"),
      tags$hr(),
      div(class = "sem-project-file-row",
        downloadButton("download_current_project", "Download current project (.sempathy)", class = "btn-outline-primary btn-sm"),
        fileInput("open_project_file", NULL, buttonLabel = "Open a project file…", placeholder = ".sempathy or .rds",
                  accept = c(".sempathy", ".rds"), width = "320px")
      ),
      footer = modalButton("Close"), size = "l", easyClose = TRUE
    ))
  }

  observeEvent(input$quick_save, {
    if (is.null(rv$df)) {
      showNotification("Upload data before saving a project.", type = "warning", duration = 4)
    } else if (is.null(rv$project_name) || !nzchar(rv$project_name)) {
      show_save_project_modal()
    } else if (isTRUE(save_named_project(rv$project_name))) {
      showNotification(sprintf('Saved "%s".', rv$project_name), type = "message", duration = 3)
    }
  }, ignoreInit = TRUE)
  observeEvent(input$open_projects_modal, show_projects_modal(), ignoreInit = TRUE)
  observeEvent(input$home_open_projects, show_projects_modal(), ignoreInit = TRUE)
  observeEvent(input$save_project_confirm, {
    name <- trimws(input$project_name_input %||% "")
    if (!nzchar(name)) {
      showNotification("Enter a project name first.", type = "warning", duration = 4)
    } else if (project_name_taken(name, rv$project_name)) {
      session$userData$pending_project_save <- name
      showModal(modalDialog(
        title = "Replace the other project?",
        p("A different project is already called ", tags$strong(name), ". Replacing it cannot be undone."),
        footer = tagList(actionButton("save_project_rename", "Choose another name", class = "btn-primary"),
                         actionButton("save_project_replace", "Replace it", class = "btn-outline-danger")),
        easyClose = TRUE))
    } else if (isTRUE(save_named_project(name))) {
      removeModal()
      showNotification(sprintf('Saved "%s".', name), type = "message", duration = 4)
    }
  }, ignoreInit = TRUE)
  observeEvent(input$save_project_rename, show_save_project_modal(), ignoreInit = TRUE)
  observeEvent(input$save_project_replace, {
    name <- session$userData$pending_project_save
    session$userData$pending_project_save <- NULL
    if (isTRUE(save_named_project(name))) {
      removeModal()
      showNotification(sprintf('Saved "%s".', name), type = "message", duration = 4)
    }
  }, ignoreInit = TRUE)

  output$saved_projects_ui <- renderUI({
    projects_version()
    projects <- tryCatch(list_saved_projects(), error = function(e) NULL)
    if (is.null(projects) || nrow(projects) == 0) {
      return(div(class = "sem-empty-projects", "No named projects saved yet. Save the current analysis above."))
    }
    for (i in seq_len(nrow(projects))) local({
      slug <- projects$Slug[i]
      name <- projects$Name[i]
      id <- paste0("download_saved_project_", slug)
      if (!(id %in% registered_project_downloads)) {
        registered_project_downloads <<- c(registered_project_downloads, id)
        output[[id]] <- downloadHandler(
          filename = function() paste0(name, ".sempathy"),
          content = function(file) {
            snapshot <- load_project_snapshot(slug)
            req(snapshot)
            saveRDS(project_file_wrap(snapshot, name), file)
          }
        )
      }
    })
    tags$table(class = "table sem-project-table",
      tags$thead(tags$tr(tags$th("Project"), tags$th("Saved"), tags$th("Size"), tags$th("Actions"))),
      tags$tbody(lapply(seq_len(nrow(projects)), function(i) {
        project <- projects[i, ]
        tags$tr(
          tags$td(tags$strong(project$Name)),
          tags$td(format(project$SavedAt, "%d %b %Y · %H:%M")),
          tags$td(sprintf("%.1f MB", project$SizeBytes / 1024^2)),
          tags$td(class = "sem-project-actions",
            tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
              onclick = sprintf("Shiny.setInputValue('project_action','open:%s',{priority:'event'})", project$Slug), "Open"),
            downloadButton(paste0("download_saved_project_", project$Slug), "File", class = "btn btn-sm btn-outline-secondary"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-danger",
              onclick = sprintf("Shiny.setInputValue('project_action','delete:%s',{priority:'event'})", project$Slug), "Delete")
          )
        )
      }))
    )
  })

  observeEvent(input$project_action, {
    parts <- strsplit(input$project_action, ":", fixed = TRUE)[[1]]
    action <- parts[1]
    slug <- paste(parts[-1], collapse = ":")
    if (identical(action, "open")) {
      snapshot <- load_project_snapshot(slug)
      if (is.null(snapshot)) {
        showNotification("That project could not be opened.", type = "error", duration = 5)
        return()
      }
      apply_project_snapshot(snapshot)
      manifest <- list_saved_projects()
      row <- match(slug, manifest$Slug)
      rv$project_name <- if (!is.na(row)) manifest$Name[row] else snapshot$project_name %||% "Untitled analysis"
      rv$last_autosaved <- Sys.time()
      removeModal()
      showNotification(sprintf('Opened "%s".', rv$project_name), type = "message", duration = 4)
    } else if (identical(action, "delete")) {
      session$userData$pending_project_delete <- slug
      showModal(modalDialog(
        title = "Delete this project?", "This removes the saved project from this computer.",
        footer = tagList(modalButton("Cancel"), actionButton("confirm_project_delete", "Delete project", class = "btn-danger")),
        easyClose = TRUE
      ))
    }
  }, ignoreInit = TRUE)
  observeEvent(input$confirm_project_delete, {
    slug <- session$userData$pending_project_delete
    session$userData$pending_project_delete <- NULL
    if (is.character(slug) && length(slug) == 1) {
      delete_project(slug)
      projects_version(projects_version() + 1L)
    }
    removeModal()
    show_projects_modal()
  }, ignoreInit = TRUE)

  output$download_current_project <- downloadHandler(
    filename = function() paste0(slugify_project_name(rv$project_name %||% "sempathy-project"), ".sempathy"),
    content = function(file) {
      snapshot <- make_session_list(rv, TRUE)
      snapshot$project_name <- rv$project_name
      saveRDS(project_file_wrap(snapshot, rv$project_name), file)
    }
  )
  observeEvent(input$open_project_file, {
    req(input$open_project_file)
    result <- project_file_read(input$open_project_file$datapath)
    if (!is.null(result$error)) {
      showNotification(result$error, type = "error", duration = 7)
      return()
    }
    apply_project_snapshot(result$snapshot)
    rv$project_name <- result$name %||% tools::file_path_sans_ext(input$open_project_file$name)
    rv$last_autosaved <- Sys.time()
    removeModal()
    showNotification(sprintf('Opened "%s".', rv$project_name), type = "message", duration = 4)
  }, ignoreInit = TRUE)

  autosave_file <- function(client_id = input$client_id) {
    if (is.null(client_id) || !nzchar(client_id)) return(NULL)
    safe_id <- gsub("[^A-Za-z0-9-]", "", client_id)
    if (!nzchar(safe_id)) return(NULL)
    file.path(project_store_dir(), paste0("autosave-", safe_id, ".rds"))
  }
  observeEvent(input$client_id, {
    path <- autosave_file(input$client_id)
    if (!is.null(path) && file.exists(path)) {
      session$userData$recovery_pending <- TRUE
      showModal(modalDialog(
        title = "Restore your last session?",
        "SEMpathy found an autosaved analysis in this browser. You can restore it or start with a fresh workspace.",
        footer = tagList(
          actionButton("discard_autosave", "Start fresh", class = "btn-outline-secondary"),
          actionButton("restore_autosave", "Restore session", class = "btn-primary")
        ), easyClose = FALSE
      ))
    } else {
      session$userData$recovery_pending <- FALSE
    }
  }, ignoreInit = FALSE)
  observeEvent(input$restore_autosave, {
    path <- autosave_file(input$client_id)
    snapshot <- if (!is.null(path) && file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL) else NULL
    if (is.list(snapshot)) apply_project_snapshot(snapshot)
    session$userData$recovery_pending <- FALSE
    removeModal()
    if (!is.null(snapshot)) showNotification("Autosaved analysis restored.", type = "message", duration = 4)
  }, ignoreInit = TRUE)
  observeEvent(input$discard_autosave, {
    session$userData$recovery_pending <- FALSE
    removeModal()
  }, ignoreInit = TRUE)
  observe({
    invalidateLater(180000, session)
    req(input$client_id)
    req(!isTRUE(session$userData$recovery_pending))
    req(!is.null(rv$df))
    path <- autosave_file(input$client_id)
    req(!is.null(path))
    tryCatch(saveRDS(isolate(make_session_list(rv, TRUE)), path), error = function(e) NULL)
    rv$last_autosaved <- Sys.time()
  })
  session$onSessionEnded(function() {
    path <- autosave_file(isolate(input$client_id))
    if (!is.null(path) && !is.null(isolate(rv$df))) {
      try(saveRDS(isolate(make_session_list(rv, TRUE)), path), silent = TRUE)
    }
  })

  }), envir = server_env)
}
