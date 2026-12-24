#' @include app_init.R
NULL

server_scales <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
  # ── Tab 2: Scales & Reliability ───────────────────────────────────────────
  # NOTE ON DYNAMIC IDS: every id built with paste0(...) below and passed to a
  # NEW UI-generating call (checkboxGroupInput/actionButton/textInput/etc. or a
  # conditionalPanel JS condition string) is wrapped in session$ns() — that's
  # required even though this code runs inside moduleServer(), because
  # constructing a fresh client-facing id via a plain string is NOT
  # auto-namespaced the way input$foo/output$foo reads are. Every input[[...]]
  # READ below is deliberately left bare: those DO auto-resolve to this
  # module's namespace already.

  # From the imported columns only: computed scores (x_mean, x_mean_1) otherwise appear as a
  # "scale" and renumber the cards, moving what was typed in one card onto another.
  scale_groups_r <- reactive({
    req(rv$df)
    get_prefix_groups(rv$df_original %||% rv$df)$scale_groups
  })

  observe({
    sg <- scale_groups_r()
    req(length(sg) > 0)
    # Checked against the un-reversed data: flags computed from already-reversed data
    # dropped items from the list, and the next Confirm then silently un-reversed them.
    rv$reverse_flagged <- check_reverse_coding(rv$df_original %||% rv$df, sg)
  })

  output$reverse_coding_ui <- renderUI({
    flagged <- rv$reverse_flagged
    if (is.null(flagged) || nrow(flagged) == 0) return(NULL)
    data <- isolate(rv$df_original %||% rv$df)
    items_by_scale <- split(flagged$Item, flagged$Scale)
    boxes <- lapply(names(items_by_scale), function(sc) {
      items <- items_by_scale[[sc]]
      numbers <- items[vapply(items, function(x) is.numeric(data[[x]]), logical(1))]
      text <- setdiff(items, numbers)
      scale_line <- if (length(numbers)) {
        confirmed <- rv$reverse_ranges[[numbers[1]]]
        assumed <- assumed_reverse_coding(data, isolate(scale_groups_r()), numbers[1])
        if (is.null(confirmed)) sprintf(
          "Assumed answer scale: %s to %s (lowest and highest answer seen in this scale). Confirm scales will ask you to check it before anything is reversed.",
          format(assumed$low), format(assumed$high))
        else sprintf("Confirmed answer scale: %s to %s.", format(confirmed[1]), format(confirmed[2]))
      }
      div(class = "sem-reverse-scale",
        tags$b(paste("In", card_defaults(sc, items)$name)),
        if (length(numbers)) checkboxGroupInput(session$ns(card_id("reverse", sc)), NULL,
                           choices = variable_choice_map(numbers, rv$variable_labels),
                           selected = if (isTRUE(isolate(rv$reverse_confirmed)))
                             intersect(numbers, isolate(rv$reversed_items)) else numbers,
                           inline = TRUE),
        if (length(numbers)) tags$small(class = "hint", scale_line),
        if (length(text)) tags$small(class = "hint", style = "display:block;",
          sprintf("Not numbers, so they cannot be reversed here (recode them first): %s.",
                  paste(display_variable_labels(text, rv$variable_labels), collapse = ", ")))
      )
    })
    div(class = "sem-card sem-reverse-card",
      h2("Reverse-keyed indicators"),
      p("Flagged by an r suffix or a negative mean inter-item correlation. Ticked items are recoded (low + high \u2212 x) on confirmation."),
      tagList(boxes)
    )
  })

  # ── Scale card inputs ────────────────────────────────────────────────────────
  # Shiny keeps an input's value after its card is gone, so a new dataset gets new ids.
  generation <- reactiveVal(0L)
  observeEvent(rv$df_original, generation(generation() + 1L), priority = 10)
  card_id <- function(kind, key) {
    g <- generation()
    paste0(kind, "_", key, if (g > 1L) paste0("_d", g) else "")
  }
  # What a card shows before it is touched: the last confirmed choices for that scale
  # (saved with the project), otherwise everything detected.
  card_defaults <- function(prefix, items) {
    saved <- isolate(rv$scale_cards)[[prefix]]
    if (!is.null(saved)) return(saved)
    half <- ceiling(length(items) / 2)
    card <- list(name = prefix, items = items, include = TRUE, multi = FALSE,
                 subfactors = paste0(prefix, "_F1: ", paste(head(items, half), collapse = ", "), "\n",
                                     prefix, "_F2: ", paste(tail(items, length(items) - half), collapse = ", ")))
    # Projects saved before the cards were recorded: read the choices back from the factors.
    confirmed <- isolate(rv$latent_vars)
    confirmed <- confirmed[!names(confirmed) %in% names(isolate(rv$custom_lvs))]
    if (!is.null(isolate(rv$scale_cards)) || !length(confirmed)) return(card)
    mine <- Filter(function(x) any(x %in% items), confirmed)
    if (!length(mine)) {
      card$include <- FALSE
    } else if (length(mine) == 1L) {
      card$name <- names(mine)
      card$items <- mine[[1]]
    } else {
      card$multi <- TRUE
      card$subfactors <- paste0(names(mine), ": ", vapply(mine, paste, "", collapse = ", "), collapse = "\n")
    }
    card
  }

  # ── Unified LV accordion ─────────────────────────────────────────────────────
  output$lv_accordion_ui <- renderUI({
    sg     <- scale_groups_r()
    if (length(sg) == 0)
      return(p(class = "hint", "No scale groups were detected. Add a custom latent variable above."))

    hidden   <- rv$hidden_vars
    expanded <- rv$lv_expanded

    active_prefixes <- names(sg)[!names(sg) %in% hidden]
    hidden_prefixes <- names(sg)[ names(sg) %in% hidden]

    make_active_card <- function(i, prefix) {
      items       <- sg[[prefix]]
      is_expanded <- prefix %in% expanded
      safe_id     <- make.names(prefix)
      toggle_id   <- paste0("lv_toggle_", safe_id)
      hide_id     <- paste0("hide_var_",  safe_id)

      other_items <- unique(unlist(sg[names(sg) != prefix]))
      avail_extra <- setdiff(names(rv$df %||% list()), c(items, other_items))

      header <- fluidRow(
        column(10,
          actionButton(session$ns(toggle_id),
            label = paste0(if (is_expanded) "\u25be " else "\u25b8 ", card_defaults(prefix, items)$name,
                           " (", length(items), " items)"),
            class = "btn-link sem-scale-toggle", `aria-expanded` = tolower(is_expanded)
          )
        ),
        column(2,
          div(style = "text-align:right;",
            actionButton(session$ns(hide_id), "Hide", class = "btn-sm btn-outline-secondary")
          )
        )
      )

      body <- if (is_expanded) {
        # The cards are rebuilt whenever one is opened, so start from what is on screen.
        defaults <- card_defaults(prefix, items)
        now <- function(kind, key, default) isolate(input[[card_id(kind, key)]]) %||% default
        id <- function(kind, key) session$ns(card_id(kind, key))
        selected <- intersect(now("lv_items", i, defaults$items), names(rv$df))
        listed <- union(items, selected)  # including columns added from outside the scale
        tagList(
          textInput(id("lv_name", i), "Name of the scale", value = now("lv_name", i, defaults$name)),
          checkboxGroupInput(id("lv_items", i), "Items",
                             choices = variable_choice_map(listed, rv$variable_labels),
                             selected = selected, inline = TRUE),
          if (length(avail_extra) > 0) {
            tagList(
              checkboxInput(id("lv_add_items_open", safe_id), "Add other columns to this scale",
                            now("lv_add_items_open", safe_id, FALSE)),
              conditionalPanel(
                condition = sprintf("input['%s'] == true", id("lv_add_items_open", safe_id)),
                checkboxGroupInput(id("lv_extra_items", safe_id),
                                   "Dataset columns not in any scale:",
                                   choices = variable_choice_map(avail_extra, rv$variable_labels),
                                   selected = now("lv_extra_items", safe_id, intersect(selected, avail_extra)),
                                   inline = TRUE)
              )
            )
          } else NULL,
          checkboxInput(id("lv_include", i), "Include this scale", now("lv_include", i, defaults$include)),
          checkboxInput(id("lv_multi", i), "This scale has several sub-scales",
                        now("lv_multi", i, defaults$multi)),
          conditionalPanel(
            condition = sprintf("input['%s'] == true", id("lv_multi", i)),
            helpText("One sub-factor per line:  SubfactorName: item1, item2, item3"),
            textAreaInput(id("lv_subfactors", i), NULL, rows = 3, width = "100%",
                          value = now("lv_subfactors", i, defaults$subfactors))
          )
        )
      } else NULL

      div(class = "result-card sem-scale-card", header, body)
    }

    make_hidden_card <- function(prefix) {
      items   <- sg[[prefix]]
      safe_id <- make.names(prefix)
      show_id <- paste0("show_var_", safe_id)
      div(style = "opacity:0.55; margin-bottom:4px;", class = "result-card",
        fluidRow(
          column(10,
            tags$s(tags$b(prefix)),
            tags$small(class = "hint",
                       paste0(" (", length(items), " items) — hidden"))
          ),
          column(2,
            div(style = "text-align:right;",
              actionButton(session$ns(show_id), "Show", class = "btn-sm btn-outline-primary")
            )
          )
        )
      )
    }

    active_cards <- lapply(seq_along(active_prefixes), function(k) {
      prefix <- active_prefixes[k]
      i      <- which(names(sg) == prefix)
      make_active_card(i, prefix)
    })

    hidden_section <- if (length(hidden_prefixes) > 0) {
      tagList(
        hr(),
        h6(paste0("Hidden scales (", length(hidden_prefixes),
                  ") — click Show to restore:")),
        tagList(lapply(hidden_prefixes, make_hidden_card))
      )
    } else NULL

    tagList(
      div(class = "sem-scale-grid", tagList(active_cards)),
      hidden_section
    )
  })

  output$custom_lv_list_ui <- renderUI({
    custom <- rv$custom_lvs %||% list()
    if (!length(custom)) return(NULL)
    cards <- lapply(names(custom), function(nm) {
      items <- custom[[nm]]
      labels <- unname(rv$variable_labels[items])
      labels[is.na(labels) | !nzchar(labels)] <- items[is.na(labels) | !nzchar(labels)]
      safe_id <- make.names(nm)
      div(class = "sem-card custom-lv-card",
        div(class = "custom-lv-card-head",
          div(class = "custom-lv-title-wrap",
            tags$strong(title = nm, nm),
            tags$span(class = "sem-step-badge", paste(length(items), "items"))),
          actionButton(session$ns(paste0("remove_custom_lv_", safe_id)), "Remove", class = "btn-sm btn-outline-danger")
        ),
        tags$details(class = "custom-lv-items",
          tags$summary("View selected items"),
          div(class = "custom-lv-chip-list", lapply(seq_along(items), function(i) {
            tags$span(class = "custom-lv-chip", title = labels[i], labels[i])
          }))
        )
      )
    })
    div(class = "custom-lv-section",
      div(class = "sem-card-heading",
        div(h4("Custom measures"), p(class = "hint", "Compact summaries keep long item labels readable."))),
      div(class = "custom-lv-grid", tagList(cards))
    )
  })

  # ── Reverse coding waits for a yes ──────────────────────────────────────────
  # The data only show the answers people gave, not the options they were offered, so the
  # assumed answer scale of every item is shown, editable, before it is reversed.
  pending_reverse <- reactiveVal(NULL)
  asked <- 0L
  rev_id <- function(ask, end, k) paste0("rev_", end, "_", ask, "_", k)

  # What is in the boxes of the open dialog, falling back to what it was opened with.
  entered_reverse <- function(pending) {
    coding <- pending$coding
    for (k in seq_len(nrow(coding))) {
      for (end in c("low", "high")) {
        typed <- input[[rev_id(pending$ask, end, k)]]
        if (!is.null(typed)) coding[[end]][k] <- as.numeric(typed)
      }
    }
    coding
  }
  reverse_problems <- function(coding) {
    data <- rv$df_original %||% rv$df
    lapply(seq_len(nrow(coding)), function(k)
      reverse_range_problem(data[[coding$item[k]]], coding$low[k], coding$high[k]))
  }

  show_reverse_modal <- function(pending) {
    coding <- pending$coding
    rows <- lapply(seq_len(nrow(coding)), function(k) {
      div(class = "row",
        div(class = "col-sm-4",
          tags$strong(display_variable_labels(coding$item[k], rv$variable_labels)), tags$br(),
          tags$small(class = "hint", sprintf("answers in the data: %s to %s",
                     format(coding$observed_low[k]), format(coding$observed_high[k])))),
        div(class = "col-sm-4", numericInput(session$ns(rev_id(pending$ask, "low", k)),
                                             "Lowest answer option", coding$low[k])),
        div(class = "col-sm-4", numericInput(session$ns(rev_id(pending$ask, "high", k)),
                                             "Highest answer option", coding$high[k]))
      )
    })
    showModal(modalDialog(
      title = "Please confirm the reverse coding",
      p("This is the answer scale SEMpathy is assuming for each item. It is guessed from the answers in the data,",
        "so it is wrong if nobody picked the lowest or the highest option. Correct the numbers if needed."),
      rows,
      tags$b("Each answer will be recoded like this:"),
      uiOutput(session$ns("reverse_preview_ui")),
      footer = tagList(modalButton("Cancel"),
                       actionButton(session$ns("confirm_reverse_btn"), "Confirm and reverse", class = "btn-primary")),
      size = "l", easyClose = FALSE
    ))
  }

  output$reverse_preview_ui <- renderUI({
    pending <- pending_reverse()
    req(pending)
    coding <- entered_reverse(pending)
    problems <- reverse_problems(coding)
    tags$ul(lapply(seq_len(nrow(coding)), function(k) {
      tags$li(tags$strong(coding$item[k]), ": ",
        if (is.null(problems[[k]])) describe_reverse_coding(coding$low[k], coding$high[k])
        else tags$span(class = "text-danger", problems[[k]]))
    }))
  })

  observeEvent(input$confirm_scales_btn, {
    sg <- scale_groups_r()
    if (length(sg) == 0 && length(rv$custom_lvs) == 0) {
      showNotification("No scales detected.", type = "warning"); return()
    }
    data <- rv$df_original %||% rv$df
    ticked <- unlist(lapply(names(sg), function(prefix) input[[card_id("reverse", prefix)]]))
    ticked <- unique(as.character(ticked))
    ticked <- ticked[vapply(ticked, function(x) is.numeric(data[[x]]), logical(1))]
    if (!length(ticked)) return(apply_scales(list()))

    coding <- assumed_reverse_coding(data, sg, ticked)
    for (k in seq_len(nrow(coding))) {
      confirmed <- rv$reverse_ranges[[coding$item[k]]]
      if (!is.null(confirmed)) { coding$low[k] <- confirmed[1]; coding$high[k] <- confirmed[2] }
    }
    asked <<- asked + 1L
    pending <- list(ask = asked, coding = coding)
    pending_reverse(pending)
    show_reverse_modal(pending)
  })

  observeEvent(input$confirm_reverse_btn, {
    pending <- pending_reverse()
    req(pending)
    coding <- entered_reverse(pending)
    problems <- reverse_problems(coding)
    bad <- which(!vapply(problems, is.null, logical(1)))
    if (length(bad)) {
      showNotification(paste("Check the answer scale.", paste0(coding$item[bad], ": ", unlist(problems[bad]), collapse = "; ")),
                       type = "error", duration = 10)
      return()
    }
    pending_reverse(NULL)
    removeModal()
    apply_scales(stats::setNames(
      lapply(seq_len(nrow(coding)), function(k) as.numeric(c(coding$low[k], coding$high[k]))), coding$item))
  })

  # `ranges`: the confirmed lowest and highest answer option of each item to reverse.
  apply_scales <- function(ranges) {
    sg <- scale_groups_r()
    # Always start from the original data so repeated confirms don't double-reverse
    df <- rv$df_original %||% rv$df
    for (col in names(ranges)) df[[col]] <- reverse_item(df[[col]], ranges[[col]][1], ranges[[col]][2])
    rv$reversed_items <- as.character(names(ranges))
    rv$reverse_ranges <- ranges
    rv$reverse_confirmed <- TRUE

    lv_new <- list(); lv_parents <- list(); cards <- isolate(rv$scale_cards) %||% list()
    for (i in seq_along(sg)) {
      prefix   <- names(sg)[i]
      if (prefix %in% rv$hidden_vars) next
      # A card that was never opened has no inputs yet: take what it would show.
      defaults <- card_defaults(prefix, sg[[prefix]])
      now <- function(kind, default) input[[card_id(kind, i)]] %||% default
      card <- list(name = now("lv_name", defaults$name),
                   items = intersect(now("lv_items", defaults$items), names(df)),
                   include = isTRUE(now("lv_include", defaults$include)),
                   multi = isTRUE(now("lv_multi", defaults$multi)),
                   subfactors = now("lv_subfactors", defaults$subfactors))
      cards[[prefix]] <- card
      if (!card$include) next
      items_sel <- card$items
      if (card$multi) {
        raw_text <- card$subfactors
        for (line in strsplit(raw_text, "\n")[[1]]) {
          parts <- strsplit(trimws(line), "\\s*:\\s*")[[1]]
          if (length(parts) == 2) {
            sf_name  <- trimws(parts[1])
            sf_items <- Filter(function(x) nchar(x) > 0,
                               trimws(strsplit(parts[2], "\\s*,\\s*")[[1]]))
            sf_items <- sf_items[sf_items %in% names(df)]
            if (nchar(sf_name) > 0 && length(sf_items) >= 2) {
              lv_new[[sf_name]]     <- sf_items
              lv_parents[[sf_name]] <- prefix
            }
          }
        }
      } else {
        lv_name <- trimws(card$name)
        if (nchar(lv_name) == 0) lv_name <- prefix
        if (length(items_sel) >= 2) lv_new[[lv_name]] <- items_sel
      }
    }

    # Merge in manually-added custom latent variables so they survive re-confirmation
    # instead of being wiped out by the rebuild above (which only covers auto-detected
    # column-prefix scale groups).
    for (nm in names(rv$custom_lvs)) {
      items <- rv$custom_lvs[[nm]]
      items <- items[items %in% names(df)]
      if (length(items) >= 2) lv_new[[nm]] <- items
    }

    if (length(lv_new) == 0) {
      showNotification("No valid scales defined.", type = "warning"); return()
    }

    # Factor names go straight into lavaan syntax: make them valid, unique, and different
    # from every column name.
    typed <- names(lv_new)
    safe  <- lavaan_safe_name(typed)
    safe[safe %in% names(df)] <- paste0(safe[safe %in% names(df)], "_factor")
    safe  <- make.unique(safe, sep = "_")
    if (!identical(safe, typed)) {
      showNotification(paste("Factor names adjusted for lavaan syntax:",
                             paste(typed[safe != typed], "->", safe[safe != typed], collapse = ", ")),
                       type = "message", duration = 8)
      names(lv_new) <- safe
      if (length(lv_parents)) names(lv_parents) <- safe[match(names(lv_parents), typed)]
    }

    # Results from other data or other scale definitions must not be carried forward
    # into tables and exports.
    changed <- !identical(lv_new, rv$latent_vars) || !all(names(df) %in% names(rv$df)) ||
      !identical(df, rv$df[names(df)])
    # df was rebuilt from the original data: computed scores stay only while they are
    # still right (they were dropped from under a fitted model that used them).
    scores <- setdiff(intersect(rv$totals_added, names(rv$df)), names(df))
    if (!changed) {
      df[scores] <- rv$df[scores]
    } else if (length(scores)) {
      rv$totals_added <- character(0)
      rv$totals_notes <- character(0)
      showNotification("Scales or data changed, so the computed scale scores were removed. Compute them again.",
                       type = "warning", duration = 10)
    }
    rv$df <- df
    if (changed) {
      reset_model_results(rv, lv_new)
      # These describe the old items, so showing them beside the new scales would mislead.
      for (nm in c("reliability_results", "desc_result", "pearson_result", "spearman_result", "normality_result")) rv[[nm]] <- NULL
    }
    rv$scale_cards   <- cards
    rv$latent_vars   <- lv_new
    rv$lv_parents    <- lv_parents
    rv$factor_fits   <- list()
    rv$factor_extras <- list()
    rv$cfa_fit       <- NULL
    log_decision(rv, "Scales", "Scales and their items",
      paste0(names(lv_new), " (", vapply(lv_new, paste, "", collapse = ", "), ")", collapse = "; "))
    if (length(ranges)) log_decision(rv, "Scales", "Reverse-coded items",
      paste0(names(ranges), " (", vapply(ranges, function(r) paste(format(r), collapse = " to "), ""), ")", collapse = "; "))
    else retract_decision(rv, "Scales", "Reverse-coded items")
    showNotification(sprintf("%d scale%s confirmed. Next, check reliability.", length(lv_new), if (length(lv_new) == 1) "" else "s"), type = "message")
  }

  observeEvent(input$calc_reliability_btn, {
    req(rv$latent_vars, rv$df)
    if (length(rv$latent_vars) == 0) {
      showNotification("Confirm scales first before calculating reliability.", type = "warning"); return()
    }
    rel_method <- input$reliability_type %||% "both"
    withProgress(message = "Calculating reliability...", value = 0.5, {
      rv$reliability_results <- tryCatch(
        run_reliability(rv$df, rv$latent_vars, rel_method),
        error = function(e) data.frame(Error = paste("Reliability calculation failed:", conditionMessage(e)))
      )
    })
    log_decision(rv, "Scales", "Reliability coefficient", switch(rel_method, both = "Alpha and omega", tools::toTitleCase(rel_method)))
    session$sendCustomMessage("scrollTo", session$ns("reliability_results_ui"))
  })

  observeEvent(input$goto_totals_btn, {
    updateTabsetPanel(session, "scales_tabs", selected = "tab_scales_totals")
    session$sendCustomMessage("scrollTop", list())
  })

  # These two buttons live on mod_scales.R's own UI (Totals and Descriptives
  # sub-tabs) — moved here from server_data.R, which had no legitimate reason
  # to own them (see the Phase C cross-module reference audit).
  observeEvent(input$goto_desc_btn, {
    updateTabsetPanel(session, "scales_tabs", selected = "tab_scales_desc")
    session$sendCustomMessage("scrollTop", list())
  })

  output$reliability_results_ui <- renderUI({
    req(rv$reliability_results)
    div(class = "sem-card reliability-results-card",
      h2("Reliability"),
      p(class = "hint",
        "Alpha uses pairwise available data and its standard-error interval ",
        tags$a(href = "https://doi.org/10.1007/BF02310555", target = "_blank", style = "color:inherit;", "(Cronbach, 1951)"),
        sprintf(". Omega (one factor, Pearson correlations) uses complete rows and a percentile bootstrap interval from %s resamples. Interpretation bands (acceptable/good/excellent) follow ", format(OMEGA_BOOT, big.mark = ",")),
        "Nunnally & Bernstein (1994). ",
        "These are a first look: omega is only right if one factor fits, and for items with few response options the categorical omega from the fitted CFA is the better estimate ",
        tags$a(href = "https://doi.org/10.1177/2515245920951747", target = "_blank", style = "color:inherit;", "(Flora, 2020)"), "."),
      DTOutput(session$ns("reliability_table_inline")))
  })

  # ── Panel data: the same scales at every wave ──
  output$longitudinal_scales_ui <- renderUI({
    req(rv$df)
    if (!identical(rv$design$type, "panel")) return(NULL)
    wc <- wave_columns(names(rv$df_original %||% rv$df))
    map <- longitudinal_scale_map(rv$latent_vars %||% list())
    wave_factors <- Filter(function(items) { w <- wave_columns(items); nrow(w) == length(items) && length(unique(w$wave)) == 1 }, rv$latent_vars %||% list())
    unmatched <- setdiff(names(wave_factors), unlist(lapply(map, `[[`, "factors")))
    div(class = "sem-card", h2(sprintf("Panel data: %d waves", as.integer(rv$design$waves))),
      finding_list(Filter(Negate(is.null), list(
        if (!nrow(wc)) finding("attention", "No column names mark a wave",
          "The items cannot be matched across waves. Name each item column with its wave (for example stress1_t1, stress1_t2, stress1_t3) and load the file again.")
        else finding("info", "Each scale is defined at every wave",
          "Items measured at each wave are grouped by scale and wave (for example s_T1, s_T2): every wave is its own factor. Keep the same items at every wave and name the factors with the wave at the end (Stress_T1, Stress_T2), so they are matched across waves.",
          refs = "widaman_2010"),
        if (length(map)) finding("ok", sprintf("Matched across waves: %s", paste(sprintf("%s (waves %s, %d items)", names(map),
            vapply(map, function(m) paste(m$waves, collapse = ", "), ""), vapply(map, function(m) length(m$items), 0L)), collapse = "; ")),
          "Reliability is calculated for each wave separately: it can change over time, and a scale is only as reliable as it is at the wave you analyse. Before comparing scores over time or using them in the panel models, test on the CFA page (Invariance, across waves) whether the items measure the same thing at every wave. The joint CFA lets the same item's residuals correlate across waves.",
          refs = c("widaman_2010", "liu_2017")),
        if (length(unmatched)) finding("attention", sprintf("Not matched across waves: %s", paste(unmatched, collapse = ", ")),
          "These factors do not have the same items at the other waves. Give every wave the same items, or invariance over time cannot be tested.")))))
  })
  output$reliability_by_wave_ui <- renderUI({
    req(rv$reliability_results, identical(rv$design$type, "panel"))
    tab <- reliability_by_wave(rv$reliability_results, longitudinal_scale_map(rv$latent_vars %||% list()))
    req(tab)
    div(class = "sem-card", h2("Reliability by wave"),
      p(class = "hint", "\u03c9 where it could be estimated, otherwise \u03b1. A drop at one wave means that wave's scores carry more error; differences between waves are only interpretable if the scale is invariant over time."),
      tableOutput(session$ns("reliability_by_wave_table")))
  })
  output$reliability_by_wave_table <- renderTable({
    reliability_by_wave(rv$reliability_results, longitudinal_scale_map(rv$latent_vars %||% list()))
  }, striped = TRUE, spacing = "s")

  output$reliability_table_inline <- renderDT({
    req(rv$reliability_results)
    res <- rv$reliability_results
    if (!is.null(res$Error)) return(datatable(data.frame(Message = res$Error[1])))
    n_complete <- res$N_Complete %||% rep(NA_integer_, nrow(res))
    alpha_ci <- res$Alpha_95_CI %||% rep("Not available", nrow(res))
    omega_ci <- res$Omega_95_CI %||% rep("Not available", nrow(res))
    notes <- res$Note %||% rep("", nrow(res))
    display <- data.frame(
      Measure = res$Factor,
      Items = res$N_Items,
      `Complete N` = n_complete,
      `Cronbach's alpha` = ifelse(is.finite(res$Alpha), sprintf("%.3f", res$Alpha), "Not estimated"),
      `Alpha 95% CI` = alpha_ci,
      `Alpha interpretation` = vapply(res$Alpha, interpret_reliability, character(1)),
      `McDonald's omega` = ifelse(is.finite(res$Omega), sprintf("%.3f", res$Omega), "Not estimated"),
      `Omega 95% CI` = omega_ci,
      `Omega interpretation` = vapply(res$Omega, interpret_reliability, character(1)),
      Note = notes,
      check.names = FALSE, stringsAsFactors = FALSE
    )
    datatable(add_row_order(display),
              options = list(scrollX = TRUE, dom = "t", pageLength = 30, order = list(list(0, "asc"))),
              rownames = FALSE)
  })

  # A searchable multi-select keeps the name, item selection, and add control
  # together without making users scroll through a long checkbox list.
  output$custom_lv_items_ui <- renderUI({
    req(rv$df)
    selectizeInput(session$ns("custom_lv_items"), "Search and select items",
      choices = variable_choice_map(names(rv$df), rv$variable_labels),
      selected = character(0), multiple = TRUE,
      options = list(plugins = list("remove_button"), placeholder = "Search by label or variable ID..."))
  })

  # The joint model is prefilled from the scales. Once it has been fitted or extended it is
  # the user's own, so say what to do instead of overwriting it.
  refresh_joint_model <- function() {
    if (is.null(rv$cfa_fit) && !length(rv$hof_definitions))
      rv$cfa_model <- build_model_string(rv$latent_vars, rv$cfa_extra %||% character(0))
    else showNotification("Press \u201cRebuild from scales\u201d on the joint model to bring in this change.", type = "warning", duration = 10)
  }

  observeEvent(input$add_custom_lv_btn, {
    typed_name <- trimws(input$custom_lv_name %||% "")
    nm    <- lavaan_safe_name(typed_name)
    items <- input$custom_lv_items
    if (!nzchar(typed_name)) { showNotification("Enter a factor name before adding the measure.", type = "warning"); return() }
    if (is.null(items) || length(items) < 2) {
      showNotification("Select at least 2 items.", type = "warning"); return()
    }
    if (nm %in% c(names(scale_groups_r()), names(rv$custom_lvs))) {
      showNotification("That name matches an auto-detected scale prefix. Choose a different name.",
                        type = "warning")
      return()
    }
    if (!identical(nm, typed_name))
      showNotification(paste0("Stored the factor as ", nm, " so it is valid in lavaan syntax."),
                        type = "message", duration = 5)
    # Track separately (survives 'Confirm Scales') and reflect immediately in latent_vars.
    rv$custom_lvs[[nm]]  <- items
    rv$latent_vars[[nm]] <- items
    rv$reliability_results <- NULL
    updateTextInput(session, "custom_lv_name", value = "")
    updateSelectizeInput(session, "custom_lv_items", selected = character(0))
    refresh_joint_model()
    log_decision(rv, "Scales", paste("Added scale", nm), paste(items, collapse = ", "))
    showNotification(paste("Added", nm), type = "message")
  })

  # Remove a custom LV (button rendered inside the accordion, see lv_accordion_ui)
  observe({
    custom <- rv$custom_lvs
    for (nm in names(custom)) {
      local({
        lv_name <- nm
        safe_id <- make.names(lv_name)
        observeEvent(input[[paste0("remove_custom_lv_", safe_id)]], {
          rv$custom_lvs[[lv_name]]  <- NULL
          rv$latent_vars[[lv_name]] <- NULL
          rv$reliability_results <- NULL
          refresh_joint_model()
          retract_decision(rv, "Scales", paste("Added scale", lv_name))
          showNotification(paste("Removed", lv_name), type = "message")
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
      })
    }
  })

  # Accordion toggle / hide / show observers (driven by scale_groups_r). Once per scale:
  # a second toggle observer closes the card the first one just opened.
  observed_cards <- character(0)
  observe({
    sg <- scale_groups_r()
    for (prefix in setdiff(names(sg), observed_cards)) {
      observed_cards <<- c(observed_cards, prefix)
      local({
        pfx     <- prefix
        safe_id <- make.names(pfx)
        tid     <- paste0("lv_toggle_", safe_id)
        hid     <- paste0("hide_var_",  safe_id)
        sid     <- paste0("show_var_",  safe_id)
        observeEvent(input[[tid]], {
          if (pfx %in% rv$lv_expanded)
            rv$lv_expanded <- setdiff(rv$lv_expanded, pfx)
          else
            rv$lv_expanded <- c(rv$lv_expanded, pfx)
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
        observeEvent(input[[hid]], {
          rv$hidden_vars <- unique(c(rv$hidden_vars, pfx))
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
        observeEvent(input[[sid]], {
          rv$hidden_vars <- setdiff(rv$hidden_vars, pfx)
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
      })
    }
  })

  # When extra items are selected, append them to the main items checkgroup
  observed_extras <- character(0)
  observe({
    sg <- scale_groups_r()
    for (prefix in names(sg)) {
      extra_id <- card_id("lv_extra_items", make.names(prefix))
      if (extra_id %in% observed_extras) next
      observed_extras <<- c(observed_extras, extra_id)
      local({
        pfx <- prefix
        eid <- extra_id
        observeEvent(input[[eid]], {
          extra <- input[[eid]]
          if (length(extra) == 0) return()
          sg <- scale_groups_r()
          items_id <- card_id("lv_items", which(names(sg) == pfx))
          current  <- input[[items_id]] %||% sg[[pfx]]
          all_chk  <- union(sg[[pfx]], c(current, extra))
          selected <- union(current, extra)
          updateCheckboxGroupInput(session, items_id,
            choices  = variable_choice_map(all_chk, rv$variable_labels),
            selected = selected,
            inline   = TRUE)
        }, ignoreInit = TRUE, ignoreNULL = TRUE)
      })
    }
  })

  # ── Tab 2: Compute Totals ─────────────────────────────────────────────────

  output$totals_lv_list_ui <- renderUI({
    req(rv$latent_vars)
    nms <- names(rv$latent_vars)
    if (length(nms) == 0) return(p(class = "hint", "No latent variables defined yet."))
    div(class = "totals-measure-list", lapply(nms, function(nm) {
      div(class = "totals-measure-row",
        tags$strong(nm), tags$span(paste(length(rv$latent_vars[[nm]]), "items")))
    }))
  })

  observeEvent(input$compute_totals_btn, {
    req(rv$df, rv$latent_vars)
    type <- input$totals_type %||% "mean"
    result <- tryCatch(compute_scale_totals(rv$df, rv$latent_vars, type),
                       error = function(e) { showNotification(paste("Could not compute scores:", e$message),
                                                               type = "error", duration = 20); NULL })
    if (is.null(result)) return()
    if (!length(result$added)) {
      showNotification("No scores were added. Each measure needs at least two numeric items.",
                       type = "warning", duration = 12)
      return()
    }
    rv$df <- result$df
    rv$totals_added <- unique(c(rv$totals_added, result$added))
    rv$totals_notes <- unique(c(rv$totals_notes, result$notes))
    rv$variable_labels <- c(rv$variable_labels, result$labels)
    if (length(result$skipped)) {
      showNotification(paste("Skipped measures with fewer than two numeric items:",
                             paste(result$skipped, collapse = ", ")),
                       type = "warning", duration = 12)
    }
    showNotification(
      sprintf("Added %d score column(s).", length(result$added)),
      type = "message", duration = 8
    )
  })

  output$totals_missing_ui <- renderUI({
    notes <- rv$totals_notes
    if (!length(notes) || !length(rv$totals_added)) return(NULL)
    div(class = "alert alert-warning", tags$b("Missing answers in these scores:"),
        tags$ul(lapply(notes, tags$li)))
  })

  output$totals_preview_table <- renderDT({
    req(rv$df, length(rv$totals_added) > 0)
    cols <- rv$totals_added[rv$totals_added %in% names(rv$df)]
    if (length(cols) == 0) return(datatable(data.frame(Info = "No totals computed yet.")))
    preview <- head(rv$df[, cols, drop = FALSE], 50)
    datatable(preview, options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE)
  })

  output$download_totals_btn <- downloadHandler(
    filename = function() paste0("sempathy_data_totals_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content  = function(file) {
      req(rv$df)
      write.csv(rv$df, file, row.names = FALSE)
    }
  )

  # ── Tab 2: Descriptives ───────────────────────────────────────────────────

  output$desc_var_select_ui <- renderUI({
    req(rv$df)
    all_num  <- names(rv$df)[sapply(rv$df, is.numeric)]
    tot_cols <- character(0)
    if (length(rv$totals_added) > 0)
      tot_cols <- rv$totals_added[rv$totals_added %in% all_num]

    lv_items <- character(0)
    if (length(rv$latent_vars) > 0) {
      lv_items <- unique(unlist(rv$latent_vars, use.names = FALSE))
      lv_items <- lv_items[lv_items %in% all_num]
    }
    other_num <- setdiff(all_num, c(tot_cols, lv_items))

    # Build flat named vector (more reliable than nested list in all Shiny versions)
     make_group <- function(label, vars) {
      if (length(vars) == 0) return(character(0))
      choices <- variable_choice_map(vars, rv$variable_labels)
      names(choices) <- paste0("[", label, "] ", names(choices))
      choices
    }
    flat_choices <- c(
      make_group("Scale total", tot_cols),
      make_group("Other", other_num),
      make_group("Scale item", lv_items)
    )
    if (length(flat_choices) == 0) {
      return(p(class = "hint", "No numeric variables found. Upload data and compute totals first."))
    }

    selected_default <- if (length(tot_cols) > 0) tot_cols
                        else head(unname(flat_choices), min(8, length(flat_choices)))

    selectizeInput(session$ns("desc_vars"), NULL, choices = flat_choices,
      selected = selected_default, multiple = TRUE,
      options = list(plugins = list("remove_button"), placeholder = "Search variables..."))
  })

  observeEvent(input$desc_sel_all_btn, {
    req(rv$df)
    all_num <- names(rv$df)[sapply(rv$df, is.numeric)]
    updateSelectizeInput(session, "desc_vars", selected = all_num)
  })
  observeEvent(input$desc_desel_all_btn, {
    updateSelectizeInput(session, "desc_vars", selected = character(0))
  })

  observeEvent(input$run_desc_btn, {
    req(rv$df)
    vars <- input$desc_vars
    if (is.null(vars) || length(vars) == 0) {
      showNotification("Select at least one variable.", type = "warning"); return()
    }
    withProgress(message = "Computing descriptive statistics...", value = 0.3, {
      rv$desc_result     <- get_descriptive_stats(rv$df, vars)
      setProgress(0.5)
      rv$pearson_result  <- get_correlations(rv$df, vars, "pearson")
      setProgress(0.7)
      rv$spearman_result <- get_correlations(rv$df, vars, "spearman")
      setProgress(0.85)
      rv$normality_result <- run_normality_tests(rv$df, vars)
      setProgress(1.0)
    })
  })

  output$desc_stats_table <- renderDT({
    req(rv$desc_result)
    if (nrow(rv$desc_result) == 0) return(datatable(data.frame(Info = "No data.")))
    display <- rv$desc_result
    if ("Variable" %in% names(display)) {
      labels <- unname(rv$variable_labels[display$Variable])
      labels[is.na(labels) | !nzchar(labels)] <- display$Variable[is.na(labels) | !nzchar(labels)]
      display$Variable <- labels
    }
    datatable(display, options = list(scrollX = TRUE, dom = "t", pageLength = 30),
              rownames = FALSE) |>
      formatStyle("Skew_flag",
        backgroundColor = styleEqual(c("Flag", "OK", "—"),
                                     c("#fff3e0", "#e8f5e9", "#ffffff"))) |>
      formatStyle("Kurt_flag",
        backgroundColor = styleEqual(c("Severe", "Moderate", "OK", "—"),
                                     c("#ffebee", "#fff3e0", "#e8f5e9", "#ffffff")))
  })

  # Helper to render a correlation matrix as a DT with color
  render_cor_table <- function(cor_result) {
    if (is.null(cor_result) || is.null(cor_result$r)) {
      return(datatable(data.frame(Info = "Run descriptive analyses first.")))
    }
    r   <- cor_result$r
    p   <- cor_result$p
    n   <- nrow(r)
    ids <- rownames(r)
    nms <- unname(rv$variable_labels[ids])
    nms[is.na(nms) | !nzchar(nms)] <- ids[is.na(nms) | !nzchar(nms)]
    # Build display: upper triangle shows "r [sig]", diagonal is "—", lower blank
    display <- as.data.frame(matrix("", nrow = n, ncol = n + 1,
                                    dimnames = list(NULL, c("Variable", nms))))
    display[, "Variable"] <- nms
    for (i in seq_len(n)) {
      for (j in seq_len(n)) {
        if (i == j) {
          display[i, j + 1] <- "—"
        } else if (j > i) {
          r_val <- r[i, j]
          p_val <- if (!is.null(p)) p[i, j] else NA
          sig   <- if (!is.na(p_val)) {
            if      (p_val < .001) "***"
            else if (p_val < .01)  "**"
            else if (p_val < .05)  "*"
            else                   ""
          } else ""
          # APA: no leading zero
          r_str <- sub("^0\\.", ".", sub("^-0\\.", "-.", sprintf("%.2f", r_val)))
          display[i, j + 1] <- paste0(r_str, sig)
        }
      }
    }
    datatable(display, options = list(scrollX = TRUE, dom = "t", pageLength = 30),
              rownames = FALSE)
  }

  output$pearson_cor_table  <- renderDT({ render_cor_table(rv$pearson_result)  })
  output$spearman_cor_table <- renderDT({ render_cor_table(rv$spearman_result) })

  output$normality_table <- renderDT({
    req(rv$normality_result)
    if (nrow(rv$normality_result) == 0) return(datatable(data.frame(Info = "No data.")))
    display <- rv$normality_result
    if ("Variable" %in% names(display))
      display$Variable <- display_variable_labels(display$Variable, rv$variable_labels)
    # Spelled-out headers so SW/AD/KS aren't opaque abbreviations. DT's colnames=
    # takes c('New label' = 'old_column_name') and only changes what's displayed,
    # so formatStyle() below still matches by the real (unrenamed) column name.
    header_map <- c(
      "Shapiro-Wilk W" = "SW_W", "Shapiro-Wilk p" = "SW_p", "SW: non-normal?" = "SW_sig",
      "Anderson-Darling A" = "AD_A", "Anderson-Darling p" = "AD_p", "AD: non-normal?" = "AD_sig",
      "Kolmogorov-Smirnov D" = "KS_D", "Kolmogorov-Smirnov p" = "KS_p", "KS: non-normal?" = "KS_sig",
      "SE (skew)" = "SES", "SE (kurtosis)" = "SEK", "Z (skew)" = "Z_skew", "Z (kurtosis)" = "Z_kurt",
      "Z-test: non-normal?" = "Z_sig", "Skew/kurtosis rule: normal?" = "SK_Normal"
    )
    header_map <- header_map[header_map %in% names(display)]
    # Once colnames= has renamed a column, formatStyle() only knows it by the new name;
    # styling by the old name made the whole table fail to render.
    shown_as <- function(column) names(header_map)[match(column, header_map)]
    non_normal <- styleEqual(c("Yes", "No", "—"), c("#c62828", "#1b5e20", "#aaaaaa"))
    # SK_Normal / Z_sig ask "is it normal?", so their colors are the other way round.
    normal <- styleEqual(c("Yes", "No", "—"), c("#1b5e20", "#c62828", "#aaaaaa"))
    datatable(display, colnames = header_map,
              options = list(scrollX = TRUE, dom = "t", pageLength = 30),
              rownames = FALSE) |>
      formatStyle(shown_as("SW_sig"), color = non_normal, fontWeight = "bold") |>
      formatStyle(shown_as("AD_sig"), color = non_normal, fontWeight = "bold") |>
      formatStyle(shown_as("KS_sig"), color = non_normal, fontWeight = "bold") |>
      formatStyle(shown_as("SK_Normal"), color = normal, fontWeight = "bold") |>
      formatStyle(shown_as("Z_sig"), color = normal, fontWeight = "bold")
  })

  # ── Directional correlation tables ───────────────────────────────────────────
  render_dir_cor_table <- function(cor_result, mode) {
    if (is.null(cor_result) || is.null(cor_result$r))
      return(datatable(data.frame(Info = "Run descriptive analyses first.")))
    r   <- cor_result$r
    p   <- cor_result$p
    n   <- nrow(r)
    nms <- display_variable_labels(rownames(r), rv$variable_labels)
    display <- as.data.frame(matrix("", n, n + 1,
                                    dimnames = list(NULL, c("Variable", nms))))
    display[, "Variable"] <- nms

    # APA r format: no leading zero, negative sign only for negative values
    apa_r <- function(v) {
      if (is.na(v)) return("—")
      s <- sub("^0\\.", ".", sub("^-0\\.", "-.", sprintf("%.2f", v)))
      s
    }

    for (i in seq_len(n)) {
      for (j in seq_len(n)) {
        if (i == j) { display[i, j + 1] <- "—"; next }
        if (j <= i) next   # upper triangle only
        r_val <- r[i, j]
        p_two <- if (!is.null(p)) p[i, j] else NA

        # One-tailed p depends on mode and observed sign
        p_one <- if (is.na(p_two) || is.na(r_val)) {
          NA
        } else if (mode == "auto") {
          p_two / 2   # test in the observed direction
        } else if (mode == "positive") {
          if (r_val > 0) p_two / 2 else 1 - p_two / 2
        } else {  # negative
          if (r_val < 0) p_two / 2 else 1 - p_two / 2
        }

        sig <- if (!is.na(p_one)) {
          if      (p_one < .001) "***"
          else if (p_one < .01)  "**"
          else if (p_one < .05)  "*"
          else                   ""
        } else ""

        # Coefficient unchanged; stars appended after value
        display[i, j + 1] <- paste0(apa_r(r_val), sig)
      }
    }
    datatable(display, options = list(scrollX = TRUE, dom = "t", pageLength = 30),
              rownames = FALSE)
  }

  output$pearson_dir_table <- renderDT({
    req(rv$pearson_result, rv$pearson_result$r)
    render_dir_cor_table(rv$pearson_result, input$cor_dir_mode %||% "auto")
  })
  output$spearman_dir_table <- renderDT({
    req(rv$spearman_result, rv$spearman_result$r)
    render_dir_cor_table(rv$spearman_result, input$cor_dir_mode %||% "auto")
  })

  # ── Exploratory factor analysis ──────────────────────────────────────────────
  output$efa_items_ui <- renderUI({
    req(rv$df)
    num <- names(rv$df)[vapply(rv$df, is.numeric, logical(1))]
    selectizeInput(session$ns("efa_items"), "Items", choices = variable_choice_map(num, rv$variable_labels), multiple = TRUE,
                   selected = isolate(input$efa_items) %||% efa_default_items(rv$df, rv$latent_vars), width = "100%")
  })

  observeEvent(input$run_efa_btn, {
    req(rv$df)
    items <- input$efa_items %||% character(0)
    if (length(items) < 3) { showNotification("Choose at least three items.", type = "warning"); return() }
    split <- efa_split(nrow(rv$df), isTRUE(input$efa_half))
    d <- rv$df[split$efa, items, drop = FALSE]
    ord <- intersect(items, rv$ordinal_cols %||% character(0))
    res <- tryCatch(withProgress(message = "Running the EFA", value = .3, {
      k <- efa_n_factors(d, items, ord)
      nf <- if (identical(input$efa_nfactors, "auto")) k$suggested else as.integer(input$efa_nfactors)
      nf <- max(1L, min(nf, length(items) - 1L))
      fit <- run_efa(d, items, nf, ord, input$efa_rotation %||% "oblimin", input$efa_fm %||% "minres")
      list(fit = fit, k = k, omega = tryCatch(efa_omega(fit), error = function(e) NULL),
           neighbours = tryCatch(efa_neighbours(d, items, nf, ord, input$efa_rotation %||% "oblimin", input$efa_fm %||% "minres"), error = function(e) NULL))
    }), error = function(e) { showNotification(paste("The EFA could not be run:", conditionMessage(e)), type = "error", duration = 20); NULL })
    req(res)
    rv$efa_result <- c(res, list(split = split, half = isTRUE(input$efa_half), n_total = nrow(rv$df)))
    log_decision(rv, "Scales", "Exploratory factor analysis",
      sprintf("%d items, %d factor%s (%s), %s rotation, %s%s", length(items), res$fit$nfactors, if (res$fit$nfactors == 1) "" else "s",
              if (identical(input$efa_nfactors, "auto")) "parallel analysis" else "chosen", res$fit$rotation, res$fit$fm,
              if (isTRUE(input$efa_half)) sprintf("; random half of %d rows", nrow(rv$df)) else ""))
  })

  output$efa_findings_ui <- renderUI({
    r <- rv$efa_result; req(r)
    finding_list(c(explain_efa(r$fit, r$k),
      if (r$half) list(finding("info", sprintf("Run on a random half: %d of %d rows", length(r$split$efa), r$n_total),
        "The other half is kept for the CFA, so the CFA tests the structure on people the EFA did not see."))),
      if (!is.null(r$neighbours) && nrow(r$neighbours) > 1) tags$details(class = "sem-inline-details",
        tags$summary("Solutions with one factor fewer and one more"),
        p(class = "hint", "Compare neighbouring solutions before settling on one: the cleanest has salient loadings, few cross-loadings and no factor with fewer than three items."),
        tableOutput(session$ns("efa_neighbours_table"))))
  })
  output$efa_neighbours_table <- renderTable({
    nb <- rv$efa_result$neighbours; req(nb)
    nb$RMSEA <- num0(nb$RMSEA, 3); nb$RMSR <- num0(nb$RMSR, 3)
    nb
  }, digits = 0, align = "r")
  output$efa_loadings_table <- renderDT({
    r <- rv$efa_result; req(r)
    L <- r$fit$loadings; a <- efa_assignment(r$fit)
    tab <- data.frame(Item = display_variable_labels(rownames(L), rv$variable_labels), check.names = FALSE, stringsAsFactors = FALSE)
    for (j in colnames(L)) tab[[j]] <- num0(L[, j], 2)
    tab[["h\u00b2"]] <- num0(r$fit$communality[rownames(L)], 2)
    tab$Note <- a$Flag
    salient <- abs(L) >= EFA_RULES$primary
    dt <- datatable(tab, options = list(dom = "t", ordering = FALSE, pageLength = 200,
                    columnDefs = list(list(className = "dt-right", targets = seq_len(ncol(L) + 1)))), rownames = FALSE)
    for (j in seq_len(ncol(L))) dt <- formatStyle(dt, colnames(L)[j], fontWeight = styleEqual(tab[[colnames(L)[j]]][salient[, j]], "bold"))
    dt
  })
  output$efa_phi_table <- renderDT({
    r <- rv$efa_result; req(r)
    validate(need(!is.null(r$fit$phi), "One factor, or an orthogonal rotation: no factor correlations."))
    p <- r$fit$phi; tab <- data.frame(Factor = rownames(p), apply(p, 2, num0, digits = 2), check.names = FALSE)
    datatable(tab, options = list(dom = "t", ordering = FALSE), rownames = FALSE)
  })
  # Suggested scales, named after the confirmed scale they overlap most with, if any.
  efa_named_scales <- reactive({
    r <- rv$efa_result; req(r)
    sc <- efa_scales(r$fit)
    if (!length(sc)) return(sc)
    old <- rv$latent_vars %||% list()
    nm <- vapply(names(sc), function(f) {
      overlap <- vapply(old, function(items) length(intersect(items, sc[[f]])), 0)
      if (length(overlap) && max(overlap) >= length(sc[[f]]) / 2) return(names(old)[which.max(overlap)])
      # Items named like SUP1, SUP2 ... give the factor their shared stem.
      stem <- unique(sub("_?[0-9]+[A-Za-z]?$", "", sc[[f]]))
      if (length(stem) == 1 && nzchar(stem) && !identical(stem, sc[[f]][1])) lavaan_safe_name(stem) else paste0("Factor", sub("^F", "", f))
    }, "")
    out <- stats::setNames(sc, make.unique(nm, sep = "_"))
    attr(out, "factor") <- stats::setNames(as.list(names(sc)), names(out))   # F1, F2 ... for the omega lookup
    out
  })
  output$efa_use_ui <- renderUI({
    sc <- efa_named_scales()
    if (!length(sc)) return(p(class = "hint", "No factor has two or more items that load on it alone, so there is nothing to turn into scales."))
    tagList(p(class = "hint", "Scales from the items that load on one factor only (salient, no cross-loading). Items left out stay in the data."),
      tags$ul(class = "sem-path-readback", lapply(names(sc), function(n) {
        om <- rv$efa_result$omega[attr(sc, "factor")[[n]] %||% ""]
        tags$li(HTML(sprintf("<b>%s</b>: %s%s", htmltools::htmlEscape(n),
          htmltools::htmlEscape(paste(display_variable_labels(sc[[n]], rv$variable_labels), collapse = ", ")),
          if (length(om) && !is.na(om)) sprintf(" (\u03c9 = %s)", num0(om, 2)) else "")))
      })))
  })
  observeEvent(input$efa_use_btn, {
    sc <- efa_named_scales()
    if (!length(sc)) return()
    rv$custom_lvs <- sc
    rv$latent_vars <- sc
    # The scales found from column names would otherwise come back on the next Confirm.
    rv$hidden_vars <- unique(c(rv$hidden_vars, names(scale_groups_r())))
    rv$reliability_results <- NULL
    refresh_joint_model()
    log_decision(rv, "Scales", "Scales from the EFA", paste(sprintf("%s: %s", names(sc), vapply(sc, paste, "", collapse = ", ")), collapse = "; "))
    showNotification("The EFA's factors are now your scales. Rename them or confirm them on the first tab.", type = "message")
    updateTabsetPanel(session, "scales_tabs", selected = "tab_scales_main")
  })
  output$efa_holdout_ui <- renderUI({
    r <- rv$efa_result; req(r, r$half, length(r$split$holdout))
    if (!is.null(rv$cfa_fit)) return(p(class = "hint", "A CFA is already fitted on all rows; reload the data to switch to the hold-out half."))
    actionButton(session$ns("efa_holdout_btn"), sprintf("Continue with the other half (%d rows)", length(r$split$holdout)), class = "btn-outline-secondary")
  })
  observeEvent(input$efa_holdout_btn, {
    r <- rv$efa_result; req(r, length(r$split$holdout), is.null(rv$cfa_fit))
    keep <- r$split$holdout
    rv$df <- rv$df[keep, , drop = FALSE]
    if (!is.null(rv$df_original) && nrow(rv$df_original) == r$n_total) rv$df_original <- rv$df_original[keep, , drop = FALSE]
    rv$reliability_results <- NULL; rv$desc_result <- NULL
    log_decision(rv, "Scales", "Hold-out half for the CFA",
                 sprintf("%d of %d rows (the half the EFA did not use); random split, seed 2026", length(keep), r$n_total))
    showNotification(sprintf("Continuing with the %d rows the EFA did not see.", length(keep)), type = "message")
  })

  })
}
