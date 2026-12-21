#' @include helpers_longitudinal.R
NULL

# A draft Methods section, written from what was actually run (rv), with in-text citations and
# an APA reference list built from the Crossref-verified records (helpers_references.R).
#
# Sentences are character strings in which "{key}" stands for a parenthetical citation and
# "{@key}" for a narrative one; methods_html() turns them into links and methods_text() into
# plain text for a manuscript. methods_references() lists exactly the works cited.

# APA: numbers below 10 in words in running text.
.count_word <- function(n, capital = FALSE) {
  w <- if (n >= 0 && n <= 9) c("zero", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine")[n + 1] else format(n, big.mark = ",")
  if (capital) paste0(toupper(substr(w, 1, 1)), substr(w, 2, nchar(w))) else w
}
.and_list <- function(x) if (length(x) <= 1) x else paste(paste(utils::head(x, -1), collapse = ", "), "and", utils::tail(x, 1))

methods_sections <- function(rv) {
  out <- list()
  add <- function(heading, ...) out[[length(out) + 1]] <<- list(heading = heading, sentences = c(...))
  flags <- app_flags(rv)
  add("Software", sprintf("Analyses were conducted in R %s.%s with %s, through the SEMpathy interface.", R.version$major, R.version$minor,
                          .and_list(pkgs[!is.na(pkgs)])))

  # Respecification, with the recorded rationale
  changes <- Filter(function(e) isTRUE(e$needs_reason), active_decisions(rv))
  if (length(changes)) add("Model modification",
    "Because data-driven modifications capitalise on chance {maccallum}, each is reported with its rationale.",
    sprintf("%s post hoc modification%s %s made on the basis of modification indices or item diagnostics: %s.",
            .count_word(length(changes), TRUE), if (length(changes) == 1) "" else "s", if (length(changes) == 1) "was" else "were",
            paste(vapply(changes, function(e) paste0(sub("^Added ", "", sub("^Removed item ", "removed ", e$decision)),
              if (nzchar(e$reason)) paste0(" (", e$reason, ")") else " (no rationale recorded)"), ""), collapse = "; ")))

  # Structural model, mediation, moderation
  if (flags$has_sem) add("Structural model",
    paste0("The structural model was estimated with the same estimator and missing-data treatment: ", apa_fit(get_fit_indices(rv$sem_fit)), "."),
    if (flags$has_cfa && isTRUE(all.equal(get_fit_indices(rv$sem_fit)$df, get_fit_indices(rv$cfa_fit)$df)))
      "Because the structural part is saturated, its fit is equivalent to that of the measurement model.",
    if (flags$has_mediation) {
      boot <- isTRUE(rv$med_result$use_bootstrap)
      sprintf("Indirect effects were estimated as products of coefficients with %s {preacher; shrout_bolger}%s.",
              if (boot) sprintf("percentile bootstrap confidence intervals (B = %s; estimated by maximum likelihood)", format(rv$med_result$n_bootstrap %||% NA, big.mark = ","))
              else "delta-method confidence intervals",
              if (boot) "" else "; bootstrap intervals are generally preferred because the distribution of the product is asymmetric")
    })
  if (flags$has_modsem) add("Latent moderation",
    sprintf("The latent interaction was estimated with the %s method {klein} using modsem; conditional effects were probed with simple slopes and the Johnson-Neyman technique {bauer_curran; preacher_probing}.",
            toupper(rv$modsem_result$method %||% "qml")))
  if (!is.null(rv$panel_net)) add("Panel network",
    sprintf("Temporal, contemporaneous and between-person networks were estimated with the panel graphical vector-autoregressive model {epskamp_panel} by full-information maximum likelihood%s.",
            if (isTRUE(rv$panel_net$pruned)) ", pruning edges at alpha = .01" else ""))
  out
}

# Keys cited anywhere in the sections, in order of first appearance.
methods_keys <- function(sections) {
  text <- paste(unlist(lapply(sections, `[[`, "sentences")), collapse = " ")
  keys <- unlist(strsplit(unlist(regmatches(text, gregexpr("(?<=\\{)@?[a-z0-9_; @]+(?=\\})", text, perl = TRUE))), ";\\s*"))
  unique(intersect(sub("^@", "", trimws(keys)), names(REFS)))
}

# "{a; b}" -> "(A, 2001; B, 2002)", "{@a}" -> "A (2001)".
.resolve_citations <- function(sentence, link) {
  pieces <- regmatches(sentence, gregexpr("\\{[^}]+\\}", sentence))[[1]]
  rest <- regmatches(sentence, gregexpr("\\{[^}]+\\}", sentence), invert = TRUE)[[1]]
  out <- list(rest[1])
  for (i in seq_along(pieces)) {
    keys <- trimws(strsplit(gsub("[{}]", "", pieces[i]), ";")[[1]])
    narrative <- all(startsWith(keys, "@"))
    keys <- sub("^@", "", keys)
    if (link) {
      out <- c(out, list(as.character(if (narrative) cite_narrative(keys[1]) else cite(keys))))
    } else {
      out <- c(out, list(if (narrative) {
        parts <- regmatches(REFS[[keys[1]]]$short, regexec("^(.*), ([0-9]{4})$", REFS[[keys[1]]]$short))[[1]]
        sprintf("%s (%s)", parts[2], parts[3])
      } else paste0("(", paste(vapply(keys, function(k) REFS[[k]]$short, ""), collapse = "; "), ")")))
    }
    out <- c(out, list(rest[i + 1]))
  }
  if (link) {
    # Text pieces are escaped, links are kept; one string, so no spaces appear before punctuation.
    text <- vapply(seq_along(out), function(i) if (i %% 2 == 1) htmltools::htmlEscape(out[[i]]) else out[[i]], "")
    paste(text, collapse = "")
  } else paste(unlist(out), collapse = "")
}

methods_html <- function(sections) {
  tagList(lapply(sections, function(s) tagList(
    h3(s$heading), p(HTML(paste(vapply(s$sentences, .resolve_citations, "", link = TRUE), collapse = " "))))))
}

methods_text <- function(sections) {
  paste(vapply(sections, function(s) paste0(s$heading, "\n", paste(vapply(s$sentences, .resolve_citations, "", link = FALSE), collapse = " ")), ""),
        collapse = "\n\n")
}

methods_references_text <- function(keys) {
  records <- reference_records()
  refs <- vapply(keys, function(k) if (!is.null(records[[k]])) apa_reference_text(records[[k]], REFS[[k]]$doi) else REFS[[k]]$full, "")
  sort(refs)
}

methods_references_html <- function(keys) {
  records <- reference_records()
  order <- order(vapply(keys, function(k) if (!is.null(records[[k]])) apa_reference_text(records[[k]]) else REFS[[k]]$full, ""))
  tags$ol(class = "sem-reference-list", lapply(keys[order], function(k) tags$li(apa_reference(k))))
}

# ── Results ───────────────────────────────────────────────────────────────────
# A draft Results section in APA style, from the fitted objects. Same sentence format as the
# Methods ("{key}" for citations), so it shares the renderers above.
results_sections <- function(rv) {
  out <- list()
  add <- function(heading, ...) { s <- c(...); if (length(s)) out[[length(out) + 1]] <<- list(heading = heading, sentences = s) }
  flags <- app_flags(rv)

  if (flags$has_cfa) {
    load <- lavaan::standardizedSolution(rv$cfa_fit)
    load <- load[load$op == "=~", ]
    rel <- tryCatch(get_model_implied_reliability(rv$cfa_fit), error = function(e) NULL)
    omega <- if (is.data.frame(rel) && "\u03c9_t (total)" %in% names(rel)) rel[["\u03c9_t (total)"]] else NULL
    htmt <- tryCatch(htmt_matrix(rv$df, rv$latent_vars, rv$ordinal_cols), error = function(e) NULL)
    add("Measurement model",
      sprintf("The %s-factor measurement model fit the data %s, %s.", .count_word(length(rv$latent_vars)),
              switch(evaluate_fit(get_fit_indices(rv$cfa_fit)), GOOD = "well", ACCEPTABLE = "acceptably", SATURATED = "perfectly by construction", "poorly"),
              apa_fit(get_fit_indices(rv$cfa_fit))),
      sprintf("Standardized loadings ranged from %s to %s.", num0(min(load$est.std), 2), num0(max(load$est.std), 2)),
      if (length(omega) && !anyNA(omega)) sprintf("Model-based reliability (\u03c9) ranged from %s to %s.", num0(min(omega), 2), num0(max(omega), 2)),
      if (!is.null(htmt)) sprintf("All heterotrait-monotrait ratios were %s .85 (maximum = %s), %s {henseler}.",
        if (max(htmt, na.rm = TRUE) < .85) "below" else "not all below", num0(max(htmt, na.rm = TRUE), 2),
        if (max(htmt, na.rm = TRUE) < .85) "supporting discriminant validity" else "raising doubts about discriminant validity"))
  }
  if (flags$has_sem) {
    p <- lavaan::parameterEstimates(rv$sem_fit, standardized = TRUE)
    p <- p[p$op == "~", ]
    r2 <- tryCatch(lavaan::lavInspect(rv$sem_fit, "rsquare"), error = function(e) NULL)
    r2 <- r2[intersect(names(r2), unique(p$lhs))]
    add("Structural model",
      paste0("The structural model fit as follows: ", apa_fit(get_fit_indices(rv$sem_fit)), "."),
      paste0(paste(sprintf("%s predicted %s (\u03b2 = %s, %s)", p$rhs, p$lhs, num0(p$std.all, 2), vapply(p$pvalue, pval, "")), collapse = "; "), "."),
      if (length(r2)) paste0("The model explained ", .and_list(sprintf("%.0f%% of the variance in %s", 100 * r2, names(r2))), "."))
  }
  if (flags$has_mediation) {
    ind <- rv$med_result$table[grepl("^(ind|total_ind)", rv$med_result$table$Effect), ]
    add("Indirect effects", paste0(paste(sprintf("The indirect effect %s was %s, 95%% CI %s",
      vapply(ind$Effect, effect_name, "", med_paths = rv$med_paths), num(ind$Estimate, 3), ind$`95% CI`), collapse = "; "), "."))
  }
  if (flags$has_modsem) {
    f <- explain_interaction(rv$modsem_result)
    if (length(f)) add("Latent moderation", paste0(f[[1]]$title, "."))
  }
  if (!is.null(rv$panel_result$riclpm) && is_lav(rv$panel_result$riclpm)) {
    res <- rv$panel_result
    ri <- panel_effects(res$riclpm, res$series)
    lagged <- ri[ri$Kind == "Cross-lagged", ]
    add("Panel model",
      paste0("The RI-CLPM fit as follows: ", apa_fit(get_fit_indices(res$riclpm)), "."),
      paste0("Within persons, ", paste(sprintf("%s predicted later %s (\u03b2 = %s, %s)", lagged$From, lagged$To, num0(lagged$Beta, 2),
                                               vapply(lagged$p, pval, "")), collapse = "; "), "."))
  }
  if (!is.null(rv$dsem_result) && dsem_convergence(rv$dsem_result)$ok) {
    e <- dsem_effects(rv$dsem_result)
    lagged <- e[grepl("^(Autoregression|Cross-lag)", e$Effect), ]
    add("Dynamic structural equation model", paste0(paste(sprintf("%s = %s, 95%% CrI %s", lagged$Effect, num(lagged$Estimate, 2),
      vapply(seq_len(nrow(lagged)), function(i) ci(lagged$Lower[i], lagged$Upper[i]), "")), collapse = "; "), "."))
  }
  out
}
