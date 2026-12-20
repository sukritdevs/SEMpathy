#' @include helpers_ui_system.R
#' @include app_config.R
NULL

# The guidance engine: plain functions from the analysis state to advice. No Shiny inputs,
# no side effects (except record_spec). `rv` may be the app's reactiveValues or a list.

# ── Where the user is ─────────────────────────────────────────────────────────

app_flags <- function(rv) {
  has    <- function(x) !is.null(x) && !(is.data.frame(x) && !nrow(x))
  data   <- has(rv$df)
  scales <- data && length(rv$latent_vars) > 0
  cfa    <- has(rv$cfa_fit)
  sem    <- has(rv$sem_fit)
  list(
    has_data = data, has_scales = scales, has_reliability = has(rv$reliability_results),
    has_totals = length(rv$totals_added) > 0, has_descriptives = has(rv$desc_result),
    has_cfa = cfa, has_sem = sem,
    has_mediation = has(rv$med_result), has_modsem = has(rv$modsem_result),
    has_slopes = has(rv$simple_slopes), has_jn = has(rv$jn_result),
    has_multipath = has(rv$multipath_result), has_dimensionality = has(rv$dim_compare),
    has_invariance = has(rv$invariance_result),
    has_latent_network = has(rv$latent_network),
    has_panel = has(rv$panel_result), has_panel_net = has(rv$panel_net), has_dsem = has(rv$dsem_result),
    dsem_running = isTRUE(rv$dsem_running), dsem_waiting = !has(rv$dsem_result) && !isTRUE(rv$dsem_running),
    has_log = length(rv$decision_log) > 0,
    # A session restored without its data still has results to show, so results open a page too.
    open_tab_home = TRUE, open_tab_data = TRUE,
    open_tab_scales = data || length(rv$latent_vars) > 0,
    open_tab_cfa = scales || cfa,
    open_tab_sem = cfa || sem,
    open_tab_moderation = cfa || has(rv$modsem_result) || has(rv$multipath_result),
    open_tab_longitudinal = data || has(rv$panel_result) || has(rv$dsem_result),
    open_tab_export = data || cfa || sem || has(rv$panel_result) || has(rv$dsem_result),
    open_tab_trail = TRUE, open_tab_learn = TRUE
  )
}

# What each page needs, said as an instruction. Read by the gate, the sidebar and the footer.
PAGE_GATES <- list(
  tab_scales = list(title = "Bring in some data first",
    text = "Scales are groups of questionnaire items, so there has to be a dataset to find them in.",
    page = "tab_data", cta = "Go to Data"),
  tab_cfa = list(title = "Confirm your scales first",
    text = "Confirmatory factor analysis tests whether items belong together the way you say they do. It needs to know which items make up each scale.",
    page = "tab_scales", cta = "Go to Scales"),
  tab_sem = list(title = "Fit your measurement model first",
    text = "Paths between constructs only mean something once the items measure those constructs well. Fit the joint CFA, then come back.",
    page = "tab_cfa", cta = "Go to CFA"),
  tab_moderation = list(title = "Fit your measurement model first",
    text = "Moderation asks whether one construct changes the effect of another. It builds on your joint CFA.",
    page = "tab_cfa", cta = "Go to CFA"),
  tab_longitudinal = list(title = "Bring in your data first",
    text = "Change over time needs repeated measurements: a few waves per person, or many diary entries.",
    page = "tab_data", cta = "Go to Data"),
  tab_export = list(title = "Nothing to export yet",
    text = "Reports are assembled from the analyses you have run. Load a dataset to begin.",
    page = "tab_data", cta = "Go to Data")
)

# ── Are results still up to date? ─────────────────────────────────────────────

# What a result depends on. Stored in rv$specs when it is computed and compared later.
current_spec <- function(rv, key) {
  items <- unlist(rv$latent_vars, use.names = FALSE)
  measurement <- list(measurement = trimws(rv$cfa_model %||% ""))
  settings <- list(estimator = rv$estimator, missing = rv$missing_choice,
                   ordinal = sort(as.character(intersect(rv$ordinal_cols, items))))
  switch(key,
    cfa = , sem = , mediation = c(measurement, settings),
    moderation = c(measurement, list(structural = trimws(rv$sem_model %||% ""))),
    stop("Unknown analysis: ", key))
}

record_spec <- function(rv, key) {
  specs <- rv$specs %||% list()
  specs[[key]] <- current_spec(rv, key)
  rv$specs <- specs
}

# Results from projects saved before specs existed are never called stale: we cannot know.
stale_analyses <- function(rv) {
  results <- list(cfa = rv$cfa_fit, sem = rv$sem_fit, mediation = rv$med_result, moderation = rv$modsem_result)
  vapply(c(cfa = "cfa", sem = "sem", mediation = "mediation", moderation = "moderation"), function(key) {
    spec <- rv$specs[[key]]
    !is.null(results[[key]]) && !is.null(spec) && !identical(spec, current_spec(rv, key))
  }, logical(1))
}

# ── The one thing to do next ──────────────────────────────────────────────────

next_step <- function(rv) {
  step  <- function(page, title, why, cta) list(page = page, title = title, why = why, cta = cta)
  flags <- app_flags(rv)
  stale <- stale_analyses(rv)

  if (!flags$has_data && !flags$has_cfa)
    return(step("tab_data", "Bring in your data", "Upload a CSV or Excel file, or practise with an example.", "Go to Data"))
  lon_shape <- rv$lon$shape %||% (if (flags$has_data) longitudinal_hint(rv$df))
  if (!is.null(lon_shape) && !flags$has_scales && !flags$has_cfa) {
    done <- flags$has_panel || flags$has_dsem
    if (done) return(step("tab_export", "Write it up", "Download a script that reproduces the model, and the results.", "Go to Report"))
    return(step("tab_longitudinal", if (identical(lon_shape, "diary")) "Model the ups and downs" else "Separate stable differences from change",
      "Your data has repeated measurements, so the Change over time page is the place to start.", "Open Change over time"))
  }
  if (!flags$has_scales && !flags$has_cfa)
    return(step("tab_scales", "Say which items belong together",
                "SEMpathy has grouped your columns by name. Check the groups and confirm them.", "Review scales"))
  if (stale[["cfa"]])
    return(step("tab_cfa", "Refit the measurement model",
                "The model or its settings changed after you fitted it.", "Refit CFA"))
  if (!flags$has_cfa) {
    if (!flags$has_reliability)
      return(step("tab_scales", "Check reliability",
                  "See whether each scale's items hang together before you build a model on them.", "Check reliability"))
    return(step("tab_cfa", "Test the measurement model",
                "Check that the items measure the constructs you think they do.", "Go to CFA"))
  }
  status <- tryCatch(evaluate_fit(get_fit_indices(rv$cfa_fit)), error = function(e) "POOR")
  if (status %in% c("POOR", "NOT CONVERGED") && !flags$has_sem)
    return(step("tab_cfa", "Find out why the measurement model fits poorly",
                "Paths between badly measured constructs are hard to interpret, so sort this out first.", "Inspect the CFA"))
  if (stale[["sem"]])
    return(step("tab_sem", "Refit the structural model",
                "The measurement model or settings changed after it was fitted.", "Refit SEM"))
  if (!flags$has_sem)
    return(step("tab_sem", "Draw the paths between your constructs",
                "Turn your hypotheses into arrows, then estimate them.", "Go to SEM"))
  if (length(unexplained_decisions(rv)))
    return(step("tab_trail", "Write down why you changed the model",
                "Some changes have no reason recorded. Reviewers will ask.", "Open method log"))
  step("tab_export", "Write it up",
       "Download a draft report, the tables and a script that reproduces everything.", "Go to Report")
}

# "diary" or "panel" when the data clearly has that shape, otherwise NULL.
longitudinal_hint <- function(df) {
  if (is.null(df)) return(NULL)
  shape <- tryCatch(detect_data_shape(df)$shape, error = function(e) "")
  if (shape %in% c("diary", "panel")) shape
}

# ── Is this dataset ready? ────────────────────────────────────────────────────

data_readiness <- function(df, ordinal_cols = character(0), latent_vars = list(), labels = NULL) {
  if (is.null(df)) return(list())
  n <- nrow(df)
  plural <- function(k, one, many) if (k == 1) one else many
  shown <- function(x, max = 4) {
    names <- display_variable_labels(x, labels)
    paste0(paste(utils::head(names, max), collapse = ", "),
           if (length(x) > max) sprintf(" and %d more", length(x) - max))
  }
  items <- intersect(unlist(latent_vars, use.names = FALSE), names(df))
  scope <- if (length(items)) items else names(df)
  out <- list()

  out$size <- if (n < 100) finding("attention", sprintf("%d people is a small sample for SEM", n),
      "Estimates will be unstable, and complex models may not converge.",
      "Keep the model simple (few factors, few paths) and report the sample size as a limitation.", "wolf")
    else if (n < 200) finding("info", sprintf("%d people is workable for a small model", n),
      "How many you need depends on the model: simulations have found requirements from 30 to 460 cases.", refs = "wolf")
    else finding("ok", sprintf("%s people", format(n, big.mark = ",")),
      "A reasonable size for many models. Weak loadings or many factors call for more.", refs = "wolf")

  miss <- vapply(df[scope], function(x) mean(is.na(x)), numeric(1))
  total <- mean(miss)
  out$missing <- if (total == 0) finding("ok", "No missing answers") else {
    worst <- names(miss)[which.max(miss)]
    finding(if (max(miss) > .20 || total > .05) "attention" else "info",
      sprintf("%s of answers are missing", if (total < .001) "Under 0.1%" else sprintf("%.1f%%", 100 * total)),
      sprintf("The question skipped most is \u201c%s\u201d (%.0f%%).", shown(worst), 100 * max(miss)),
      if (max(miss) > .20) "Find out why that question was skipped so often before you rely on it.", "enders")
  }

  constant <- names(df)[vapply(df, function(x) length(unique(x[!is.na(x)])) <= 1, logical(1))]
  if (length(constant)) out$constant <- finding("attention",
    sprintf("%d column%s only one answer", length(constant), plural(length(constant), " has", "s have")),
    paste0(shown(constant), "."), "Leave these out of your scales. A model cannot use an item that never varies.")

  ordinal <- intersect(ordinal_cols, scope)
  sparse <- ordinal[vapply(df[ordinal], function(x) any(table(x) %in% 1:4), logical(1))]
  if (length(sparse)) out$sparse <- finding("info",
    sprintf("%d item%s an answer option almost nobody chose", length(sparse), plural(length(sparse), " has", "s have")),
    sprintf("Fewer than 5 people picked it: %s.", shown(sparse)),
    "Usually harmless. If a model fails to converge, merging that option with its neighbour often helps.")

  other <- names(df)[!vapply(df, is.numeric, logical(1))]
  if (length(other)) out$text <- finding("info",
    sprintf("%d column%s not numeric", length(other), plural(length(other), " is", "s are")),
    sprintf("%s. Useful for comparing groups, but not as questionnaire items.", shown(other)))

  # With a few short items many people give identical answers by chance, so only a wide
  # dataset makes an exact copy suspicious.
  hint <- longitudinal_hint(df)
  if (!is.null(hint)) out$longitudinal <- finding("info",
    if (hint == "diary") "This looks like diary data: many measurements per person" else "This looks like panel data: the same measures at several waves",
    "Change over time has the models for it. The Scales and CFA pages treat every column as a separate question.",
    "Open Change over time in the menu.")
  copies <- if (ncol(df) >= 8 && is.null(hint)) sum(duplicated(df)) else 0
  if (copies > 0) out$duplicates <- finding("attention",
    sprintf("%d row%s an exact copy of another", copies, plural(copies, " is", "s are")),
    "With this many columns that is unlikely to be chance. The same person may have been exported twice.",
    "Check the original file before going on.")
  out
}

# ── Which settings suit this data? ────────────────────────────────────────────

recommend_settings <- function(df, ordinal_cols, latent_vars) {
  items <- intersect(unlist(latent_vars, use.names = FALSE), names(df))
  if (is.null(df) || !length(items)) return(NULL)
  ordinal <- intersect(items, ordinal_cols)
  if (length(ordinal)) {
    many <- all(vapply(df[ordinal], function(x) length(unique(x[!is.na(x)])) >= 5, logical(1)))
    return(list(estimator = "WLSMV", missing = "pairwise",
      reason = sprintf(paste("%d of your %d items have a few ordered answer options, like 1 to 5. WLSMV treats them as",
                             "ordered categories instead of assuming equal gaps between the options."), length(ordinal), length(items)),
      alternative = if (many) paste("They all have five or more options, so treating them as continuous with MLR is also defensible.",
                                    "To do that, set their level to Continuous on the Data page first."),
      refs = c("flora_curran", if (many) "rhemtulla")))
  }
  any_missing <- anyNA(df[items])
  list(estimator = "MLR", missing = if (any_missing) "fiml" else "listwise",
    reason = paste("Your items are continuous. MLR keeps its standard errors honest when answers are not perfectly bell-shaped.",
      if (any_missing) "Some answers are missing, and FIML uses everyone's available answers instead of dropping people."
      else "Nothing is missing, so listwise deletion drops nobody."),
    alternative = NULL, refs = if (any_missing) "enders" else "rosseel")
}

# Combinations that fail or mislead, caught before the user presses Fit. NULL when fine.
settings_conflict <- function(estimator, missing, df, ordinal_cols, latent_vars) {
  items <- intersect(unlist(latent_vars, use.names = FALSE), names(df))
  if (!length(items) || is.null(estimator) || is.null(missing)) return(NULL)
  ordinal <- length(intersect(items, ordinal_cols)) > 0
  likelihood <- estimator %in% c("ML", "MLR")
  if (likelihood && ordinal)
    return(finding("attention", sprintf("%s cannot be used while items are marked as ordinal", estimator),
      "The model will not run like this.", "Choose WLSMV, or mark the items as Continuous on the Data page."))
  if (identical(missing, "fiml") && !likelihood)
    return(finding("attention", sprintf("FIML does not work with %s", estimator),
      "The model will not run like this.", "Choose pairwise deletion, or switch to MLR if your items are continuous."))
  if (identical(estimator, "MLR") && identical(missing, "pairwise") && anyNA(df[items]))
    return(finding("attention", "MLR cannot use pairwise deletion when answers are missing",
      "The model will not run like this.", "Choose FIML, which keeps everyone's available answers."))
  if (!likelihood && !ordinal)
    return(finding("info", sprintf("%s is meant for ordinal items, and yours are all continuous", estimator),
      "It will run, but MLR makes better use of continuous answers."))
  NULL
}

# ── Reading the results ───────────────────────────────────────────────────────

# Plain-language reading of the fit indices: a headline, what backs it up, what to do.
explain_fit <- function(fi, n = NA) {
  status <- evaluate_fit(fi)
  num <- function(x) sprintf("%.3f", x)
  known <- function(x) !is.null(x) && !is.na(x)
  if (status == "NOT CONVERGED") return(list(status = status,
    headline = "The model did not settle on an answer.",
    points = "Nothing from this run can be interpreted.",
    action = "Try a simpler model: fit each factor alone, and look for items that barely correlate with the rest."))
  if (status == "SATURATED") return(list(status = status,
    headline = "This model's fit cannot be tested.",
    points = paste("It estimates as many numbers as the data provide (0 degrees of freedom), so it fits perfectly whatever the data look like.",
                   "One factor with three items is always like this."),
    action = "Read the loadings, but do not report this as good fit. The joint model has more information, so fit can be tested there."))
  points <- character(0)
  if (known(fi$cfi)) points <- c(points, sprintf(
    "CFI %s: compared with a model where nothing is related, yours is %s.", num(fi$cfi),
    if (fi$cfi >= FIT_THRESHOLDS$cfi_good) "a large improvement (.95 or more is the usual target)"
    else if (fi$cfi >= FIT_THRESHOLDS$cfi_acceptable) "a fair improvement (.90 to .95)" else "not enough of an improvement (below .90)"))
  if (known(fi$rmsea)) points <- c(points, sprintf(
    "RMSEA %s: the misfit per degree of freedom is %s.", num(fi$rmsea),
    if (fi$rmsea <= FIT_THRESHOLDS$rmsea_good) "small (.06 or less)"
    else if (fi$rmsea <= FIT_THRESHOLDS$rmsea_acceptable) "moderate (.06 to .08)" else "large (above .08)"))
  if (known(fi$srmr) && identical(fi$srmr_label %||% "SRMR", "SRMR")) points <- c(points, sprintf(
    "SRMR %s: the correlations your model predicts are off by about this much on average, which is %s.", num(fi$srmr),
    if (fi$srmr <= FIT_THRESHOLDS$srmr_good) "small (.08 or less)"
    else if (fi$srmr <= FIT_THRESHOLDS$srmr_acceptable) "borderline (.08 to .10)" else "large (above .10)"))
  if (known(fi$pvalue) && fi$pvalue < .05) points <- c(points, paste(
    "The chi-square test is significant, so the fit is not exact.",
    if (isTRUE(n >= 200)) "With a sample this size, that happens for small, unimportant differences too."
    else "Report it alongside the indices above."))
  if (known(fi$df) && fi$df <= 5 && known(fi$rmsea) && known(fi$cfi) &&
      fi$rmsea > FIT_THRESHOLDS$rmsea_acceptable && fi$cfi >= FIT_THRESHOLDS$cfi_good)
    points <- c(points, sprintf(
      "RMSEA disagrees with CFI here. With only %d degrees of freedom RMSEA is very imprecise, so look at its interval before worrying.",
      as.integer(fi$df)))
  list(status = status,
    headline = switch(status,
      GOOD = "The model reproduces your data well.",
      ACCEPTABLE = "The model is a reasonable approximation of your data.",
      "The model misses important patterns in your data."),
    points = points,
    action = switch(status,
      GOOD = "Good fit does not prove the model is right, because other models could fit equally well. Go on to the estimates.",
      ACCEPTABLE = "Read the estimates, and say which indices fell short when you report it.",
      "Do not interpret the estimates yet. Look for weak items and for factors that overlap. Change the model only for reasons you can defend."))
}

# Problems in a fitted measurement model that fit indices do not show.
explain_measurement <- function(fit, labels = NULL) {
  p <- safe_estimates(fit)
  lv <- lavaan::lavNames(fit, "lv")
  load <- p[p$op == "=~" & !is.na(p$std.all), ]
  if (!nrow(load)) return(list())
  item <- function(x) display_variable_labels(x, labels)
  describe <- function(d) paste0(item(d$rhs), " (", sprintf("%.2f", d$std.all), ")", collapse = ", ")
  out <- list()

  impossible <- load[abs(load$std.all) > 1, ]
  neg_var <- p[p$op == "~~" & p$lhs == p$rhs & !is.na(p$est) & p$est < 0, ]
  if (nrow(impossible) || nrow(neg_var)) out$heywood <- finding("attention",
    "Some estimates are impossible values",
    paste(c(if (nrow(impossible)) sprintf("Standardised loading above 1: %s.", describe(impossible)),
            if (nrow(neg_var)) sprintf("Negative variance: %s.", paste(item(neg_var$lhs), collapse = ", "))), collapse = " "),
    "Do not interpret this model. Common causes are a small sample, too few items per factor, or two items that are nearly the same.")

  # All-negative loadings only mean the factor points the other way; a mix is the problem.
  mixed <- load[load$std.all < 0 & load$lhs %in% load$lhs[load$std.all > 0], ]
  if (nrow(mixed)) out$negative <- finding("attention", "Some items point the opposite way to the rest of their scale",
    paste0(describe(mixed), "."), "They are probably worded in reverse. Reverse-code them on the Scales page, then refit.")

  weak <- load[abs(load$std.all) < .40, ]
  if (nrow(weak)) out$weak <- finding("attention",
    if (nrow(weak) == 1) "1 item is weakly related to its factor" else sprintf("%d items are weakly related to their factors", nrow(weak)),
    paste0(describe(weak), ". A loading below .40 means the item mostly measures something else."),
    "Reread the item's wording. Drop it only if its content supports that and the factor keeps at least three items.")
  else out$loadings <- finding("ok", "Every item is clearly related to its factor",
    sprintf("Standardised loadings run from %.2f to %.2f.", min(abs(load$std.all)), max(abs(load$std.all))))

  high <- p[p$op == "~~" & p$lhs != p$rhs & p$lhs %in% lv & p$rhs %in% lv & !is.na(p$std.all) & abs(p$std.all) >= .85, ]
  if (nrow(high)) out$overlap <- finding("attention", "Some factors are almost the same thing",
    paste0(paste0(high$lhs, " and ", high$rhs, " correlate ", sprintf("%.2f", high$std.all), collapse = "; "), "."),
    "Ask whether they are really different constructs. The Dimensionality tab compares keeping them apart with merging them.",
    "henseler")
  out
}

explain_paths <- function(fit, max_paths = 8) {
  p <- safe_estimates(fit)
  p <- p[p$op == "~" & !is.na(p$std.all), ]
  if (!nrow(p)) return(list())
  p <- p[order(-abs(p$std.all)), ]
  out <- lapply(seq_len(min(nrow(p), max_paths)), function(i) {
    row <- p[i, ]
    pv <- if (is.na(row$pvalue)) "p not available" else if (row$pvalue < .001) "p < .001" else sprintf("p = %.3f", row$pvalue)
    arrow <- sprintf("%s \u2192 %s", row$rhs, row$lhs)
    if (is.na(row$pvalue) || row$pvalue >= .05) return(finding("info",
      sprintf("%s: no clear effect (\u03b2 = %.2f, %s)", arrow, row$std.all, pv),
      "The data are compatible with no effect. That is not evidence that there is none: the sample may be too small to tell.", tag = "Unclear"))
    up <- row$std.all > 0
    finding("ok", sprintf("%s: %s (\u03b2 = %.2f, %s)", arrow,
                          if (up) "higher goes with higher" else "higher goes with lower", row$std.all, pv),
      sprintf("Someone one standard deviation higher on %s is predicted to be %.2f SD %s on %s%s.",
              row$rhs, abs(row$std.all), if (up) "higher" else "lower", row$lhs,
              if (sum(p$lhs == row$lhs) > 1) ", comparing people who are alike on its other predictors" else ""), tag = "Clear")
  })
  if (nrow(p) > max_paths) out <- c(out, list(finding("info",
    sprintf("The %d weakest paths are in the table only", nrow(p) - max_paths))))
  loose <- unconnected_factors(fit)
  if (length(loose)) out <- c(out, list(finding("attention",
    sprintf("%s %s not connected to anything", paste(loose, collapse = " and "), if (length(loose) == 1) "is" else "are"),
    "The model then assumes it has no link of its own with the outcomes, which can distort the other paths.",
    "Add a path or a correlation for it, or leave its scale out of the measurement model.")))
  r2 <- tryCatch(lavaan::lavInspect(fit, "rsquare"), error = function(e) NULL)
  r2 <- r2[intersect(names(r2), unique(p$lhs))]
  if (length(r2)) out <- c(out, list(finding("info", "How much is explained",
    paste0("Share of variation accounted for by its predictors: ",
           paste(sprintf("%s %.0f%%", names(r2), 100 * r2), collapse = ", "), "."))))
  c(out, list(finding("info", "The arrows are your hypothesis, not a result",
    "If everyone was measured once, the data cannot tell you which way an effect runs.", refs = "maxwell")))
}

# Factors that take part in no regression, although others are predicted.
unconnected_factors <- function(fit) {
  p <- lavaan::parTable(fit)
  lv <- lavaan::lavNames(fit, "lv")
  outcomes <- unique(p$lhs[p$op == "~"])
  if (!length(outcomes)) return(character(0))
  higher <- p[p$op == "=~" & p$rhs %in% lv, ]
  linked <- p$op == "~~" & p$lhs != p$rhs & (p$lhs %in% outcomes | p$rhs %in% outcomes)
  setdiff(lv, c(p$lhs[p$op == "~"], p$rhs[p$op == "~"], higher$lhs, higher$rhs, p$lhs[linked], p$rhs[linked]))
}

# "ind1", "ind2_1" and "ind_serial3" in words, from the chains they were built from.
effect_name <- function(effect, med_paths) {
  number <- as.integer(regmatches(effect, regexpr("[0-9]+", effect)))
  if (!length(number) || number > length(med_paths)) return(effect)
  chain <- med_paths[[number]]
  arrow <- function(...) paste(..., sep = " \u2192 ")
  switch(chain$type %||% "simple",
    simple = arrow(chain$x, chain$m, chain$y),
    serial = arrow(chain$x, chain$m1, chain$m2, chain$y),
    parallel = {
      j <- suppressWarnings(as.integer(sub(".*_", "", effect)))
      if (grepl("^ind[0-9]+_[0-9]+$", effect) && j <= length(chain$ms)) arrow(chain$x, chain$ms[j], chain$y)
      else sprintf("%s (all mediators together)", arrow(chain$x, chain$y))
    }, effect)
}

explain_mediation <- function(result, med_paths = list()) {
  tbl <- result$table
  if (is.null(tbl) || !nrow(tbl)) return(list())
  ind <- tbl[grepl("^(ind|total_ind)", tbl$Effect), ]
  out <- lapply(seq_len(nrow(ind)), function(i) {
    name <- effect_name(ind$Effect[i], med_paths)
    ci <- suppressWarnings(as.numeric(strsplit(gsub("\\[|\\]", "", ind$`95% CI`[i]), ",")[[1]]))
    if (length(ci) != 2 || anyNA(ci)) return(finding("attention", sprintf("%s: no confidence interval", name),
      "The interval could not be computed, so this effect cannot be judged."))
    clear <- ci[1] > 0 || ci[2] < 0
    finding(if (clear) "ok" else "info",
      sprintf("%s: %s", name, if (clear) "there is evidence of an indirect effect" else "an indirect effect is not established"),
      sprintf("Estimate %.3f, 95%% interval %s. The interval %s zero.", ind$Estimate[i], ind$`95% CI`[i],
              if (clear) "leaves out" else "includes"), tag = if (clear) "Clear" else "Unclear")
  })
  if (length(result$left_out)) out <- c(out, list(finding("info",
    sprintf("%s %s not in this model", paste(result$left_out, collapse = " and "), if (length(result$left_out) == 1) "is" else "are"),
    "Only the constructs in your chains are. The numbers can differ from the Paths tab, where other predictors are taken into account.")))
  if (isTRUE(result$use_bootstrap) && isTRUE(result$n_bootstrap < 1000)) out <- c(out, list(finding("attention",
    sprintf("%d bootstrap samples is a quick look, not a final result", as.integer(result$n_bootstrap)),
    "The ends of the interval will move if you run it again.", "Run 5,000 samples for the version you report.", "preacher")))
  if (isFALSE(result$use_bootstrap)) out <- c(out, list(finding("info", "These intervals assume a symmetric distribution",
    "Indirect effects are usually skewed. Bootstrap intervals do not need that assumption.", refs = "preacher")))
  c(out, list(finding("info", "Mediation is a claim about order in time",
    "Data from one occasion can show a pattern consistent with mediation. They cannot show that it happened.", refs = "maxwell")))
}

# The headline of a latent moderation: is there an interaction, and how big is it?
explain_interaction <- function(result) {
  params <- tryCatch(extract_modsem_params(result$fit), error = function(e) NULL)
  if (is.null(params)) return(list())
  row <- params[params$lhs == result$y & params$op == "~" & params$rhs %in% interaction_terms(result$x, result$z), ]
  if (!nrow(row)) return(list(finding("attention", "The interaction could not be found in the results",
    "Open the full output below to look for it.")))
  row <- row[1, ]
  std <- if (!is.null(row$std.all) && !is.na(row$std.all)) sprintf(" (standardised %.2f)", row$std.all) else ""
  pv <- row$pvalue %||% NA
  p_text <- if (is.na(pv)) "p not available" else if (pv < .001) "p < .001" else sprintf("p = %.3f", pv)
  clear <- !is.na(pv) && pv < .05
  list(finding(if (clear) "ok" else "info",
    sprintf("%s %s the effect of %s on %s", result$z, if (clear) "changes" else "does not clearly change", result$x, result$y),
    sprintf("Interaction estimate %.3f%s, %s.", row$est, std, p_text),
    if (clear) "Use the simple slopes below to say how the effect differs." else
      "The data are compatible with one effect for everyone. That is not evidence of no moderation: interactions need large samples.",
    refs = "klein", tag = if (clear) "Clear" else "Unclear"))
}

explain_slopes <- function(slopes) {
  if (is.null(slopes$slope_low)) return(list())
  line <- function(level, est, pv) sprintf("%s %s: %.2f%s", level, slopes$z_var, est,
    if (is.na(pv)) "" else if (pv < .05) " (clear effect)" else " (no clear effect)")
  flips <- sign(slopes$slope_high) != sign(slopes$slope_low)
  stronger <- abs(slopes$slope_high) > abs(slopes$slope_low)
  out <- list(finding("info", sprintf("The estimated effect of %s on %s %s as %s goes up", slopes$x_var, slopes$y_var,
      if (flips) "changes direction" else if (stronger) "gets stronger" else "gets weaker", slopes$z_var),
    paste0(line("At low", slopes$slope_low, slopes$p_low), "; ", line("at high", slopes$slope_high, slopes$p_high), "."),
    "Call this difference real only if the difference test is significant. One slope being significant and the other not is not enough."))
  if (is.na(slopes$se_low)) out <- c(out, list(finding("attention", "No standard errors for these slopes",
    "Their sizes can be read, but whether they differ from zero cannot.",
    "Use a product-indicator method such as Double Mean-Centering if you need the tests.")))
  out
}
