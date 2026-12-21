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
      reason = sprintf("%d of %d indicators are ordinal: DWLS on polychoric correlations with a mean-and-variance adjusted test.", length(ordinal), length(items)),
      plain = "Answers like 1 to 5 are treated as ordered categories instead of assuming equal gaps between the options.",
      alternative = if (many) "All have five or more categories, so MLR treating them as continuous is also defensible (set them to Continuous on the Data page).",
      refs = c("muthen_1984", "flora_curran", if (many) "rhemtulla")))
  }
  any_missing <- anyNA(df[items])
  list(estimator = "MLR", missing = if (any_missing) "fiml" else "listwise",
    reason = paste("Continuous indicators: ML with Huber-White standard errors and a Yuan-Bentler scaled test.",
      if (any_missing) "FIML under MAR for the missing values." else "No missing values, so listwise deletion loses no cases."),
    plain = "Robust standard errors stay trustworthy when answers are not bell-shaped.",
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

# Problems in a fitted measurement model that global fit does not show.
explain_measurement <- function(fit, labels = NULL) {
  p <- safe_estimates(fit)
  lv <- lavaan::lavNames(fit, "lv")
  load <- p[p$op == "=~" & !is.na(p$std.all), ]
  if (!nrow(load)) return(list())
  item <- function(x) display_variable_labels(x, labels)
  describe <- function(d) paste0(item(d$rhs), " (", num0(d$std.all, 2), ")", collapse = ", ")
  out <- list()

  impossible <- load[abs(load$std.all) > 1, ]
  neg_var <- p[p$op == "~~" & p$lhs == p$rhs & !is.na(p$est) & p$est < 0, ]
  if (nrow(impossible) || nrow(neg_var)) out$heywood <- finding("attention", "Improper solution (Heywood case)",
    paste(c(if (nrow(impossible)) sprintf("|\u03bb_std| > 1: %s.", describe(impossible)),
            if (nrow(neg_var)) sprintf("Negative variance: %s.", paste(item(neg_var$lhs), collapse = ", "))), collapse = " "),
    "Do not interpret. Typical causes: small N, two-indicator factors, near-redundant items.",
    plain = "Some estimates are impossible values, so the model is not trustworthy as it stands.")

  mixed <- load[load$std.all < 0 & load$lhs %in% load$lhs[load$std.all > 0], ]
  if (nrow(mixed)) out$negative <- finding("attention", "Negative loadings within a positively keyed factor",
    paste0(describe(mixed), "."), "Likely reverse-keyed items: recode them on the Scales page and refit.",
    plain = "These items point the opposite way to the rest of their scale.")

  weak <- load[abs(load$std.all) < .40, ]
  if (nrow(weak)) out$weak <- finding("attention", sprintf("Low standardised loadings (|\u03bb| < .40): %d", nrow(weak)),
    paste0(describe(weak), "."),
    "Check item content; remove only on substantive grounds and keep three or more indicators per factor.",
    plain = "These items are only weakly related to their factor: they mostly measure something else.")
  else out$loadings <- finding("ok", sprintf("Standardised loadings %s to %s", num0(min(abs(load$std.all)), 2), num0(max(abs(load$std.all)), 2)),
    plain = "Every item is clearly related to its factor.")

  high <- p[p$op == "~~" & p$lhs != p$rhs & p$lhs %in% lv & p$rhs %in% lv & !is.na(p$std.all) & abs(p$std.all) >= .85, ]
  if (nrow(high)) out$overlap <- finding("attention", "Factor correlations \u2265 .85 (discriminant validity)",
    paste0(paste0("\u03c8(", high$lhs, ", ", high$rhs, ") = ", num0(high$std.all, 2), collapse = "; "), "."),
    "See the HTMT ratios below, or compare a model with the factors merged (Dimensionality tab).", c("henseler", "fornell"),
    plain = "These constructs are almost the same thing in your data.")
  out
}

explain_paths <- function(fit, max_paths = 8) {
  p <- tryCatch(lavaan::parameterEstimates(fit, standardized = TRUE), error = function(e) safe_estimates(fit))
  p <- p[p$op == "~" & !is.na(p$std.all), ]
  if (!nrow(p)) return(list())
  p <- p[order(-abs(p$std.all)), ]
  out <- lapply(seq_len(min(nrow(p), max_paths)), function(i) {
    row <- p[i, ]
    sig <- !is.na(row$pvalue) && row$pvalue < .05
    others <- sum(p$lhs == row$lhs) > 1
    finding(if (sig) "ok" else "info",
      sprintf("%s \u2192 %s: \u03b2 = %s, %s", row$rhs, row$lhs, num0(row$std.all, 2), pval(row$pvalue)),
      sprintf("b = %s, SE = %s%s", num(row$est, 3), num(row$se, 3),
              if (!is.null(row$ci.lower) && !is.na(row$ci.lower)) paste0(", 95% CI ", ci(row$ci.lower, row$ci.upper, 3)) else ""),
      plain = if (sig) sprintf("Someone one standard deviation higher on %s is predicted to be %s SD %s on %s%s.", row$rhs,
                               num0(abs(row$std.all), 2), if (row$std.all > 0) "higher" else "lower", row$lhs,
                               if (others) ", holding its other predictors constant" else "")
              else "Not distinguishable from zero in this sample. That is not evidence of no effect.",
      tag = if (sig) "Sig." else "n.s.")
  })
  if (nrow(p) > max_paths) out <- c(out, list(finding("info", sprintf("%d further paths in the table", nrow(p) - max_paths))))
  loose <- unconnected_factors(fit)
  if (length(loose)) out <- c(out, list(finding("attention", sprintf("Factor without structural paths: %s", paste(loose, collapse = ", ")),
    "It enters only through its covariances with exogenous factors, which constrains its relation to the outcomes to run through the predictors.",
    "Add a path or covariance, or drop it from the measurement model.",
    plain = "This construct is in the model but connected to nothing, which can distort the other paths.")))
  r2 <- tryCatch(lavaan::lavInspect(fit, "rsquare"), error = function(e) NULL)
  r2 <- r2[intersect(names(r2), unique(p$lhs))]
  if (length(r2)) out <- c(out, list(finding("info", paste0("R\u00b2: ", paste(sprintf("%s = %s", names(r2), num0(r2, 2)), collapse = ", ")),
    plain = "The share of each outcome's variation that its predictors account for.")))
  c(out, list(finding("info", "Directionality is assumed, not tested",
    "With cross-sectional data the direction of each path is a specification choice.", refs = "maxwell",
    plain = "If everyone was measured once, the data cannot tell you which way an effect runs.")))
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

# "ind1", "ind2_1" and "ind_serial3" as the chains they were built from.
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
      else sprintf("%s (total indirect)", arrow(chain$x, chain$y))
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

# The interaction term of a latent moderation.
explain_interaction <- function(result) {
  params <- tryCatch(extract_modsem_params(result$fit), error = function(e) NULL)
  if (is.null(params)) return(list())
  row <- params[params$lhs == result$y & params$op == "~" & params$rhs %in% interaction_terms(result$x, result$z), ]
  if (!nrow(row)) return(list(finding("attention", "Interaction term not found in the estimates",
    "See the full modsem output.")))
  row <- row[1, ]
  sig <- !is.na(row$pvalue %||% NA) && row$pvalue < .05
  std_tab <- tryCatch(modsem::standardized_estimates(result$fit), error = function(e) NULL)
  std_est <- if (is.data.frame(std_tab)) std_tab$est[std_tab$lhs == result$y & std_tab$op == "~" & std_tab$rhs %in% interaction_terms(result$x, result$z)] else numeric(0)
  std <- if (length(std_est)) paste0(", standardised ", num0(std_est[1], 2)) else ""
  list(finding(if (sig) "ok" else "info",
    sprintf("%s \u00d7 %s \u2192 %s: %s = %s%s, %s", result$x, result$z, result$y, "\u03b3", num(row$est, 3), std, pval(row$pvalue %||% NA)),
    if (!is.null(row$se) && !is.na(row$se)) sprintf("SE = %s, method %s", num(row$se, 3), toupper(result$method %||% "")),
    if (sig) "Probe with simple slopes and the Johnson-Neyman interval." else NULL, refs = "klein",
    plain = if (sig) sprintf("%s changes the effect of %s on %s.", result$z, result$x, result$y)
            else "There is no clear sign that the effect depends on the moderator; interactions need large samples.",
    tag = if (sig) "Sig." else "n.s."))
}

explain_slopes <- function(slopes) {
  if (is.null(slopes$slope_low)) return(list())
  part <- function(level, est, se, pv) sprintf("%s: b = %s%s, %s", level, num(est, 3),
    if (is.null(se) || is.na(se)) "" else paste0(", SE = ", num(se, 3)), pval(pv %||% NA))
  flips <- sign(slopes$slope_high) != sign(slopes$slope_low)
  stronger <- abs(slopes$slope_high) > abs(slopes$slope_low)
  out <- list(finding("info", sprintf("Simple slopes of %s on %s at %s \u00b1 1 SD", slopes$x_var, slopes$y_var, slopes$z_var),
    paste0(part("\u22121 SD", slopes$slope_low, slopes$se_low, slopes$p_low), "; ", part("+1 SD", slopes$slope_high, slopes$se_high, slopes$p_high), "."),
    "Base inference on the interaction term or the slope difference test, not on which slope is significant.", c("bauer_curran", "preacher_probing"),
    plain = sprintf("The effect %s as %s goes up.", if (flips) "changes direction" else if (stronger) "gets stronger" else "gets weaker", slopes$z_var)))
  if (is.null(slopes$se_low) || is.na(slopes$se_low)) out <- c(out, list(finding("attention", "No standard errors for the conditional slopes",
    "The covariance matrix of the DA estimator is not available here.", "Use a product-indicator method (e.g. double mean-centring) for tests.")))
  out
}

# Heterotrait-monotrait ratios of the measurement model (Henseler et al., 2015), from the first-order
# factor definitions. Ordinal indicators use polychoric correlations. NULL with fewer than two factors.
htmt_matrix <- function(df, latent_vars, ordinal_cols = character(0)) {
  if (length(latent_vars) < 2) return(NULL)
  items <- unlist(latent_vars, use.names = FALSE)
  model <- build_model_string(latent_vars)
  ordered <- intersect(items, ordinal_cols)
  out <- tryCatch(suppressWarnings(semTools::htmt(model, data = df[items], ordered = if (length(ordered)) ordered else NULL,
                                                  missing = "listwise")), error = function(e) NULL)
  if (is.null(out)) return(NULL)
  # semTools abbreviates the names; the order is that of the model.
  out <- matrix(as.numeric(unclass(out)), nrow(out), dimnames = list(names(latent_vars), names(latent_vars)))
  out[upper.tri(out, diag = TRUE)] <- NA
  out
}

explain_htmt <- function(m) {
  if (is.null(m)) return(list())
  pairs <- which(!is.na(m), arr.ind = TRUE)
  high <- pairs[m[pairs] >= .85, , drop = FALSE]
  if (!nrow(high)) return(list(finding("ok", sprintf("All HTMT ratios below .85 (maximum %s)", num0(max(m, na.rm = TRUE), 2)),
    refs = "henseler", plain = "Each pair of constructs is clearly distinct.")))
  list(finding(if (any(m[high] >= .90)) "attention" else "info",
    paste0("HTMT \u2265 .85: ", paste(sprintf("%s\u2013%s %s", rownames(m)[high[, 1]], colnames(m)[high[, 2]], num0(m[high], 2)), collapse = ", ")),
    "Above .85 (strict) or .90 (lenient), discriminant validity is in doubt.", refs = "henseler",
    plain = "These constructs may not be measured as distinct things."))
}

.and_items <- function(x) if (length(x) <= 1) x else paste(paste(utils::head(x, -1), collapse = ", "), "and", utils::tail(x, 1))

# ── Partial invariance ────────────────────────────────────────────────────────
# Univariate score tests for the equality constraints of a failed invariance level
# (lavaan::lavTestScore), translated from lavaan's internal labels to parameters and items.
# Items are ranked by their largest score statistic; p-values are Holm-adjusted across all
# constraints. Constraints should then be freed one at a time, refitting in between
# (Byrne, Shavelson & Muthen, 1989).
partial_invariance_candidates <- function(fit) {
  if (!is_lav(fit)) return(NULL)
  score <- tryCatch(suppressWarnings(lavaan::lavTestScore(fit))$uni, error = function(e) NULL)
  if (is.null(score) || !nrow(score)) return(NULL)
  pt <- lavaan::parTable(fit)
  first <- pt[match(score$lhs, pt$plabel), ]
  describe <- function(op, lhs, rhs) switch(op,
    "=~" = sprintf("loading of %s on %s", rhs, lhs),
    "|"  = sprintf("threshold %s of %s", rhs, lhs),
    "~1" = sprintf("intercept of %s", lhs),
    "~~" = if (lhs == rhs) sprintf("residual variance of %s", lhs) else sprintf("covariance of %s and %s", lhs, rhs),
    paste(lhs, op, rhs))
  out <- data.frame(
    Parameter = mapply(describe, first$op, first$lhs, first$rhs, USE.NAMES = FALSE),
    Item = ifelse(first$op == "=~", first$rhs, first$lhs),
    Type = c("=~" = "Loading", "|" = "Threshold", "~1" = "Intercept", "~~" = "Residual")[first$op],
    X2 = score$X2, df = score$df, p = score$p.value, stringsAsFactors = FALSE)
  out$p_holm <- stats::p.adjust(out$p, "holm")
  out[order(-out$X2), ]
}

explain_partial_invariance <- function(candidates, level) {
  if (is.null(candidates) || !nrow(candidates)) return(list())
  flagged <- candidates[candidates$p_holm < .05, ]
  if (!nrow(flagged)) return(list(finding("info", sprintf("No single %s constraint stands out (all Holm-adjusted p \u2265 .05)", tolower(level)),
    "The misfit is spread across items rather than located in a few.", refs = "byrne_partial")))
  # Items ranked by their largest score statistic. Misfit from a few non-invariant items spreads
  # to the constraints of the others, so only the leaders are named.
  by_item <- sort(tapply(flagged$X2, flagged$Item, max), decreasing = TRUE)
  leaders <- names(by_item)[by_item >= by_item[1] / 2]
  top <- flagged[1, ]
  list(finding("attention", sprintf("Largest score tests at the %s step: %s", tolower(level), .and_items(utils::head(leaders, 3))),
    sprintf("Largest: %s, \u03c7\u00b2(%d) = %s, Holm-adjusted %s. %d constraint%s on %d item%s flagged in total; misfit from a few items spreads to the constraints of others.",
            top$Parameter, as.integer(top$df), num(top$X2), pval(top$p_holm), nrow(flagged), if (nrow(flagged) == 1) "" else "s",
            length(by_item), if (length(by_item) == 1) "" else "s"),
    sprintf("Free the %s parameters of %s (lavaan group.partial), refit, and re-examine before freeing more; keep a majority of items invariant.",
            tolower(top$Type), top$Item),
    refs = c("byrne_partial", "putnick"),
    plain = sprintf("%s seems to work differently in the groups; the others may still allow a fair comparison.", top$Item)))
}
