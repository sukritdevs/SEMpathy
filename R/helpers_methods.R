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

# The version as the package states it ("0.6-21"), not packageVersion()'s "0.6.21".
.pkg_version <- function(pkg) if (requireNamespace(pkg, quietly = TRUE)) utils::packageDescription(pkg, fields = "Version") else NA_character_

methods_sections <- function(rv) {
  out <- list()
  add <- function(heading, ...) out[[length(out) + 1]] <<- list(heading = heading, sentences = c(...))
  used <- function(pkg) !is.na(.pkg_version(pkg))
  flags <- app_flags(rv)

  # Software
  pkgs <- c(sprintf("lavaan %s {rosseel}", .pkg_version("lavaan")),
            if (flags$has_reliability || flags$has_cfa) sprintf("semTools %s", .pkg_version("semTools")),
            if (flags$has_modsem || flags$has_multipath) sprintf("modsem %s {slupphaug}", .pkg_version("modsem")),
            if (!is.null(rv$panel_net) || !is.null(rv$latent_network)) sprintf("psychonetrics %s", .pkg_version("psychonetrics")),
            if (!is.null(rv$dsem_result)) sprintf("mlts %s", .pkg_version("mlts")))
  add("Software", sprintf("Analyses were conducted in R %s.%s with %s, through SEMpathy %s {sempathy}.", R.version$major, R.version$minor,
                          .and_list(pkgs[!is.na(pkgs)]), reference_records()[["sempathy"]]$version %||% ""))

  # Sample size planning
  pr <- rv$power_rmsea; pp <- rv$power_params
  if (!is.null(pr) || !is.null(pp)) add("Sample Size Planning",
    if (!is.null(pr)) sprintf("An RMSEA-based power analysis {maccallum_power} for the test of %s (df = %d, RMSEA = %s under the null hypothesis and %s under the alternative, \u03b1 = %s) %s.",
      c(exact = "exact fit", close = "close fit", not_close = "not-close fit")[[pr$test]], pr$df, num0(pr$rmsea0, 2), num0(pr$rmsea1, 2), num0(pr$alpha, 2),
      if (pr$find == "n") sprintf("indicated that N = %s gives power of %s", format(pr$n, big.mark = ","), num0(pr$power, 2))
      else sprintf("gave power of %s at N = %s", num0(pr$power, 2), format(pr$n, big.mark = ","))),
    if (!is.null(pp) && pp$method == "analytic") sprintf("Power to detect %s was computed from the likelihood-ratio test of each parameter against zero {satorra_saris} with semPower {moshagen_bader} (\u03b1 = %s); %s.",
      .and_list(vapply(pp$rows, `[[`, "", "param")), num0(pp$alpha, 2),
      if (is.null(pp$n)) sprintf("N = %s gives power of at least %s for each", format(max(vapply(pp$rows, function(x) as.numeric(x$n), 0)), big.mark = ","), num0(pp$target, 2))
      else sprintf("at N = %s, power was %s", format(pp$n, big.mark = ","), .and_list(vapply(pp$rows, function(x) num0(x$power, 2), "")))),
    if (!is.null(pp) && pp$method == "montecarlo") sprintf("A Monte Carlo power analysis {muthen_mc} with %s replications at each of N = %s (%s) %s.",
      format(pp$reps, big.mark = ","), .and_list(format(pp$ns, big.mark = ",")), power_conditions_text(pp$cond %||% power_data_conditions()),
      if (is.na(pp$required)) sprintf("did not reach power of %s for %s at any of these sizes", num0(pp$target, 2), .and_list(pp$ids))
      else sprintf("showed that N = %s gives power of at least %s for %s", format(pp$required, big.mark = ","), num0(pp$target, 2), .and_list(pp$ids))),
    if (!is.null(pp) && pp$method == "montecarlo" && !is.null(pp$mc$coverage))
      "Parameter and standard-error bias (within 5%) and the coverage of the 95% confidence intervals (.90 to .98) were checked at each sample size {muthen_mc; wolf}.",
    if (!is.null(pp) && pp$method == "montecarlo" && !is.null(pp$second))
      sprintf("The smallest adequate sample size was simulated again with a different seed {muthen_mc}; the result %s.", if (isTRUE(pp$second$holds)) "held" else "did not hold"))

  # Sample and missing data
  if (flags$has_data) {
    n_people <- if (identical(rv$lon$shape, "diary")) length(unique(rv$df[[rv$lon$id]])) else nrow(rv$df)
    items <- intersect(unlist(rv$latent_vars, use.names = FALSE), names(rv$df))
    scope <- if (length(items)) rv$df[items] else rv$df
    miss <- 100 * mean(is.na(scope))
    add("Sample and Missing Data",
      if (identical(rv$lon$shape, "diary")) sprintf("The data comprised %s observations from %d participants (median %s occasions per participant).",
          format(nrow(rv$df), big.mark = ","), n_people, format(stats::median(table(rv$df[[rv$lon$id]]))))
      else sprintf("The analytic sample comprised N = %s participants.", format(n_people, big.mark = ",")),
      sprintf("Of all values, %.1f%% were missing.", miss),
      # Jackson, Gillaspy & Purc-Stephenson (2009): report the univariate distributions screened.
      { nr <- rv$normality_result
        if (is.data.frame(nr) && nrow(nr) && any(is.finite(nr$Skewness)))
          sprintf("Univariate skewness of the %s screened variables ranged from %s to %s and excess kurtosis from %s to %s.",
                  .count_word(nrow(nr)), num(min(nr$Skewness, na.rm = TRUE), 2), num(max(nr$Skewness, na.rm = TRUE), 2),
                  num(min(nr$Kurtosis, na.rm = TRUE), 2), num(max(nr$Kurtosis, na.rm = TRUE), 2)) })
  }

  # Exploratory factor analysis
  if (flags$has_efa) {
    e <- rv$efa_result; f <- e$fit
    holdout <- any(vapply(rv$decision_log %||% list(), function(x) identical(x$decision, "Hold-out half for the CFA"), NA))
    add("Exploratory Factor Analysis",
      sprintf("An exploratory factor analysis of %s items was run on %s, with %s extraction and %s rotation of %s correlations.",
              .count_word(length(f$items)),
              if (e$half) sprintf("a random half of the sample (n = %d)%s", length(e$split$efa),
                                  if (holdout) sprintf("; the confirmatory analyses used the other half (n = %d)", length(e$split$holdout)) else "")
              else sprintf("the full sample (N = %d)", f$n),
              c(minres = "minimum residual", ml = "maximum likelihood")[[f$fm]] %||% f$fm,
              if (f$rotation == "none") "no" else sub("Q$", "", f$rotation),
              if (f$cor_type == "poly") "polychoric" else "Pearson"),
      if (!is.na(e$k$kmo %||% NA)) sprintf("The Kaiser-Meyer-Olkin measure of sampling adequacy {kaiser_1974} was %s%s.",
              num0(e$k$kmo, 2), if (!is.null(e$k$bartlett)) sprintf(", and Bartlett's test of sphericity was %s, \u03c7\u00b2(%d) = %s, %s",
              if (e$k$bartlett[["p"]] < .05) "significant" else "not significant", as.integer(e$k$bartlett[["df"]]),
              num(e$k$bartlett[["chisq"]], 2), pval(e$k$bartlett[["p"]])) else ""),
      sprintf("The number of factors was chosen with parallel analysis on 100 random data sets {horn_1965} and checked with the empirical Kaiser criterion {braeken_vanassen} and the minimum average partial test {velicer_1976}; %s %s retained, explaining %.0f%% of the items' variance.",
              .count_word(f$nfactors), if (f$nfactors == 1) "factor was" else "factors were", 100 * (f$common_variance %||% NA)),
      "An item was assigned to a factor when it loaded .40 or more on it and below .30 on every other factor {fabrigar; watkins_efa}.")
  }

  # Measurement
  if (flags$has_cfa) {
    est <- rv$estimator %||% "WLSMV"; miss <- rv$missing_choice %||% "pairwise"
    estimation <- switch(est,
      WLSMV = "with the WLSMV estimator {muthen_1984; flora_curran}, treating the indicators as ordered categorical: diagonally weighted least squares on polychoric correlations with a mean- and variance-adjusted test statistic",
      ULSMV = "with the ULSMV estimator, treating the indicators as ordered categorical {muthen_1984}",
      MLR = "by maximum likelihood with robust (Huber-White) standard errors and a scaled test statistic (MLR)",
      ML = "by maximum likelihood")
    missing_text <- switch(miss, fiml = "Missing data were handled with full-information maximum likelihood under the missing-at-random assumption {enders}.",
                           listwise = "Cases with missing values were excluded listwise.", pairwise = "Missing data were handled with pairwise deletion.")
    fi <- get_fit_indices(rv$cfa_fit)
    add("Measurement Model",
      sprintf("A confirmatory factor analysis with %s correlated factors was estimated %s.", .count_word(length(rv$latent_vars)), estimation),
      missing_text,
      "Model fit was evaluated with the chi-square test, CFI, TLI, RMSEA with its 90% confidence interval and SRMR, using conventional guidelines {hu_bentler} while treating cutoffs as heuristics {marsh; mcneish_dfi}.",
      if (isTRUE(fi$robust)) if (isTRUE(fi$categorical))
        "CFI, TLI and RMSEA are the robust versions, which estimate the values maximum likelihood would give had the indicators been continuous {savalei_2021}."
        else "CFI, TLI and RMSEA are the robust versions, which correct for non-normality without changing the population values the cutoffs refer to {gao_robust_rmsea}.",
      # Jackson et al. (2009): say how the latent variables were scaled.
      if (isTRUE(tryCatch(lavaan::lavInspect(rv$cfa_fit, "options")$std.lv, error = function(e) FALSE)))
        "Each factor was scaled by fixing its variance to 1."
      else "Each factor was scaled by fixing its first loading to 1.",
      paste0("The measurement model fit as follows: ", apa_fit(fi), "."),
      if (flags$has_reliability) paste0("Internal consistency was estimated with coefficient omega {raykov_1997} alongside coefficient alpha {cronbach}; alpha assumes tau-equivalence {mcneish}.",
        if (flags$has_cfa) sprintf(" Omega was computed from the fitted measurement model with the observed variance of each composite in the denominator, so that it does not assume perfect fit {kelley_pornprasertmanit; flora_2020}%s.",
          if (length(rv$ordinal_cols)) "; for the ordinal items it was computed as categorical omega, the reliability of the summed observed scores {green_yang}" else "") else ""),
      if (!is.null(rv$latent_network)) "Unique associations among the latent variables were examined with a latent network model, pruning edges at alpha = .01 {epskamp_lnm}.")
  }

  # Respecification, with the recorded rationale
  changes <- Filter(function(e) isTRUE(e$needs_reason), active_decisions(rv))
  if (length(changes)) add("Model Modification",
    "Because data-driven modifications capitalise on chance {maccallum}, each is reported with its rationale.",
    sprintf("%s post hoc modification%s %s made on the basis of modification indices or item diagnostics: %s.",
            .count_word(length(changes), TRUE), if (length(changes) == 1) "" else "s", if (length(changes) == 1) "was" else "were",
            paste(vapply(changes, function(e) paste0(sub("^Added ", "", sub("^Removed item ", "removed ", e$decision)),
              if (nzchar(e$reason)) paste0(" (", e$reason, ")") else " (no rationale recorded)"), ""), collapse = "; ")))

  # Structural model, mediation, moderation
  if (flags$has_sem) add("Structural Model",
    paste0("The structural model was estimated with the same estimator and missing-data treatment: ", apa_fit(get_fit_indices(rv$sem_fit)), "."),
    if (flags$has_cfa && isTRUE(all.equal(get_fit_indices(rv$sem_fit)$df, get_fit_indices(rv$cfa_fit)$df)))
      "Because the structural part is saturated, its fit is equivalent to that of the measurement model.",
    if (flags$has_mediation) {
      boot <- isTRUE(rv$med_result$use_bootstrap)
      paste0(sprintf("Indirect effects were estimated as products of coefficients with %s%s.",
              if (boot) sprintf("percentile bootstrap confidence intervals based on %s resamples {preacher; shrout_bolger}; percentile rather than bias-corrected intervals were used because the latter inflate Type I error in samples below 500 {fritz_2012}", format(rv$med_result$n_bootstrap %||% NA, big.mark = ","))
              else "delta-method confidence intervals {preacher; shrout_bolger}",
              if (boot) "" else "; bootstrap intervals are generally preferred because the distribution of the product is asymmetric"),
             if (boot && !is.null(rv$med_result$switched_from)) sprintf(" Because bootstrapping requires maximum likelihood, the mediation model was estimated by ML rather than %s%s.",
               rv$med_result$switched_from, if (length(rv$ordinal_cols)) ", treating the indicators as continuous" else "") else "")
    })
  if (flags$has_modsem) {
    meth <- tolower(rv$modsem_result$method %||% "qml")
    h0 <- rv$modsem_result$h0
    add("Latent Moderation", paste0(
      if (meth %in% c("lms", "qml"))
        sprintf("The latent interaction was estimated with the %s method {%s} using modsem {slupphaug}.", toupper(meth), if (meth == "lms") "klein" else "klein_muthen")
      else sprintf("The latent interaction was estimated with product indicators (%s approach) using modsem {slupphaug}.", toupper(meth)),
      if (!is.null(h0)) sprintf(" The model was compared with the same model without the interaction by a likelihood-ratio test, D(%d) = %s, %s, and the change in explained variance of %s is reported.",
                                as.integer(h0$df), num(h0$D, 2), pval(h0$p), rv$modsem_result$y) else "",
      " Rows with a missing value were excluded. Conditional effects were probed with simple slopes and the Johnson-Neyman technique {bauer_curran; preacher_probing}."))
  }

  # Growth curves
  if (!is.null(rv$growth_result) && is_lav(rv$growth_result$fit)) {
    g <- rv$growth_result
    add("Latent Growth Curve Model",
      sprintf("Change over the %s waves was modelled with a %s latent growth curve {curran_growth} %s, with time scores of %s, estimated with %s and %s.",
              .count_word(length(g$times)), tolower(GROWTH_SHAPES[[g$shape]]$label),
              if (length(g$series) > 1) sprintf("for %s, estimated jointly so that their growth factors could correlate (a parallel-process model)", .and_list(names(g$series))) else sprintf("for %s", names(g$series)),
              paste(g$times, collapse = ", "), g$estimator, if (g$missing == "fiml") "full information maximum likelihood for missing waves" else "listwise deletion"),
      if (!is.null(g$shape_table)) sprintf("The shape of change was chosen by comparing nested models from no growth (intercept only) upward with %s chi-square difference tests and the BIC {ghisletta_mcardle}.",
              if (g$estimator == "MLR") "scaled {satorra_bentler}" else "likelihood-ratio")
      else if (!is.null(g$comparison)) "The curve was compared with a linear growth curve by a scaled chi-square difference test {satorra_bentler}.",
      if (!is.null(g$lrt_residuals)) "Equal residual variances across waves were tested against freely estimated ones.",
      if (length(g$covariates)) sprintf("%s predicted the growth factors (a conditional growth model).", .and_list(display_variable_labels(g$covariates, rv$variable_labels))) |>
        (\(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2)))())
  }

  # Invariance
  if (!is.null(rv$invariance_result)) add("Measurement Invariance",
    if (identical(rv$invariance_result$across, "waves"))
      sprintf("Longitudinal measurement invariance of %s across waves %s was tested in the sequence configural, metric, scalar and strict, with the residuals of each item correlated across waves {widaman_2010}%s.",
              rv$invariance_result$scale, .and_list(rv$invariance_result$waves),
              if (isTRUE(rv$invariance_result$categorical)) "; thresholds were constrained together with the loadings {liu_2017; wu_estabrook}" else "")
    else sprintf("Measurement invariance across levels of %s was tested in the sequence configural, metric, scalar and strict {meredith; putnick}%s.",
            display_variable_labels(rv$invariance_result$group_var %||% "group", rv$variable_labels),
            if (isTRUE(rv$invariance_result$categorical)) ", with identification constraints for ordered-categorical indicators {wu_estabrook; svetina}" else ""),
    if (!is.null(rv$invariance_result$by_group))
      "Before the multigroup models, the model was fitted in each group separately {vandeschoot_2012}.",
    "A level was retained when CFI decreased by no more than .01 {cheung} and RMSEA increased by no more than .015 {chen}.",
    if (any(vapply(rv$invariance_result$inv_level_decisions %||% list(), function(d) identical(d$status, "rejected"), NA)))
      "Where a level was rejected, non-invariant parameters were located with univariate score tests of the equality constraints, Holm-adjusted for multiple testing {byrne_partial}.",
    if (!is.null(rv$invariance_result$structural_comparison$per_path))
      "With loadings held equal across groups, structural paths were compared by likelihood-ratio tests, first all paths jointly and then each path on its own with the others free; the path-wise tests were Holm-adjusted.",
    if (inherits(rv$invariance_result$fits$Scalar, "lavaan") && !is.null(rv$invariance_result$structural_comparison))
      "Latent means were compared in the scalar-invariant model, with the first group as reference; standardised differences are expressed in units of the reference group's latent standard deviation.")

  # Longitudinal
  if (!is.null(rv$panel_result$series)) {
    res <- rv$panel_result
    add("Panel Model",
      sprintf("Reciprocal relations among %s over %s waves were examined with a random-intercept cross-lagged panel model {hamaker_riclpm} specified following {@mulder_hamaker}, with %s lagged effects, estimated by %s with %s.",
              paste(names(res$series), collapse = " and "), .count_word(res$waves), if (isTRUE(res$stationary)) "time-invariant" else "time-varying",
              res$estimator, if (identical(res$missing, "fiml")) "full-information maximum likelihood {enders}" else "listwise deletion"),
      if (!is.null(res$cross)) {
        k <- names(res$series); all_cross <- unlist(lapply(k, function(a) paste0(setdiff(k, a), "->", a)))
        if (setequal(res$cross, all_cross)) "Each measure was regressed on itself and on every other measure at the previous wave."
        else if (!length(res$cross)) "Each measure was regressed only on itself at the previous wave; no cross-lagged effects were estimated."
        else sprintf("Each measure was regressed on itself at the previous wave; the cross-lagged effects estimated were %s, and the others were fixed at zero.",
                     .and_list(sub("->", " \u2192 ", res$cross, fixed = TRUE)))
      },
      paste0("RI-CLPM fit: ", apa_fit(get_fit_indices(res$riclpm)), "."),
      "It was compared with the traditional cross-lagged panel model using the scaled chi-square difference test {satorra_bentler}.",
      if (!is.null(res$time_invariance)) {
        ti <- res$time_invariance
        sprintf("Equality of the lagged effects across waves was tested against a model in which they were free, \u0394\u03c7\u00b2(%d) = %s, %s.",
                as.integer(utils::tail(ti[["Df diff"]], 1)), num(utils::tail(ti[["Chisq diff"]], 1)), pval(utils::tail(ti[["Pr(>Chisq)"]], 1)))
      })
  }
  if (!is.null(rv$panel_net)) add("Panel Network",
    sprintf("Temporal, contemporaneous and between-person networks were estimated with the panel graphical vector-autoregressive model {epskamp_panel} by full-information maximum likelihood%s.",
            if (isTRUE(rv$panel_net$pruned)) ", pruning edges at alpha = .01 and then adding edges back while the BIC improved (step-up search)" else ""))
  if (!is.null(rv$dsem_result)) {
    r <- rv$dsem_result
    conv <- dsem_convergence(r)
    add("Dynamic Structural Equation Model",
      sprintf("Within-person dynamics of %s were modelled with a multilevel first-order vector-autoregressive DSEM {asparouhov_dsem} with latent person-mean centring {hamaker_grasman} and %s.",
              paste(r$vars, collapse = " and "), dsem_structure_label(r)),
      { cm <- dsem_cross_map(r$vars); zero <- r$structure$zero %||% character(0)
        if (nrow(cm)) { kept <- cm[!cm$param %in% zero, ]
          if (!length(zero)) "Each measure was regressed on itself and on every other measure at the previous occasion."
          else if (!nrow(kept)) "Each measure was regressed only on itself at the previous occasion; no cross-lagged effects were estimated."
          else sprintf("Each measure was regressed on itself at the previous occasion; the cross-lagged effects estimated were %s, and the others were fixed at zero.",
                       .and_list(paste(kept$from, "\u2192", kept$to))) } },
      sprintf("The model was estimated by MCMC (%d chains of %s iterations, half discarded as warm-up). Convergence was assessed with the rank-normalised potential scale reduction factor and effective sample sizes {vehtari_rhat}: maximum R-hat = %s, minimum bulk ESS = %s, %s divergent transitions.",
              r$chains, format(r$iter, big.mark = ","), num(conv$rhat, 3), format(round(conv$ess)), format(r$divergent %||% NA)),
      if (length(r$prior_moved)) sprintf("Priors were the package defaults, except that the normal prior for the grand mean of %s was centred on its observed mean (standard deviation 10).", .and_list(r$prior_moved)),
      if (!is.null(r$censor_left)) sprintf("Scores of %s, the lowest possible value, were treated as left-censored.", format(r$censor_left)),
      if (length(r$covariates)) sprintf("%s predicted every person-specific parameter (grand-mean centred).", .and_list(r$covariates)),
      if (length(r$outcomes) && identical(r$outcomes_method, "plausible values"))
        sprintf("%s was regressed on the person-specific parameters in a second step: in each of 50 posterior draws, and the estimates were pooled with Rubin's rules (plausible values), because the software could not include the outcome in a model with fixed parameters. So that the person-specific parameters were drawn given the outcome, the outcome was included in the model as a predictor of the random effects.", .and_list(r$outcomes))
      else if (length(r$outcomes)) sprintf("%s was regressed on all person-specific parameters within the model.", .and_list(r$outcomes)))
  }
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
    # APA: several works in one pair of parentheses go in alphabetical order.
    if (!narrative) keys <- keys[order(vapply(keys, function(k) tolower(REFS[[k]]$short %||% k), ""))]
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
    omega <- if (is.data.frame(rel)) preferred_omega(rel) else NULL
    htmt <- tryCatch(htmt_matrix(rv$df, rv$latent_vars, rv$ordinal_cols), error = function(e) NULL)
    add("Measurement Model",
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
    add("Structural Model",
      paste0("The structural model fit as follows: ", apa_fit(get_fit_indices(rv$sem_fit)), "."),
      paste0(paste(sprintf("%s predicted %s (\u03b2 = %s, %s)", p$rhs, p$lhs, num0(p$std.all, 2), vapply(p$pvalue, pval, "")), collapse = "; "), "."),
      if (length(r2)) paste0("The model explained ", .and_list(sprintf("%.0f%% of the variance in %s", 100 * r2, names(r2))), "."))
  }
  if (flags$has_mediation) {
    ind <- rv$med_result$table[grepl("^(ind|total_ind)", rv$med_result$table$Effect), ]
    add("Indirect Effects", paste0(paste(sprintf("The indirect effect %s was %s, 95%% CI %s",
      vapply(ind$Effect, effect_name, "", med_paths = rv$med_paths), num(ind$Estimate, 3), ind$`95% CI`), collapse = "; "), "."))
  }
  if (flags$has_modsem) {
    f <- explain_interaction(rv$modsem_result)
    if (length(f)) add("Latent Moderation", paste0(f[[1]]$title, "."))
  }
  if (!is.null(rv$panel_result$riclpm) && is_lav(rv$panel_result$riclpm)) {
    res <- rv$panel_result
    ri <- panel_effects(res$riclpm, res$series)
    lagged <- ri[ri$Kind == "Cross-lagged", ]
    add("Panel Model",
      paste0("The RI-CLPM fit as follows: ", apa_fit(get_fit_indices(res$riclpm)), "."),
      paste0("Within persons, ", paste(sprintf("%s predicted later %s (\u03b2 = %s, %s)", lagged$From, lagged$To, num0(lagged$Beta, 2),
                                               vapply(lagged$p, pval, "")), collapse = "; "), "."))
  }
  if (!is.null(rv$dsem_result) && dsem_convergence(rv$dsem_result)$ok) {
    e <- dsem_effects(rv$dsem_result)
    lagged <- e[e$Type %in% c("phi_auto", "phi_cross"), ]
    add("Dynamic Structural Equation Model", paste0(paste(sprintf("%s = %s, 95%% CrI %s", lagged$Effect, num(lagged$Estimate, 2),
      vapply(seq_len(nrow(lagged)), function(i) ci(lagged$Lower[i], lagged$Upper[i]), "")), collapse = "; "), "."))
  }
  out
}
