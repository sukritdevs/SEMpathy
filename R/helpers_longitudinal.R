#' @include helpers_guidance.R
NULL

# Change over time: plain functions for the two shapes of longitudinal data.
#
#   Panel data      few waves (3 to about 10), many people, one row per person.
#                   Random-intercept cross-lagged panel model (RI-CLPM) in lavaan, next to the
#                   classic CLPM it corrects; optionally the panel network model (psychonetrics).
#   Diary data      many measurements per person (experience sampling, daily diaries),
#                   one row per measurement. Dynamic SEM (DSEM): a multilevel VAR(1) with
#                   latent person-mean centring, estimated with Stan through the mlts package.
#
# DSEM is meant for long series (Mplus guidance: T of 20 or more); with a few waves its
# time-series part is poorly identified, which is why panel data goes to the RI-CLPM, the
# random-intercept counterpart for short series.

# ── What shape is the data? ───────────────────────────────────────────────────

# Columns that are the same measure at several waves: "stress_t1", "Stress.W2", "sleep3".
# `explicit` is TRUE when the suffix names a wave (t, w, wave, time), because plain digits
# are also how questionnaire items are numbered (SUP1 ... SUP4).
wave_series <- function(df) {
  cols <- names(df)[vapply(df, is.numeric, logical(1))]
  # A wave marker needs a separator before it, or "INT1" would read as stem "IN", wave T1.
  pattern <- "^(.*?)(?:[_.\\s-](t|w|wave|time|tp)[_.]?|[_.\\s-]?)([0-9]{1,2})$"
  parts <- regmatches(cols, regexec(pattern, cols, ignore.case = TRUE, perl = TRUE))
  ok <- lengths(parts) == 4
  if (!any(ok)) return(list())
  info <- data.frame(col = cols[ok], stem = vapply(parts[ok], `[`, "", 2),
                     marker = tolower(vapply(parts[ok], `[`, "", 3)), wave = as.integer(vapply(parts[ok], `[`, "", 4)),
                     stringsAsFactors = FALSE)
  info <- info[nzchar(info$stem), ]
  out <- lapply(split(info, info$stem), function(x) {
    x <- x[order(x$wave), ]
    if (nrow(x) < 2 || anyDuplicated(x$wave)) return(NULL)
    list(columns = x$col, waves = x$wave, explicit = all(nzchar(x$marker)))
  })
  Filter(Negate(is.null), out)
}

# Columns whose values repeat across rows the way a person id does.
id_candidates <- function(df) {
  n <- nrow(df)
  keep <- vapply(df, function(x) {
    k <- length(unique(x[!is.na(x)]))
    !anyNA(x) && k >= 5 && k <= n / 2 && (is.character(x) || is.factor(x) || all(x == round(x)))
  }, logical(1))
  names(df)[keep]
}

# Within each person, a column that only goes up (beep number, day, timestamp).
time_candidates <- function(df, id) {
  if (is.null(id) || !id %in% names(df)) return(character(0))
  setdiff(names(df)[vapply(names(df), function(col) {
    x <- df[[col]]
    if (!(is.numeric(x) || inherits(x, c("Date", "POSIXt"))) || anyNA(x)) return(FALSE)
    increasing <- tapply(as.numeric(x), df[[id]], function(v) length(v) < 2 || all(diff(v) > 0))
    all(increasing) && length(unique(x)) > 2
  }, logical(1))], id)
}

# Best guess, with the reason, which the user confirms on screen.
detect_data_shape <- function(df) {
  # A person id only counts when another column runs in order within each person: a 1-to-5
  # questionnaire item also repeats, but nothing is ordered within its values.
  ids <- Filter(function(id) length(time_candidates(df, id)) > 0, id_candidates(df))
  if (length(ids)) {
    id <- ids[1]
    per_person <- as.vector(table(df[[id]]))
    times <- time_candidates(df, id)
    shape <- if (stats::median(per_person) >= 10) "diary" else "panel_long"
    return(list(shape = shape, id = id, time = if (length(times)) times[1] else NULL,
      people = length(per_person), per_person = stats::median(per_person),
      reason = sprintf("%s repeats: %d people with a median of %s rows each.", id, length(per_person),
                       format(stats::median(per_person)))))
  }
  series <- wave_series(df)
  explicit <- Filter(function(s) s$explicit, series)
  if (length(explicit)) return(list(shape = "panel", series = explicit, people = nrow(df),
    waves = max(vapply(explicit, function(s) length(s$columns), 0L)),
    reason = sprintf("%d measure%s repeated over waves, such as %s.", length(explicit),
                     if (length(explicit) == 1) " is" else "s are", paste(explicit[[1]]$columns, collapse = ", "))))
  list(shape = "cross_sectional", series = series, people = nrow(df),
       reason = "One row per person and no columns marked as waves.")
}

# ── Panel data: RI-CLPM ───────────────────────────────────────────────────────

# lavaan syntax for the random-intercept cross-lagged panel model (Hamaker, Kuiper & Grasman,
# 2015; the specification of Mulder & Hamaker, 2021), or for the classic CLPM.
#   series     named list: construct -> its columns, in wave order; all the same length
#   stationary TRUE: the same lagged effects at every interval (labels a_, c_), which is
#              easier to read and needs fewer people; FALSE: a separate effect per interval
build_panel_model <- function(series, model = c("riclpm", "clpm"), stationary = TRUE) {
  model <- match.arg(model)
  waves <- unique(lengths(series))
  if (length(waves) != 1) stop("Every measure needs the same number of waves.")
  if (waves < 3 && model == "riclpm") stop("The RI-CLPM needs at least three waves.")
  if (length(series) < 2) stop("Choose at least two measures.")
  k <- names(series)
  w <- function(v, t) paste0("w", v, t)               # within-person part of measure v at wave t
  lines <- character(0)
  if (model == "riclpm") {
    for (v in k) lines <- c(lines, sprintf("RI_%s =~ %s", v, paste0("1*", series[[v]], collapse = " + ")))
  }
  for (v in k) for (t in seq_len(waves)) lines <- c(lines, sprintf("%s =~ 1*%s", w(v, t), series[[v]][t]))
  for (t in 2:waves) for (to in k) {
    rhs <- vapply(k, function(from) {
      label <- if (stationary) paste0(if (from == to) "a_" else "c_", from, "_", to)
               else paste0(if (from == to) "a_" else "c_", from, "_", to, "_", t)
      sprintf("%s*%s", label, w(from, t - 1))
    }, "")
    lines <- c(lines, sprintf("%s ~ %s", w(to, t), paste(rhs, collapse = " + ")))
  }
  # Within-person: correlations at wave 1 and between the residuals at later waves.
  pairs <- utils::combn(k, 2, simplify = FALSE)
  for (t in seq_len(waves)) for (p in pairs) lines <- c(lines, sprintf("%s ~~ %s", w(p[1], t), w(p[2], t)))
  for (v in k) for (t in seq_len(waves)) lines <- c(lines, sprintf("%s ~~ %s", w(v, t), w(v, t)))
  if (model == "riclpm") {
    for (v in k) lines <- c(lines, sprintf("RI_%s ~~ RI_%s", v, v))
    for (p in pairs) lines <- c(lines, sprintf("RI_%s ~~ RI_%s", p[1], p[2]))
    # The stable part is unrelated to the within-person start.
    for (v in k) for (u in k) lines <- c(lines, sprintf("RI_%s ~~ 0*%s", v, w(u, 1)))
  }
  # All variance sits in the latent parts.
  for (v in k) for (col in series[[v]]) lines <- c(lines, sprintf("%s ~~ 0*%s", col, col))
  paste(lines, collapse = "\n")
}

# Both models on the same data, so the student can see what separating stable differences does.
fit_panel_models <- function(df, series, stationary = TRUE, estimator = "MLR", missing = "fiml") {
  fit_one <- function(model) tryCatch(
    lavaan::lavaan(build_panel_model(series, model, stationary), data = df, estimator = estimator,
                   missing = missing, meanstructure = TRUE, int.ov.free = TRUE),
    error = function(e) list(error = conditionMessage(e)))
  out <- list(riclpm = suppressWarnings(fit_one("riclpm")), clpm = suppressWarnings(fit_one("clpm")),
              series = series, stationary = stationary, estimator = estimator, missing = missing,
              n = nrow(df), waves = length(series[[1]]))
  if (is_lav(out$riclpm) && is_lav(out$clpm))
    out$comparison <- tryCatch(lavaan::lavTestLRT(out$riclpm, out$clpm), error = function(e) NULL)
  out
}

# One row per lagged effect, averaged over intervals when they were estimated separately.
panel_effects <- function(fit, series) {
  if (!is_lav(fit)) return(NULL)
  p <- safe_estimates(fit)
  p <- p[p$op == "~" & grepl("^w", p$lhs) & grepl("^w", p$rhs), ]
  if (!nrow(p)) return(NULL)
  k <- names(series)
  construct <- function(x) { stem <- sub("[0-9]+$", "", sub("^w", "", x)); k[match(stem, k)] }
  p$to <- construct(p$lhs); p$from <- construct(p$rhs)
  rows <- lapply(split(p, paste(p$from, p$to)), function(x) data.frame(
    From = x$from[1], To = x$to[1],
    Kind = if (x$from[1] == x$to[1]) "Autoregressive" else "Cross-lagged",
    Estimate = mean(x$est), SE = if (nrow(x) == 1 || length(unique(round(x$est, 6))) == 1) x$se[1] else NA_real_,
    Beta = mean(x$std.all, na.rm = TRUE),
    p = if (nrow(x) == 1 || length(unique(round(x$est, 6))) == 1) x$pvalue[1] else NA_real_,
    stringsAsFactors = FALSE))
  out <- do.call(rbind, rows)
  out[order(out$Kind, out$From, out$To), ]
}

# Share of each measure's variance that is stable between people.
panel_stability <- function(fit, series) {
  if (!is_lav(fit)) return(NULL)
  p <- lavaan::parameterEstimates(fit)
  vapply(names(series), function(v) {
    ri <- p$est[p$op == "~~" & p$lhs == paste0("RI_", v) & p$rhs == paste0("RI_", v)]
    w1 <- p$est[p$op == "~~" & p$lhs == paste0("w", v, 1) & p$rhs == paste0("w", v, 1)]
    if (!length(ri) || !length(w1)) NA_real_ else ri / (ri + w1)
  }, numeric(1))
}

explain_panel <- function(res) {
  if (!is_lav(res$riclpm)) return(list(finding("attention", "RI-CLPM could not be estimated", res$riclpm$error %||% "",
    "Check that every wave is present and ordered.")))
  if (!isTRUE(lavaan::lavInspect(res$riclpm, "converged"))) return(list(finding("attention", "RI-CLPM did not converge",
    action = "Try fewer measures or time-varying lagged effects.")))
  out <- list()
  stable <- panel_stability(res$riclpm, res$series)
  if (length(stable) && !anyNA(stable)) out$stable <- finding("info",
    paste0("Between-person (random-intercept) share of variance at wave 1: ",
           paste(sprintf("%s %.0f%%", names(stable), 100 * stable), collapse = ", ")),
    "The CLPM confounds this stable component with the lagged effects.", refs = "hamaker_riclpm",
    plain = "Part of each measure is a stable difference between people rather than change over time.")
  ri <- panel_effects(res$riclpm, res$series)
  cl <- panel_effects(res$clpm, res$series)
  for (i in which(ri$Kind == "Cross-lagged")) {
    row <- ri[i, ]
    other <- if (!is.null(cl)) cl[cl$From == row$From & cl$To == row$To, ] else NULL
    sig <- !is.na(row$p) && row$p < .05
    clpm_sig <- !is.null(other) && nrow(other) && !is.na(other$p) && other$p < .05
    out[[paste(row$From, row$To)]] <- finding(if (sig) "ok" else "info",
      sprintf("Within-person cross-lagged %s → %s: β = %s, %s", row$From, row$To, num0(row$Beta, 2), pval(row$p)),
      if (!is.null(other) && nrow(other)) sprintf("CLPM estimate: β = %s, %s.%s", num0(other$Beta, 2), pval(other$p),
        if (clpm_sig && !sig) " The CLPM effect reflects stable between-person differences." else "") else NULL,
      plain = paste0(if (sig) sprintf("When someone is higher than usual on %s, they tend to be %s than usual on %s at the next wave.",
                                      row$From, if (row$Beta > 0) "higher" else "lower", row$To)
                     else sprintf("Being higher than usual on %s does not clearly change %s at the next wave.", row$From, row$To),
                     if (clpm_sig && !sig) " The classic CLPM would have reported an effect here." else ""),
      tag = if (sig) "Sig." else "n.s.")
  }
  if (!is.null(res$comparison)) {
    cmp <- res$comparison
    d <- utils::tail(cmp[["Chisq diff"]], 1); ddf <- utils::tail(cmp[["Df diff"]], 1); pv <- utils::tail(cmp[["Pr(>Chisq)"]], 1)
    if (!is.na(pv)) out$compare <- finding(if (pv < .05) "ok" else "info",
      sprintf("RI-CLPM vs CLPM: Δχ²(%d) = %s, %s", as.integer(ddf), num(d), pval(pv)),
      "Scaled difference test; conservative because the random-intercept variances lie on the boundary under H0.", refs = "satorra_bentler",
      plain = if (pv < .05) "Separating stable differences between people fits clearly better." else "The two models fit about equally well.")
  }
  c(out, list(finding("info", "Effects are specific to the measurement interval",
    plain = "These effects describe change over the time between your waves; a different interval can give different effects.")))
}

# ── Panel data: networks (psychonetrics) ──────────────────────────────────────

# Temporal, contemporaneous and between-person networks from panel data with 3 or more
# waves (Epskamp, 2020): a GVAR with random intercepts, by maximum likelihood.
fit_panel_network <- function(df, series, prune_alpha = NULL) {
  if (!requireNamespace("psychonetrics", quietly = TRUE)) stop("The psychonetrics package is not installed.")
  design <- do.call(rbind, lapply(series, function(cols) cols))
  rownames(design) <- names(series)
  mod <- psychonetrics::panelgvar(df[unlist(series)], vars = design, estimator = "FIML", verbose = FALSE)
  mod <- psychonetrics::runmodel(mod, verbose = FALSE)
  if (!is.null(prune_alpha)) mod <- psychonetrics::runmodel(psychonetrics::prune(mod, alpha = prune_alpha, verbose = FALSE), verbose = FALSE)
  named <- function(m) { dimnames(m) <- list(names(series), names(series)); m }
  utils::capture.output(fm <- psychonetrics::fit(mod))   # fit() also prints the table
  list(temporal = named(psychonetrics::getmatrix(mod, "PDC")),
       contemporaneous = named(psychonetrics::getmatrix(mod, "omega_zeta_within")),
       between = named(psychonetrics::getmatrix(mod, "omega_zeta_between")),
       fit = stats::setNames(fm$Value, fm$Measure), pruned = !is.null(prune_alpha))
}

# ── Diary data: DSEM ──────────────────────────────────────────────────────────

# ── DSEM structure: which parameters exist, and which vary across persons ─────
# Person means (mu) are always random: that is the latent within/between decomposition that
# makes this a DSEM. Every other within-level parameter can be random (person-specific),
# fixed (the same for everyone) or, for cross-lags, fixed to zero (omitted).
# A structure is list(random = <mlts Param names>, zero = <cross-lags omitted>, independent = <r(zeta) = 0>).

dsem_param_names <- function(q) {
  ij <- expand.grid(i = seq_len(q), j = seq_len(q))
  ij <- ij[order(ij$i, ij$j), ]
  list(phi = sprintf("phi(1)_%d%d", ij$i, ij$j), auto = sprintf("phi(1)_%d%d", seq_len(q), seq_len(q)),
       cross = sprintf("phi(1)_%d%d", ij$i, ij$j)[ij$i != ij$j], lnsigma = sprintf("ln.sigma2_%d", seq_len(q)))
}

DSEM_PRESETS <- list(
  means = list(label = "Random intercepts", kinds = character(0),
               text = "Person means random; \u03a6 and innovation variances fixed. Fastest and most stable."),
  dynamics = list(label = "Random intercepts and lagged effects", kinds = c("auto", "cross"),
                  text = "Random autoregressive and cross-lagged effects (the usual DSEM). 20 minutes or more; needs long series (T \u2248 50+)."),
  full = list(label = "All random, incl. innovation variances", kinds = c("auto", "cross", "lnsigma"),
              text = "Also random log innovation variances. Slowest; needs long series to converge."),
  custom = list(label = "Custom", kinds = NULL, text = "Choose parameter by parameter below.")
)

dsem_structure <- function(q, preset = "means") {
  names <- dsem_param_names(q)
  # as.character: an empty selection must be character(0), not NULL (Shiny reads NULL as "no change").
  list(random = as.character(unlist(names[DSEM_PRESETS[[preset]]$kinds %||% character(0)], use.names = FALSE)),
       zero = character(0), independent = FALSE)
}

# Clean up a structure the user assembled: omitted cross-lags cannot be random either.
dsem_structure_clean <- function(q, random = character(0), zero = character(0), independent = FALSE) {
  names <- dsem_param_names(q)
  zero <- intersect(zero, names$cross)
  list(random = setdiff(intersect(random, c(names$phi, names$lnsigma)), zero), zero = zero,
       independent = isTRUE(independent) && q > 1)
}

# The preset a structure corresponds to, or "custom".
dsem_preset_of <- function(q, structure) {
  for (k in c("means", "dynamics", "full")) {
    ref <- dsem_structure(q, k)
    if (setequal(ref$random, structure$random) && !length(structure$zero) && !isTRUE(structure$independent)) return(k)
  }
  "custom"
}

# The mlts_model() arguments for a structure.
dsem_model_args <- function(q, structure) {
  names <- dsem_param_names(q)
  fixed <- setdiff(c(names$phi, names$lnsigma), c(structure$random, structure$zero))
  list(q = q, fix_dynamics = FALSE, fix_inno_vars = FALSE,
       ranef_zero = if (length(fixed)) fixed, fixef_zero = if (length(structure$zero)) structure$zero,
       inno_covs_zero = isTRUE(structure$independent))
}

# Short description, e.g. for the method log and the APA line.
dsem_structure_label <- function(result) {
  structure <- result$structure %||% dsem_structure(length(result$vars), result$preset %||% "means")
  q <- length(result$vars)
  preset <- dsem_preset_of(q, structure)
  if (preset != "custom") return(tolower(DSEM_PRESETS[[preset]]$label))
  random <- vapply(structure$random, dsem_symbol, "", html = FALSE)
  paste0("random \u03bc", if (length(random)) paste0(", ", paste(random, collapse = ", ")),
         if (length(structure$zero)) paste0("; ", paste(vapply(structure$zero, dsem_symbol, "", html = FALSE), collapse = ", "), " = 0"),
         if (isTRUE(structure$independent)) "; uncorrelated innovations")
}

# ── Notation ──────────────────────────────────────────────────────────────────
# Symbols follow the multilevel VAR literature (Hamaker et al., 2018; Asparouhov et al., 2018):
# mu person mean, phi lagged effect (row = outcome at t, column = predictor at t-1), zeta
# innovation, sigma its SD; random-effect SDs are written sigma with the parameter as subscript.
.subscript_digits <- function(x) chartr("0123456789", "\u2080\u2081\u2082\u2083\u2084\u2085\u2086\u2087\u2088\u2089", x)

dsem_symbol <- function(param, html = TRUE) {
  digits <- function(p) sub(".*_", "", p)
  sub_ <- if (html) function(x) paste0("<sub>", x, "</sub>") else .subscript_digits
  base <- function(p) {
    if (grepl("^phi\\(1\\)_", p)) paste0("\u03c6", sub_(digits(p)))
    else if (grepl("^mu_", p)) paste0("\u03bc", sub_(digits(p)))
    else if (grepl("^ln\\.sigma2_", p)) paste0("ln\u00a0\u03c3", if (html) "<sup>2</sup>" else "\u00b2", sub_(paste0("\u03b6", digits(p))))
    else if (grepl("^sigma_[0-9]+$", p)) paste0("\u03c3", sub_(paste0("\u03b6", digits(p))))
    else if (grepl("^r\\.zeta_", p)) { d <- strsplit(digits(p), "")[[1]]; paste0("r(\u03b6", sub_(d[1]), ", \u03b6", sub_(d[2]), ")") }
    else p
  }
  if (grepl("^sigma_(mu|phi|ln)", param)) {
    inner <- base(sub("^sigma_", "", param))
    return(if (html) paste0("\u03c3<sub>", inner, "</sub>") else paste0("\u03c3[", inner, "]"))
  }
  if (grepl("^r_", param)) {
    pair <- strsplit(sub("^r_", "", param), "\\.(?=(mu|phi|ln))", perl = TRUE)[[1]]
    return(paste0("\u03c1(", base(pair[1]), ", ", base(pair[2]), ")"))
  }
  base(param)
}

# Definitions of every parameter type: technical first, then the plain note.
DSEM_PARAMETER_TYPES <- list(
  mu = list(kind = "Grand mean", symbol = "\u03bc<sub>k</sub>", level = "Between",
    def = "Fixed effect: the average across persons of the person means of variable k (the intercept of the between-person model).",
    plain = "The typical person's usual level."),
  sigma_mu = list(kind = "SD of person means", symbol = "\u03c3<sub>\u03bc<sub>k</sub></sub>", level = "Between",
    def = "Between-person SD of the latent person means: how far persons' usual levels differ.",
    plain = "How different people's usual levels are."),
  phi_auto = list(kind = "Autoregressive effect", symbol = "\u03c6<sub>kk</sub>", level = "Within",
    def = "Fixed effect of variable k at t\u22121 on itself at t, within persons (inertia or carry-over). Values near 0: deviations from the person mean dissipate quickly; near 1: they persist.",
    plain = "How much today's deviation from your usual level carries over to tomorrow."),
  phi_cross = list(kind = "Cross-lagged effect", symbol = "\u03c6<sub>kl</sub>", level = "Within",
    def = "Fixed effect of variable l at t\u22121 on variable k at t, within persons, controlling for k at t\u22121. Unstandardised: compare cross-lags on a standardised scale.",
    plain = "Whether being higher than usual on one thing predicts being higher than usual on another next time."),
  sigma_phi = list(kind = "SD of a lagged effect", symbol = "\u03c3<sub>\u03c6<sub>kl</sub></sub>", level = "Between",
    def = "Between-person SD of a random lagged effect: how much the effect differs between persons. Only estimated when the effect is random.",
    plain = "How much this effect differs from person to person."),
  sigma = list(kind = "Innovation SD", symbol = "\u03c3<sub>\u03b6<sub>k</sub></sub>", level = "Within",
    def = "SD of the innovation \u03b6<sub>k</sub>, the part of variable k at t not predicted by the lagged effects; the same for all persons when innovation variances are fixed.",
    plain = "How large the unpredictable day-to-day changes are."),
  lnsigma = list(kind = "Log innovation variance", symbol = "ln\u00a0\u03c3<sup>2</sup><sub>\u03b6<sub>k</sub></sub>", level = "Within",
    def = "Average across persons of the log innovation variance, estimated on the log scale when it is random so that each person's variance stays positive. exp() gives the variance.",
    plain = "The typical size of unpredictable changes, on a log scale."),
  sigma_lnsigma = list(kind = "SD of log innovation variance", symbol = "\u03c3<sub>ln\u00a0\u03c3<sup>2</sup></sub>", level = "Between",
    def = "Between-person SD of the log innovation variance: differences between persons in volatility.",
    plain = "Whether some people's days are much more unpredictable than others'."),
  r_zeta = list(kind = "Innovation correlation", symbol = "r(\u03b6<sub>k</sub>, \u03b6<sub>l</sub>)", level = "Within",
    def = "Correlation of the innovations of two variables at the same occasion: the contemporaneous association left after the lagged effects.",
    plain = "Whether the two change together at the same moment, beyond what yesterday predicted."),
  r_re = list(kind = "Random-effect correlation", symbol = "\u03c1(\u00b7, \u00b7)", level = "Between",
    def = "Correlation between two person-specific parameters across persons, e.g. whether persons with higher means have more inertia.",
    plain = "Whether people who differ on one parameter also differ on another.")
)

dsem_param_type <- function(param) {
  if (grepl("^r_", param)) "r_re"
  else if (grepl("^sigma_mu_", param)) "sigma_mu"
  else if (grepl("^sigma_phi", param)) "sigma_phi"
  else if (grepl("^sigma_ln", param)) "sigma_lnsigma"
  else if (grepl("^sigma_[0-9]+$", param)) "sigma"
  else if (grepl("^mu_", param)) "mu"
  else if (grepl("^ln\\.sigma2_", param)) "lnsigma"
  else if (grepl("^r\\.zeta_", param)) "r_zeta"
  else if (grepl("^phi\\(1\\)_", param)) { d <- sub(".*_", "", param); if (substr(d, 1, 1) == substr(d, 2, 2)) "phi_auto" else "phi_cross" }
  else NA_character_
}

DSEM_RUNS <- list(quick = list(label = "2 chains \u00d7 1,000", chains = 2, iter = 1000),
                  report = list(label = "4 chains \u00d7 4,000", chains = 4, iter = 4000))

# Everything the background job needs, as plain values.
# `run` is a key of DSEM_RUNS, or list(chains, iter) for a custom length.
dsem_job_spec <- function(df, id, time, vars, preset = "means", run = "quick", structure = NULL) {
  stopifnot(preset %in% names(DSEM_PRESETS), length(vars) >= 1)
  structure <- structure %||% dsem_structure(length(vars), if (preset == "custom") "means" else preset)
  length_of_run <- if (is.list(run)) run else DSEM_RUNS[[run]]
  stopifnot(!is.null(length_of_run), length_of_run$chains >= 2, length_of_run$iter >= 200)
  data <- df[, c(id, time, vars)]
  names(data)[1:2] <- c("id", "time")
  data <- data[order(data$id, data$time), ]
  c(list(data = data, vars = vars, preset = dsem_preset_of(length(vars), structure), structure = structure,
         model_args = dsem_model_args(length(vars), structure), tinterval = dsem_tinterval(data$time)),
    length_of_run[c("chains", "iter")])
}

# Whole-number order columns (day 1, 2, 3 or beep 1, 2, 3) get a grid of 1: a skipped day becomes
# a missing row, so a lag always spans the same time (Asparouhov et al., 2018; Hamaker et al., 2018).
# Other time stamps are only sorted, as before.
dsem_tinterval <- function(time) {
  t <- suppressWarnings(as.numeric(time))
  if (length(t) && all(is.finite(t[!is.na(time)])) && all(t == round(t), na.rm = TRUE)) 1 else NULL
}

# Rows that the grid adds: skipped values of the order column within each person's range.
dsem_skipped <- function(df, id, time) {
  if (is.null(dsem_tinterval(df[[time]]))) return(0L)
  span <- tapply(as.numeric(df[[time]]), df[[id]], function(t) { t <- t[!is.na(t)]; if (length(t)) max(t) - min(t) + 1 - length(unique(t)) else 0 })
  as.integer(sum(span))
}

# Runs in a separate R process (callr), so the app stays usable and the run can be cancelled.
run_dsem_job <- function(spec) {
  model <- do.call(mlts::mlts_model, Filter(Negate(is.null), spec$model_args))
  fit <- mlts::mlts_fit(model = model, data = spec$data, id = "id", ts = spec$vars, time = "time", tinterval = spec$tinterval,
                        iter = spec$iter, chains = spec$chains, cores = min(spec$chains, max(1, parallel::detectCores() - 1)),
                        refresh = max(1, spec$iter %/% 20), seed = 2026, monitor_person_pars = TRUE,
                        print_message = FALSE, print_warning = FALSE)
  divergent <- tryCatch(sum(rstan::get_divergent_iterations(fit$stanfit)), error = function(e) NA_integer_)
  # Within-person standardised lagged effects: standardised per person in every draw, then averaged
  # over persons (Schuurman et al., 2016), as mlts computes them. Needs the person parameters.
  std <- tryCatch(mlts::mlts_standardized(fit, what = "within")[[1]], error = function(e) NULL)
  # The Stan object is large and only needed for diagnostics already taken.
  list(summary = fit$pop.pars.summary, divergent = divergent, vars = spec$vars, preset = spec$preset, structure = spec$structure,
       chains = spec$chains, iter = spec$iter, people = length(unique(spec$data$id)), rows = nrow(spec$data),
       tinterval = spec$tinterval, std_within = std)
}

# Cross-lagged effects on the within-person standardised scale, as mlts computes them (each
# person's effect standardised with their own model-implied SDs in every draw, then averaged).
# NULL for results saved before SEMpathy kept them.
dsem_standardised <- function(result) {
  s <- result$std_within
  if (is.null(s) || !nrow(s)) return(NULL)
  e <- dsem_effects(result)
  cross <- s[s$Param %in% e$Param[e$Type == "phi_cross"], ]
  if (!nrow(cross)) return(NULL)
  data.frame(Effect = e$Effect[match(cross$Param, e$Param)], Param = cross$Param, Estimate = cross$Std.Est,
             Lower = cross[["2.5%"]], Upper = cross[["97.5%"]], stringsAsFactors = FALSE, row.names = NULL)
}

# Stan prints "Chain 1: Iteration: 200 / 1000"; the share of all iterations done so far.
dsem_progress <- function(lines, chains, iter) {
  hits <- regmatches(lines, regexec("Chain ([0-9]+).*Iteration: *([0-9]+) */ *([0-9]+)", lines))
  hits <- hits[lengths(hits) == 4]
  if (!length(hits)) return(0)
  done <- tapply(vapply(hits, function(h) as.numeric(h[3]), 0), vapply(hits, `[`, "", 2), max)
  min(1, sum(done) / (chains * iter))
}

# mlts writes phi(1)_ij for the effect of variable j at t-1 on variable i at t (checked against
# simulated data in tests/testthat/test-longitudinal.R). Plain names for every parameter type.
dsem_effects <- function(result, correlations = FALSE) {
  s <- result$summary
  v <- result$vars
  index <- function(param) as.integer(strsplit(sub(".*_", "", param), "")[[1]])
  name_of <- function(param) {
    type <- dsem_param_type(param)
    if (is.na(type)) return(NA_character_)
    inner <- sub("^sigma_", "", param)
    switch(type,
      mu = sprintf("Mean %s", v[index(param)[1]]),
      sigma_mu = sprintf("SD of person means %s", v[index(param)[1]]),
      phi_auto = sprintf("Autoregression %s", v[index(param)[1]]),
      phi_cross = { ij <- index(param); sprintf("Cross-lag %s \u2192 %s", v[ij[2]], v[ij[1]]) },
      sigma_phi = { ij <- index(inner); if (ij[1] == ij[2]) sprintf("SD of autoregression %s", v[ij[1]]) else sprintf("SD of cross-lag %s \u2192 %s", v[ij[2]], v[ij[1]]) },
      sigma = sprintf("Innovation SD %s", v[index(param)[1]]),
      lnsigma = sprintf("Log innovation variance %s", v[index(param)[1]]),
      sigma_lnsigma = sprintf("SD of log innovation variance %s", v[index(inner)[1]]),
      r_zeta = sprintf("Innovation correlation %s", paste(v[index(param)], collapse = ", ")),
      r_re = "Random-effect correlation")
  }
  col <- function(name) if (is.null(s[[name]])) rep(NA_real_, nrow(s)) else s[[name]]
  type <- vapply(s$Param, dsem_param_type, "")
  keep <- !is.na(type) & (correlations == (type == "r_re"))
  if (!any(keep)) return(NULL)
  out <- data.frame(Effect = vapply(s$Param[keep], name_of, ""), Param = s$Param[keep],
    Symbol = vapply(s$Param[keep], dsem_symbol, ""), Type = unname(type[keep]),
    Estimate = col("mean")[keep], SD = col("sd")[keep], Lower = col("2.5%")[keep], Upper = col("97.5%")[keep],
    Rhat = col("Rhat")[keep], ESS = col("Bulk_ESS")[keep], TailESS = col("Tail_ESS")[keep], stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

dsem_convergence <- function(result) {
  s <- result$summary
  rhat <- max(s$Rhat, na.rm = TRUE); ess <- min(s$Bulk_ESS, na.rm = TRUE)
  list(rhat = rhat, ess = ess, divergent = result$divergent,
       ok = rhat < 1.01 && ess >= 100 * result$chains && isTRUE(result$divergent == 0))
}

explain_dsem <- function(result) {
  conv <- dsem_convergence(result)
  diag_text <- sprintf("max R\u0302 = %s, min bulk ESS = %s, %s divergent transitions (%d chains \u00d7 %s iterations).",
    num(conv$rhat, 3), format(round(conv$ess)), format(result$divergent %||% NA), result$chains, format(result$iter, big.mark = ","))
  out <- list(if (conv$ok) finding("ok", "Converged", diag_text, plain = "The sampler did its job, so the estimates can be read.")
    else finding("attention", "Not converged: do not interpret", paste0(diag_text, " Required: R\u0302 < 1.01, ESS \u2265 100 per chain, no divergences."),
      if (!length((result$structure %||% dsem_structure(length(result$vars), result$preset %||% "means"))$random)) "Increase the number of iterations." else "Reduce the random effects (random intercepts only) or increase the number of iterations.",
      c("vehtari_rhat", "gelman_rubin"),
      plain = "The chains disagree, so the numbers may still change a lot."))
  if (!conv$ok) return(c(out, list(finding("info", "Estimates in the table are provisional"))))
  effects <- dsem_effects(result)
  lagged <- effects[grepl("^(Autoregression|Cross-lag)", effects$Effect), ]
  for (i in seq_len(nrow(lagged))) {
    row <- lagged[i, ]
    excludes <- row$Lower > 0 || row$Upper < 0
    auto <- startsWith(row$Effect, "Autoregression")
    out[[row$Effect]] <- finding(if (excludes) "ok" else "info",
      sprintf("%s = %s, 95%% CrI %s (%s)", dsem_symbol(row$Param, html = FALSE), num(row$Estimate, 3), ci(row$Lower, row$Upper, 3),
              sub("^Autoregression", "autoregression", sub("^Cross-lag", "cross-lag", row$Effect))),
      sprintf("Posterior SD = %s", num(row$SD, 3)),
      plain = if (auto) "How much of a deviation from a person's usual level is still there at the next measurement (inertia)."
              else "How a deviation in one measure predicts a deviation in the other at the next measurement, within the same person.",
      tag = if (excludes) "CrI \u2260 0" else "CrI \u220b 0")
  }
  std <- dsem_standardised(result)
  if (!is.null(std) && nrow(std) > 1) out$standardised <- finding("info",
    paste0("Standardised cross-lagged effects (within person): ",
           paste(sprintf("%s = %s %s", vapply(std$Param, dsem_symbol, "", html = FALSE), num(std$Estimate, 2), ci(std$Lower, std$Upper, 2)), collapse = "; ")),
    "Each person's cross-lag is standardised with that person's own within-person SDs in every draw, then averaged over persons, so effects on different scales can be compared.",
    refs = "schuurman",
    plain = "Puts both cross-lagged effects in the same units, to see which is larger.")
  spread <- effects[effects$Type == "sigma_phi", ]
  if (nrow(spread)) out$spread <- finding("info",
    paste0("Between-person SDs of the random lagged effects: ", paste(sprintf("%s = %s", vapply(spread$Param, dsem_symbol, "", html = FALSE), num(spread$Estimate, 3)), collapse = ", ")),
    "With a fixed effect φ and SD σ, about 95% of persons' effects lie within φ ± 1.96σ, assuming normally distributed random effects.",
    plain = "People differ in how long their states linger or spill over.")
  c(out, list(finding("info", "Within-level parameters with latent person-mean centring", refs = c("asparouhov_dsem", "hamaker_grasman"),
    plain = "DSEM separates each person's usual level from their ups and downs without the bias of subtracting the observed mean.")))
}

# Checks for diary data before anything is fitted.
diary_readiness <- function(df, id, time, vars) {
  if (is.null(df) || is.null(id) || !length(vars)) return(list())
  per_person <- tapply(rowSums(!is.na(df[vars])) > 0, df[[id]], sum)
  out <- list(people = finding(if (length(per_person) >= 50) "ok" else "info",
    sprintf("%d people, median %s measurements each", length(per_person), format(stats::median(per_person))),
    if (length(per_person) < 50) "With fewer than about 50 people, differences between people are estimated roughly."))
  if (stats::median(per_person) < 20) out$short <- finding("attention", "The series are short for DSEM",
    "DSEM is made for long series (20 or more measurements per person). With a few waves, treat the data as panel data and use the RI-CLPM.")
  few <- sum(per_person < 10)
  if (few) out$few <- finding("info", sprintf("%d %s fewer than 10 measurements", few, if (few == 1) "person has" else "people have"),
    "They are kept; their own carry-over is estimated mostly from everyone else's.")
  skipped <- dsem_skipped(df, id, time)
  if (skipped) out$skipped <- finding("info", sprintf("%d skipped %s in the order column", skipped, if (skipped == 1) "value" else "values"),
    sprintf("Each gap in %s is filled with a missing row before fitting, so that one lag is always one step of %s.", time, time),
    refs = "asparouhov_dsem")
  icc <- vapply(vars, function(v) {
    x <- df[[v]]; g <- df[[id]]; m <- stats::ave(x, g, FUN = function(z) mean(z, na.rm = TRUE))
    vb <- stats::var(tapply(x, g, mean, na.rm = TRUE), na.rm = TRUE); vw <- mean((x - m)^2, na.rm = TRUE)
    vb / (vb + vw) }, 0)
  if (all(is.finite(icc))) out$icc <- finding("info",
    paste0("Between-person share of variance (ICC): ", paste(sprintf("%s %.2f", vars, icc), collapse = ", ")),
    "The rest is within-person variation over time, which is what the lagged effects describe.",
    plain = "How much of each measure is about who someone is, rather than how their day went.")
  miss <- mean(is.na(df[vars]))
  out$missing <- finding(if (miss > .3) "attention" else if (miss > 0) "info" else "ok",
    if (miss) sprintf("%.0f%% of measurements are missing", 100 * miss) else "No missing measurements",
    if (miss) "DSEM keeps the gaps in the series instead of closing them, so a lag always means the same time apart.")
  out
}

# ── Replication script ────────────────────────────────────────────────────────

# R code that refits the Change over time models outside SEMpathy.
longitudinal_script <- function(rv) {
  out <- character(0)
  if (!is.null(rv$panel_result$series)) {
    res <- rv$panel_result
    out <- c(out, "# ── Longitudinal models: panel models ─────────────────────────────────────",
      "# Random-intercept cross-lagged panel model (Hamaker, Kuiper & Grasman, 2015), next to the classic CLPM.",
      paste0("riclpm_model <- '\n", build_panel_model(res$series, "riclpm", res$stationary), "\n'"),
      paste0("clpm_model <- '\n", build_panel_model(res$series, "clpm", res$stationary), "\n'"),
      sprintf("riclpm <- lavaan::lavaan(riclpm_model, data = df, estimator = \"%s\", missing = \"%s\", meanstructure = TRUE, int.ov.free = TRUE)", res$estimator, res$missing),
      sprintf("clpm <- lavaan::lavaan(clpm_model, data = df, estimator = \"%s\", missing = \"%s\", meanstructure = TRUE, int.ov.free = TRUE)", res$estimator, res$missing),
      "summary(riclpm, standardized = TRUE, fit.measures = TRUE)",
      "lavaan::lavTestLRT(riclpm, clpm)", "")
  }
  if (!is.null(rv$panel_net)) {
    series <- rv$lon$series %||% rv$panel_result$series
    out <- c(out, "# Panel networks (Epskamp, 2020)",
      sprintf("design <- rbind(%s)", paste(sprintf("%s = c(%s)", names(series), vapply(series, function(s) paste0('"', s, '"', collapse = ", "), "")), collapse = ", ")),
      "net <- psychonetrics::runmodel(psychonetrics::panelgvar(df, vars = design, estimator = \"FIML\"))",
      if (isTRUE(rv$panel_net$pruned)) "net <- psychonetrics::runmodel(psychonetrics::prune(net, alpha = 0.01))",
      "psychonetrics::getmatrix(net, \"PDC\")                  # temporal",
      "psychonetrics::getmatrix(net, \"omega_zeta_within\")    # contemporaneous",
      "psychonetrics::getmatrix(net, \"omega_zeta_between\")   # between people", "")
  }
  if (!is.null(rv$dsem_result)) {
    r <- rv$dsem_result
    args <- Filter(Negate(is.null), dsem_model_args(length(r$vars), r$structure %||% dsem_structure(length(r$vars), r$preset %||% "means")))
    out <- c(out, "# ── Longitudinal models: dynamic SEM (Asparouhov, Hamaker & Muth\u00e9n, 2018) with the mlts package ──",
      "# ranef_zero: parameters fixed to be the same for every person; fixef_zero: effects omitted",
      sprintf("dsem_model <- mlts::mlts_model(%s)", paste(sprintf("%s = %s", names(args), vapply(args, function(a)
        if (is.character(a)) if (length(a) == 1) sprintf('"%s"', a) else sprintf("c(%s)", paste0('"', a, '"', collapse = ", ")) else format(a), "")), collapse = ", ")),
      sprintf("dsem <- mlts::mlts_fit(model = dsem_model, data = df, id = \"%s\", ts = c(%s), time = \"%s\",%s iter = %d, chains = %d,\n                       monitor_person_pars = TRUE, seed = 2026)",
              rv$lon$id %||% "id", paste0('"', r$vars, '"', collapse = ", "), rv$lon$time %||% "time",
              if (identical(r$tinterval, 1)) " tinterval = 1," else "", r$iter, r$chains),
      "summary(dsem)",
      "mlts::mlts_standardized(dsem, what = \"within\")   # within-person standardised effects (Schuurman et al., 2016)", "")
  }
  out
}

# ── Latent network (psychonetrics) for the CFA page ───────────────────────────

# How factors relate uniquely: partial correlations between latent variables, each holding the
# others constant (latent network model; Epskamp, Rhemtulla & Borsboom, 2017). With pruning,
# psychonetrics removes links that are not clearly different from zero and refits. Without
# psychonetrics, or when the CFA has extra lines that the network model cannot carry over,
# the full network is computed from the fitted CFA itself.
latent_network <- function(cfa_fit, df, latent_vars, ordinal_cols = character(0), prune = TRUE) {
  saturated <- function(note) {
    psi <- lavaan::lavInspect(cfa_fit, "cor.lv")
    lv <- intersect(names(latent_vars), rownames(psi))
    psi <- psi[lv, lv, drop = FALSE]
    pcor <- -stats::cov2cor(solve(psi)); diag(pcor) <- 0
    list(matrix = pcor, method = "Saturated: \u2212standardised inverse of the CFA's latent correlation matrix", note = note)
  }
  items <- unlist(latent_vars, use.names = FALSE)
  simple <- length(lavaan::lavNames(cfa_fit, "lv")) == length(latent_vars) && !anyDuplicated(items) &&
    !any(grepl("~~", lavaan::lavInspect(cfa_fit, "call")$model %||% "")) && length(latent_vars) >= 3
  if (!prune || !simple || !requireNamespace("psychonetrics", quietly = TRUE))
    return(saturated(if (!prune) NULL else if (!requireNamespace("psychonetrics", quietly = TRUE))
      "Install the psychonetrics package to remove links that are not clearly supported."
      else "Links are not pruned because this model has extra lines (or fewer than three factors) that the network model cannot carry over."))
  lambda <- sapply(latent_vars, function(s) as.integer(items %in% s)); rownames(lambda) <- items
  ordered <- intersect(items, ordinal_cols)
  fitted <- tryCatch(suppressWarnings({
    m <- psychonetrics::lnm(df[items], lambda = lambda, vars = items, latents = names(latent_vars),
                            ordered = ordered, estimator = if (length(ordered)) "DWLS" else "FIML", verbose = FALSE)
    m <- psychonetrics::runmodel(m, verbose = FALSE)
    psychonetrics::runmodel(psychonetrics::prune(m, alpha = .01, verbose = FALSE), verbose = FALSE)
  }), error = function(e) NULL)
  if (is.null(fitted)) return(saturated("The pruned network could not be estimated, so all links are shown."))
  omega <- psychonetrics::getmatrix(fitted, "omega_zeta")
  dimnames(omega) <- list(names(latent_vars), names(latent_vars))
  list(matrix = omega, method = sprintf("Latent network model (psychonetrics, %s), edges pruned at \u03b1 = .01", if (length(ordered)) "DWLS" else "FIML"), note = NULL)
}

explain_latent_network <- function(net) {
  m <- net$matrix
  pairs <- which(upper.tri(m), arr.ind = TRUE)
  zero <- pairs[abs(m[pairs]) < .005, , drop = FALSE]
  cor_note <- finding("info", "Edges are partial correlations among latent variables",
    plain = "A line shows that two constructs go together even after the other constructs are taken into account.", refs = "epskamp_lnm")
  out <- list(cor_note)
  if (nrow(zero)) out <- c(out, list(finding("ok",
    paste0("Pruned to zero: ", paste(sprintf("%s\u2013%s", rownames(m)[zero[, 1]], colnames(m)[zero[, 2]]), collapse = ", ")),
    plain = "These pairs have no link of their own: their correlation runs through the other constructs.")))
  if (!is.null(net$note)) out <- c(out, list(finding("info", net$note)))
  out
}
