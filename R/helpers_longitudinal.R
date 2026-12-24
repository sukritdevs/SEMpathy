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

# The confirmed study design in words.
design_label <- function(design) {
  switch(design$type %||% "",
    cross = "Cross-sectional (each person answered once).",
    panel = sprintf("Panel data, %d waves.", as.integer(design$waves)),
    diary = "Diary or experience-sampling data (many measurements per person).",
    "Not confirmed.")
}

# ── Items measured at several waves ───────────────────────────────────────────

# Columns whose name marks a wave, before or after the item name: stress1_t1, s2.w3, sleep_q1_wave2,
# T2_stress1. A marker letter (t, w, wave, time, tp) and a separator are required, because plain
# trailing digits are how items are numbered. Returns col, item (the name without the wave), wave.
wave_columns <- function(cols) {
  suf <- regmatches(cols, regexec("^(.+?)[_.\\s-](?:t|w|wave|time|tp)[_.]?([0-9]{1,2})$", cols, ignore.case = TRUE, perl = TRUE))
  pre <- regmatches(cols, regexec("^(?:t|w|wave|time|tp)([0-9]{1,2})[_.\\s-](.+)$", cols, ignore.case = TRUE, perl = TRUE))
  item <- rep(NA_character_, length(cols)); wave <- rep(NA_integer_, length(cols))
  for (i in seq_along(cols)) {
    if (length(suf[[i]]) == 3) { item[i] <- suf[[i]][2]; wave[i] <- as.integer(suf[[i]][3]) }
    else if (length(pre[[i]]) == 3) { item[i] <- pre[[i]][3]; wave[i] <- as.integer(pre[[i]][2]) }
  }
  ok <- !is.na(item)
  data.frame(col = cols[ok], item = item[ok], wave = wave[ok], stringsAsFactors = FALSE)
}

# Scales that were defined at several waves: factors whose items are the same items measured at
# different waves. Returns, per repeated scale, its factors in wave order, the waves, and for each
# item its column at every wave. Factors that do not repeat are left out.
longitudinal_scale_map <- function(latent_vars) {
  if (!length(latent_vars)) return(list())
  info <- lapply(names(latent_vars), function(f) {
    wc <- wave_columns(latent_vars[[f]])
    if (nrow(wc) != length(latent_vars[[f]]) || length(unique(wc$wave)) != 1) return(NULL)
    list(factor = f, wave = wc$wave[1], items = stats::setNames(wc$col, wc$item), key = paste(sort(wc$item), collapse = "|"))
  })
  info <- Filter(Negate(is.null), info)
  if (!length(info)) return(list())
  keys <- vapply(info, `[[`, "", "key")
  out <- list()
  for (k in unique(keys)) {
    grp <- info[keys == k]
    waves <- vapply(grp, `[[`, 0L, "wave")
    if (length(grp) < 2 || anyDuplicated(waves)) next
    grp <- grp[order(waves)]
    item_names <- names(grp[[1]]$items)
    stem <- sub("[_.\\s-]*(t|w|wave|time|tp)?[_.]?[0-9]{1,2}$", "", grp[[1]]$factor, ignore.case = TRUE, perl = TRUE)
    if (!nzchar(stem)) stem <- grp[[1]]$factor
    out[[stem]] <- list(factors = vapply(grp, `[[`, "", "factor"), waves = sort(waves),
                        items = lapply(stats::setNames(item_names, item_names), function(it) vapply(grp, function(g) unname(g$items[it]), "")))
  }
  out
}

# The same item at different waves shares content that the factor does not explain (its specific
# wording), so its residuals are allowed to covary across waves (Widaman, Ferrer & Conger, 2010).
longitudinal_residual_covs <- function(latent_vars) {
  map <- longitudinal_scale_map(latent_vars)
  unlist(lapply(map, function(m) unlist(lapply(m$items, function(cols) {
    pr <- utils::combn(cols, 2)
    sprintf("%s ~~ %s", lavaan_safe_name(pr[1, ]), lavaan_safe_name(pr[2, ]))
  }), use.names = FALSE)), use.names = FALSE)
}

# Reliability of each repeated scale at each wave, from run_reliability()'s table: one row per scale,
# one column per wave (omega, or alpha when omega is not available).
reliability_by_wave <- function(rel, map) {
  if (!length(map) || is.null(rel) || !is.null(rel$Error)) return(NULL)
  waves <- sort(unique(unlist(lapply(map, `[[`, "waves"))))
  rows <- lapply(names(map), function(stem) {
    m <- map[[stem]]
    vals <- vapply(waves, function(w) {
      f <- m$factors[match(w, m$waves)]
      r <- rel[rel$Factor == f, ]
      if (is.na(f) || !nrow(r)) return("\u2014")
      om <- r$Omega[1]; al <- r$Alpha[1]
      if (is.finite(om %||% NA)) sprintf("\u03c9 = %s", num0(om, 2)) else if (is.finite(al %||% NA)) sprintf("\u03b1 = %s", num0(al, 2)) else "\u2014"
    }, "")
    as.data.frame(as.list(c(Scale = stem, stats::setNames(vals, paste("Wave", waves)))), check.names = FALSE, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# Longitudinal measurement invariance of one repeated scale: configural, metric (loadings), scalar
# (intercepts; thresholds too for ordinal items) and strict (residual variances) across waves, with
# the same item's residuals covarying across waves (Widaman et al., 2010; Liu et al., 2017, for
# ordinal items). Fitted with semTools::measEq.syntax; returns the same shape as run_invariance_tests().
run_longitudinal_invariance <- function(map_entry, df, ordinal_cols, estimator, missing_method) {
  if (!requireNamespace("semTools", quietly = TRUE)) stop("The semTools package is not installed.")
  facs <- map_entry$factors
  model <- paste(vapply(seq_along(facs), function(k)
    sprintf("%s =~ %s", facs[k], paste(vapply(map_entry$items, `[`, "", k), collapse = " + ")), ""), collapse = "\n")
  cols <- unlist(map_entry$items, use.names = FALSE)
  ord <- intersect(ordinal_cols %||% character(0), cols)
  categorical <- length(ord) > 0
  steps <- if (categorical) list(config = "", metric = c("thresholds", "loadings"), scalar = c("thresholds", "loadings", "intercepts"),
                                 strict = c("thresholds", "loadings", "intercepts", "residuals"))
           else list(config = "", metric = "loadings", scalar = c("loadings", "intercepts"), strict = c("loadings", "intercepts", "residuals"))
  # For ordinal items, metric also fixes the thresholds: Wu & Estabrook (2016) show loadings alone are
  # not testable without them.
  fit_step <- function(eq) tryCatch(suppressWarnings(suppressMessages(semTools::measEq.syntax(model, data = df,
      ordered = if (categorical) ord else NULL, parameterization = if (categorical) "theta" else "delta",
      ID.fac = "std.lv", ID.cat = "Wu.Estabrook.2016", longFacNames = list(scale = facs), longIndNames = map_entry$items,
      long.equal = eq, auto = "all", estimator = estimator,
      missing = if (categorical && missing_method %in% c("ml", "fiml")) "pairwise" else missing_method, return.fit = TRUE))),
    error = function(e) list(error = friendly_fit_error(conditionMessage(e), estimator, missing_method)))
  fits <- lapply(steps, fit_step)
  list(config = fits$config, metric = fits$metric, scalar = fits$scalar, strict = fits$strict,
       group_var = NULL, waves = map_entry$waves, model = model, type = "longitudinal", categorical = categorical)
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
#   cross      the cross-lagged effects to estimate, as "from->to"; NULL: all of them. Each
#              measure always predicts itself at the next wave (the autoregressive effect); a
#              cross-lagged effect left out is fixed at zero.
build_panel_model <- function(series, model = c("riclpm", "clpm"), stationary = TRUE, cross = NULL) {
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
    from_k <- k[k == to | is.null(cross) | paste0(k, "->", to) %in% cross]
    rhs <- vapply(from_k, function(from) {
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
fit_panel_models <- function(df, series, stationary = TRUE, estimator = "MLR", missing = "fiml", cross = NULL) {
  fit_one <- function(model) tryCatch(
    lavaan::lavaan(build_panel_model(series, model, stationary, cross), data = df, estimator = estimator,
                   missing = missing, meanstructure = TRUE, int.ov.free = TRUE),
    error = function(e) list(error = conditionMessage(e)))
  out <- list(riclpm = suppressWarnings(fit_one("riclpm")), clpm = suppressWarnings(fit_one("clpm")),
              series = series, stationary = stationary, estimator = estimator, missing = missing, cross = cross,
              n = nrow(df), waves = length(series[[1]]))
  if (is_lav(out$riclpm) && is_lav(out$clpm))
    out$comparison <- tryCatch(lavaan::lavTestLRT(out$riclpm, out$clpm), error = function(e) NULL)
  # Equal lagged effects over waves is a hypothesis: test it against the model with free effects
  # (Mulder & Hamaker, 2021). Needs at least three waves, so that there are two intervals.
  if (stationary && out$waves >= 3 && is_lav(out$riclpm)) {
    free <- suppressWarnings(tryCatch(
      lavaan::lavaan(build_panel_model(series, "riclpm", FALSE, cross), data = df, estimator = estimator,
                     missing = missing, meanstructure = TRUE, int.ov.free = TRUE),
      error = function(e) NULL))
    if (is_lav(free) && isTRUE(lavaan::lavInspect(free, "converged")))
      out$time_invariance <- tryCatch(lavaan::lavTestLRT(free, out$riclpm), error = function(e) NULL)
  }
  out
}

# Random intercepts whose variance does not differ from zero (one-sided z test): the measure has
# no stable between-person part, and its random intercept is redundant (Mulder & Hamaker, 2021).
panel_flat_intercepts <- function(fit, series) {
  if (!is_lav(fit)) return(character(0))
  p <- safe_estimates(fit)
  hit <- vapply(names(series), function(v) {
    r <- p[p$op == "~~" & p$lhs == paste0("RI_", v) & p$rhs == paste0("RI_", v), ]
    nrow(r) == 1 && !is.na(r$z) && stats::pnorm(r$z, lower.tail = FALSE) >= .05
  }, logical(1))
  names(series)[hit]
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
  if (!is.null(res$time_invariance)) {
    ti <- res$time_invariance
    d <- utils::tail(ti[["Chisq diff"]], 1); ddf <- utils::tail(ti[["Df diff"]], 1); pv <- utils::tail(ti[["Pr(>Chisq)"]], 1)
    if (!is.na(pv)) out$invariance <- finding(if (pv < .05) "attention" else "ok",
      sprintf("Equal lagged effects across waves: \u0394\u03c7\u00b2(%d) = %s, %s", as.integer(ddf), num(d), pval(pv)),
      if (pv < .05) "Constraining the lagged effects to be equal fits significantly worse: the within-person dynamics change over the study."
      else "The constraint holds. It only makes sense if the waves are about equally far apart.",
      if (pv < .05) "Untick the equal-effects option and report the effects per interval." else NULL, refs = "mulder_hamaker",
      plain = if (pv < .05) "The effects are not the same from one wave to the next." else "The effects can be treated as the same from one wave to the next.")
  }
  flat <- panel_flat_intercepts(res$riclpm, res$series)
  if (length(flat)) out$flat <- finding("info", sprintf("No clear stable between-person differences in %s", paste(flat, collapse = ", ")),
    "The random-intercept variance does not differ from zero, so the random intercept is redundant for this measure; fixing it to zero gives the same lagged effects.",
    refs = "mulder_hamaker", plain = "People fluctuate around the same average on this measure, so the RI-CLPM and CLPM tell a similar story for it.")
  c(out, list(finding("info", "Effects are specific to the measurement interval",
    "A cause that varies over time and affects both measures (stress, illness, a change of school) can also produce within-person cross-lagged effects where none exist; the random intercepts remove only stable confounders.",
    refs = "sorjonen_2026",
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
  # Epskamp (2020): prune at alpha = .01, then add edges back while BIC improves (pruning alone finds
  # too few true edges in his simulations).
  if (!is.null(prune_alpha)) {
    mod <- psychonetrics::runmodel(psychonetrics::prune(mod, alpha = prune_alpha, verbose = FALSE), verbose = FALSE)
    mod <- tryCatch(psychonetrics::stepup(mod, criterion = "bic", verbose = FALSE), error = function(e) mod)
  }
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

# The preset a structure corresponds to, or "custom". Presets are about random effects; which
# cross-lagged effects are estimated at all is asked separately, so an omitted effect does not count.
dsem_preset_of <- function(q, structure) {
  for (k in c("means", "dynamics", "full")) {
    ref <- dsem_structure(q, k)
    if (setequal(setdiff(ref$random, structure$zero), structure$random) && !isTRUE(structure$independent)) return(k)
  }
  "custom"
}

# The cross-lagged parameters of a DSEM as from/to pairs of the measures.
dsem_cross_map <- function(vars) {
  cross <- dsem_param_names(length(vars))$cross
  if (!length(cross)) return(data.frame(param = character(0), from = character(0), to = character(0)))
  eff <- sub("^Cross-lag ", "", dsem_effects(list(summary = data.frame(Param = cross), vars = vars))$Effect)
  parts <- strsplit(eff, " \u2192 ")
  data.frame(param = cross, from = vapply(parts, `[`, "", 1), to = vapply(parts, `[`, "", 2), stringsAsFactors = FALSE)
}

# The mlts_model() arguments for a structure.
# Person-level variables: `covariates` predict every random effect, `outcomes` are regressed on
# every random effect (Hamaker et al., 2018, did both with depression and neuroticism).
dsem_model_args <- function(q, structure, covariates = NULL, outcomes = NULL) {
  names <- dsem_param_names(q)
  fixed <- setdiff(c(names$phi, names$lnsigma), c(structure$random, structure$zero))
  list(q = q, fix_dynamics = FALSE, fix_inno_vars = FALSE,
       ranef_zero = if (length(fixed)) fixed, fixef_zero = if (length(structure$zero)) structure$zero,
       inno_covs_zero = isTRUE(structure$independent),
       ranef_pred = if (length(covariates)) as.character(covariates), out_pred = if (length(outcomes)) as.character(outcomes))
}

# mlts 2.0.1 only samples a model with outcomes of random effects when every within-level
# parameter is random: with any parameter fixed, Stan stops with "no more scalars to read"
# (checked on mlts's own ts_data). SEMpathy offers outcomes only for that structure.
dsem_all_random <- function(q, structure) {
  names <- dsem_param_names(q)
  setequal(structure$random, c(names$phi, names$lnsigma)) && !length(structure$zero) && !isTRUE(structure$independent)
}

# Numeric columns that hold one value per person (measured once): candidates for predictors or
# outcomes of the random effects.
person_level_columns <- function(df, id, exclude = character(0)) {
  if (is.null(df) || is.null(id) || !id %in% names(df)) return(character(0))
  cols <- setdiff(names(df)[vapply(df, is.numeric, logical(1))], c(id, exclude))
  Filter(function(col) {
    x <- df[[col]]
    within <- tapply(x, df[[id]], function(v) length(unique(v[!is.na(v)])) <= 1)
    between <- tapply(x, df[[id]], function(v) v[!is.na(v)][1])
    all(within) && sum(!is.na(between)) >= 3 && length(unique(stats::na.omit(between))) > 1
  }, cols)
}

# Several prompts a day: the beep number runs on across days (restarting it each day is also
# accepted and converted), and mlts adds `overnight` missing rows after each day so that no lag
# spans a night (Asparouhov et al., 2018). Days are counted from each person's first day.
dsem_running_beep <- function(id, day, beep) {
  day <- as.numeric(day); beep <- as.numeric(beep)
  first <- stats::ave(day, id, FUN = function(d) min(d, na.rm = TRUE))
  day_index <- day - first + 1
  restarts <- any(tapply(beep, id, anyDuplicated) > 0)
  if (!restarts) return(list(day = day_index, beep = stats::ave(beep, id, FUN = function(b) b - min(b, na.rm = TRUE) + 1), restarts = FALSE))
  per_day <- max(beep, na.rm = TRUE)
  list(day = day_index, beep = (day_index - 1) * per_day + beep, restarts = TRUE, per_day = per_day)
}

# Short description, e.g. for the method log and the APA line.
dsem_structure_label <- function(result) {
  structure <- result$structure %||% dsem_structure(length(result$vars), result$preset %||% "means")
  q <- length(result$vars)
  preset <- dsem_preset_of(q, structure)
  if (preset != "custom") return(paste0(tolower(DSEM_PRESETS[[preset]]$label),
    if (length(structure$zero)) paste0("; ", paste(vapply(structure$zero, dsem_symbol, "", html = FALSE), collapse = ", "), " = 0")))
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
  # Person-level regressions: b_<random effect>.ON.<covariate>, b_<outcome>.ON.<random effect>,
  # alpha_<outcome> and sigma_<outcome>; written as arrows, predictor first.
  esc <- if (html) function(x) htmltools::htmlEscape(x) else identity
  if (grepl("\\.ON\\.", param)) {
    parts <- strsplit(sub("^b_", "", param), ".ON.", fixed = TRUE)[[1]]
    sym <- function(x) if (is.na(dsem_param_type(x)) || grepl("^(re_pred|out_pred|alpha_out|sigma_out)$", dsem_param_type(x))) esc(x) else dsem_symbol(x, html)
    return(paste0(sym(parts[2]), " \u2192 ", sym(parts[1])))
  }
  if (grepl("^alpha_", param)) return(paste0("\u03b1(", esc(sub("^alpha_", "", param)), ")"))
  if (identical(dsem_param_type(param), "sigma_out")) return(paste0("\u03c3(", esc(sub("^sigma_", "", param)), ")"))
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
    plain = "Whether people who differ on one parameter also differ on another."),
  re_pred = list(kind = "Predictor of a random effect", symbol = "x \u2192 \u03c6<sub><em>i</em></sub>", level = "Between",
    def = "Regression of a person-specific parameter on a person-level variable (grand-mean centred): the expected difference in the parameter per unit of the variable. The random-effect SD is then a residual SD.",
    plain = "Whether people who score higher on this variable have, for example, more carry-over."),
  out_pred = list(kind = "Random effect predicting an outcome", symbol = "\u03c6<sub><em>i</em></sub> \u2192 y", level = "Between",
    def = "Regression of a person-level outcome on the person-specific parameters, all entered together, so each coefficient holds the others constant. The parameters are latent, so their uncertainty is carried into the regression.",
    plain = "Whether people whose days work differently also differ on this outcome."),
  alpha_out = list(kind = "Outcome intercept", symbol = "\u03b1(y)", level = "Between",
    def = "Intercept of the person-level outcome regression.", plain = "The outcome's expected value at the average of the person parameters."),
  sigma_out = list(kind = "Outcome residual SD", symbol = "\u03c3(y)", level = "Between",
    def = "Residual SD of the person-level outcome after the person parameters.", plain = "How much of the outcome the person parameters leave unexplained.")
)

dsem_param_type <- function(param) {
  random_effect <- "^(mu_[0-9]+|phi\\(1\\)_[0-9]+|ln\\.sigma2_[0-9]+)$"
  if (grepl("\\.ON\\.", param)) return(if (grepl(random_effect, sub("\\.ON\\..*", "", sub("^b_", "", param)))) "re_pred" else "out_pred")
  if (grepl("^alpha_", param)) return("alpha_out")
  if (grepl("^r_", param)) "r_re"
  else if (grepl("^sigma_mu_", param)) "sigma_mu"
  else if (grepl("^sigma_phi", param)) "sigma_phi"
  else if (grepl("^sigma_ln", param)) "sigma_lnsigma"
  else if (grepl("^sigma_[0-9]+$", param)) "sigma"
  else if (grepl("^mu_", param)) "mu"
  else if (grepl("^ln\\.sigma2_", param)) "lnsigma"
  else if (grepl("^r\\.zeta_", param)) "r_zeta"
  else if (grepl("^phi\\(1\\)_", param)) { d <- sub(".*_", "", param); if (substr(d, 1, 1) == substr(d, 2, 2)) "phi_auto" else "phi_cross" }
  else if (grepl("^sigma_", param)) "sigma_out"
  else NA_character_
}

DSEM_RUNS <- list(quick = list(label = "2 chains \u00d7 1,000", chains = 2, iter = 1000),
                  report = list(label = "4 chains \u00d7 4,000", chains = 4, iter = 4000))

# Everything the background job needs, as plain values.
# `run` is a key of DSEM_RUNS, or list(chains, iter) for a custom length.
# `day`: optional column of days when there are several prompts a day (`time` is then the beep);
# `overnight`: missing rows added between days. `covariates` / `outcomes`: person-level columns.
dsem_job_spec <- function(df, id, time, vars, preset = "means", run = "quick", structure = NULL,
                          day = NULL, overnight = 1, covariates = NULL, outcomes = NULL, censor_floor = FALSE) {
  stopifnot(preset %in% names(DSEM_PRESETS), length(vars) >= 1)
  structure <- structure %||% dsem_structure(length(vars), if (preset == "custom") "means" else preset)
  length_of_run <- if (is.list(run)) run else DSEM_RUNS[[run]]
  stopifnot(!is.null(length_of_run), length_of_run$chains >= 2, length_of_run$iter >= 200)
  if (!is.null(day) && !nzchar(day)) day <- NULL
  person_cols <- setdiff(unique(c(covariates, outcomes)), c(id, time, day, vars))
  data <- df[, c(id, time, day, vars, person_cols)]
  names(data)[1:2] <- c("id", "time")
  if (!is.null(day)) {
    names(data)[3] <- "day"
    beeps <- dsem_running_beep(data$id, data$day, data$time)
    data$day <- beeps$day; data$time <- beeps$beep
  }
  per_day <- if (!is.null(day) && isTRUE(beeps$restarts)) beeps$per_day
  data <- data[order(data$id, data$time), ]
  c(list(data = data, vars = vars, preset = dsem_preset_of(length(vars), structure), structure = structure,
         # mlts 2.0.1 samples outcomes of random effects only when every parameter is random; otherwise
         # they are estimated afterwards from plausible values of the person parameters. The outcome then
         # enters the model as a predictor of the random effects, so that the plausible values are drawn
         # given the outcome: plausible values drawn without a variable bias its later regression toward
         # zero (Asparouhov & Muthen, 2010). Those helper rows are left out of the reported results.
         model_args = c(dsem_model_args(length(vars), structure,
                                        unique(c(covariates, if (!dsem_all_random(length(vars), structure)) outcomes)),
                                        if (dsem_all_random(length(vars), structure)) outcomes),
                        list(censor_left = if (isTRUE(censor_floor)) min(vapply(vars, function(v) min(df[[v]], na.rm = TRUE), 0)))),
         outcomes_pv = if (length(outcomes) && !dsem_all_random(length(vars), structure)) outcomes,
         censor_left = if (isTRUE(censor_floor)) min(vapply(vars, function(v) min(df[[v]], na.rm = TRUE), 0)),
         tinterval = if (is.null(day)) dsem_tinterval(data$time),
         day = !is.null(day), overnight = if (!is.null(day)) as.integer(overnight), beeps_per_day = per_day,
         covariates = covariates, outcomes = outcomes),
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
# `r2`: the function that computes the within-person R² (dsem_within_r2). The child process does
# not have SEMpathy loaded, so the caller passes it in.
run_dsem_job <- function(spec, r2 = NULL, pv = NULL) {
  model <- do.call(mlts::mlts_model, Filter(Negate(is.null), spec$model_args))
  # mlts's prior for each grand mean is Normal(0, 10). When a measure's observed mean lies in that
  # prior's outer tails (mlts warns in that case: p < .10 either side), the prior would pull the
  # means towards 0, so it is centred on the observed mean instead, with the same width.
  prior_moved <- character(0)
  for (k in seq_along(spec$vars)) {
    row <- which(model$Param == paste0("mu_", k))
    if (!length(row)) next
    m <- mean(spec$data[[spec$vars[k]]], na.rm = TRUE)
    p <- stats::pnorm(m, model$prior_location[row], model$prior_scale[row])
    if (p < .10 || p > .90) { model$prior_location[row] <- m; prior_moved <- c(prior_moved, spec$vars[k]) }
  }
  timing <- if (isTRUE(spec$day)) list(beep = "time", days = "day", n_overnight_NAs = spec$overnight)
            else list(time = "time", tinterval = spec$tinterval)
  fit <- do.call(mlts::mlts_fit, c(list(model = model, data = spec$data, id = "id", ts = spec$vars), Filter(Negate(is.null), timing),
                 list(iter = spec$iter, chains = spec$chains, cores = min(spec$chains, max(1, parallel::detectCores() - 1)),
                      refresh = max(1, spec$iter %/% 20), seed = 2026, monitor_person_pars = TRUE,
                      print_message = FALSE, print_warning = FALSE)))
  divergent <- tryCatch(sum(rstan::get_divergent_iterations(fit$stanfit)), error = function(e) NA_integer_)
  # Within-person standardised lagged effects as mlts computes them: each person's effect in every
  # draw times the ratio of that person's observed SDs, then averaged over persons (Schuurman et al.,
  # 2016). Needs the person parameters.
  std <- tryCatch(mlts::mlts_standardized(fit, what = "within")[[1]], error = function(e) NULL)
  r2 <- r2 %||% get0("dsem_within_r2", mode = "function")
  within_r2 <- if (is.function(r2)) tryCatch(r2(fit), error = function(e) NULL)
  pv <- pv %||% get0("dsem_outcomes_pv", mode = "function")
  outcome_rows <- if (length(spec$outcomes_pv) && is.function(pv)) tryCatch(pv(fit, spec), error = function(e) NULL)
  # Posterior predictive check (mlts, marked developmental there), kept as a small PNG: the ggplot
  # object holds every draw and is tens of MB.
  ppc_png <- tryCatch({
    g <- mlts::mlts_pp_check(fit)
    f <- tempfile(fileext = ".png")
    grDevices::png(f, width = 1600, height = 900, res = 160); print(g); grDevices::dev.off()
    readBin(f, "raw", file.size(f))
  }, error = function(e) NULL)
  # Trace plots: the post-warm-up draws of the population parameters, thinned to at most 500 per chain.
  draws <- fit$posteriors
  keep <- unique(round(seq(1, dim(draws)[1], length.out = min(500, dim(draws)[1]))))
  # The Stan object is large and only needed for diagnostics already taken.
  summary <- fit$pop.pars.summary
  # Outcomes used only to condition the plausible values are not predictors the user asked for.
  helper <- setdiff(spec$outcomes_pv, spec$covariates)
  if (length(helper)) summary <- summary[!grepl(sprintf("\\.ON\\.(%s)$", paste(helper, collapse = "|")), summary$Param), , drop = FALSE]
  if (!is.null(outcome_rows)) summary <- rbind(summary[, intersect(names(summary), names(outcome_rows)), drop = FALSE],
                                               outcome_rows[, intersect(names(summary), names(outcome_rows)), drop = FALSE])
  list(summary = summary, divergent = divergent, outcomes_method = if (!is.null(outcome_rows)) "plausible values",
       ppc_png = ppc_png, censor_left = spec$censor_left, prior_moved = prior_moved, vars = spec$vars, preset = spec$preset, structure = spec$structure,
       chains = spec$chains, iter = spec$iter, people = length(unique(spec$data$id)), rows = nrow(spec$data),
       tinterval = spec$tinterval, day = isTRUE(spec$day), overnight = spec$overnight, beeps_per_day = spec$beeps_per_day,
       covariates = spec$covariates, outcomes = spec$outcomes,
       std_within = std, r2_within = within_r2, trace = draws[keep, , , drop = FALSE])
}

# Person-level outcomes regressed on the person parameters in a second step: for each of `draws`
# posterior draws, the outcome is regressed on that draw's person parameters, and the estimates are
# pooled with Rubin's rules, so the uncertainty in the person parameters is carried into the
# result (plausible values, as in Mplus). Used when mlts cannot include the outcomes in the model.
# Rows in the shape of mlts's summary; written without SEMpathy helpers (it runs in the child process).
dsem_outcomes_pv <- function(fit, spec, draws = 50) {
  re <- mlts:::mlts_model_eval(fit$model)$re_pars
  N <- fit$standata$N
  ids <- levels(factor(spec$data$id))                       # mlts numbers persons in this order
  all_draws <- as.matrix(fit$stanfit)
  pick <- unique(round(seq(1, nrow(all_draws), length.out = min(draws, nrow(all_draws)))))
  rows <- list()
  for (o in spec$outcomes_pv) {
    y <- vapply(ids, function(i) { v <- spec$data[[o]][spec$data$id == i]; v <- v[!is.na(v)]; if (length(v)) v[1] else NA_real_ }, 0)
    est <- list(); var <- list()
    for (d in pick) {
      X <- sapply(seq_len(nrow(re)), function(k) all_draws[d, sprintf("b_free[%d,%d]", seq_len(N), re$par_no[k])])
      colnames(X) <- re$Param
      m <- stats::lm(y ~ X)
      est[[length(est) + 1]] <- stats::coef(m); var[[length(var) + 1]] <- diag(stats::vcov(m))
    }
    Q <- do.call(rbind, est); U <- do.call(rbind, var)
    m <- nrow(Q); qbar <- colMeans(Q); ubar <- colMeans(U); b <- apply(Q, 2, stats::var)
    total <- ubar + (1 + 1 / m) * b
    dfr <- (m - 1) * (1 + ubar / ((1 + 1 / m) * b))^2
    lab <- c(paste0("alpha_", o), sprintf("b_%s.ON.%s", o, re$Param))
    q <- stats::qt(.975, pmax(dfr, 3))
    rows[[o]] <- data.frame(Param = lab, Type = "Outcome prediction (plausible values)", mean = qbar, sd = sqrt(total),
                            `2.5%` = qbar - q * sqrt(total), `97.5%` = qbar + q * sqrt(total), Rhat = NA_real_,
                            Bulk_ESS = NA_real_, Tail_ESS = NA_real_, check.names = FALSE, row.names = NULL)
  }
  do.call(rbind, rows)
}

# Within-person R² (Hamaker et al., 2018; Mplus reports it with the standardised results): for each
# person in each draw, 1 minus the innovation variance over the model-implied within-person variance
# of the stationary VAR(1), vec(Σw) = (I − Φ⊗Φ)⁻¹ vec(Σζ); then averaged over persons in each draw.
# Draws in which a person's Φ is not stationary leave that person out of that draw. Written without
# SEMpathy helpers because it runs in the job's child process.
dsem_within_r2 <- function(fit, max_draws = 1000) {
  sf <- fit$stanfit
  q <- fit$standata$D
  labels <- fit$param.labels
  stan_of <- function(param) { s <- labels$Param_stan[labels$Param == param]; if (length(s)) s[1] else NA_character_ }
  infos <- mlts:::mlts_model_eval(fit$model)
  re <- infos$re_pars
  all_draws <- as.matrix(sf)
  pick <- unique(round(seq(1, nrow(all_draws), length.out = min(max_draws, nrow(all_draws)))))
  all_draws <- all_draws[pick, , drop = FALSE]
  N <- fit$standata$N
  person <- function(param) {         # draws x N matrix for a random parameter, NULL when fixed
    k <- re$par_no[re$Param == param]
    if (!length(k)) return(NULL)
    all_draws[, sprintf("b_free[%d,%d]", seq_len(N), k[1]), drop = FALSE]
  }
  fixed <- function(param) { s <- stan_of(param); if (is.na(s) || !s %in% colnames(all_draws)) NULL else all_draws[, s] }
  D <- nrow(all_draws)
  phi <- array(0, c(D, N, q, q)); sd <- array(NA_real_, c(D, N, q)); cor <- array(0, c(q, q, D))
  for (k in seq_len(q)) for (l in seq_len(q)) {
    p <- sprintf("phi(1)_%d%d", k, l)
    r <- person(p)
    if (!is.null(r)) phi[, , k, l] <- r else { f <- fixed(p); if (!is.null(f)) phi[, , k, l] <- f }
  }
  for (k in seq_len(q)) {
    r <- person(sprintf("ln.sigma2_%d", k))
    sd[, , k] <- if (!is.null(r)) sqrt(exp(r)) else fixed(sprintf("sigma_%d", k))
  }
  if (q > 1) for (k in 1:(q - 1)) for (l in (k + 1):q) {
    f <- fixed(sprintf("r.zeta_%d%d", k, l))
    if (!is.null(f)) { cor[k, l, ] <- f; cor[l, k, ] <- f }
  }
  for (k in seq_len(q)) cor[k, k, ] <- 1
  r2 <- array(NA_real_, c(D, N, q))
  I <- diag(q * q)
  for (d in seq_len(D)) for (i in seq_len(N)) {
    Phi <- matrix(phi[d, i, , ], q, q)
    if (max(Mod(eigen(Phi, only.values = TRUE)$values)) >= 1) next
    s <- sd[d, i, ]
    Sz <- cor[, , d] * outer(s, s)
    Sw <- matrix(solve(I - kronecker(Phi, Phi), as.vector(Sz)), q, q)
    r2[d, i, ] <- 1 - diag(Sz) / diag(Sw)
  }
  average <- apply(r2, c(1, 3), mean, na.rm = TRUE)     # draws x q
  per_person <- apply(r2, c(2, 3), mean, na.rm = TRUE)  # N x q
  data.frame(Variable = seq_len(q), Estimate = colMeans(average, na.rm = TRUE),
             SD = apply(average, 2, stats::sd, na.rm = TRUE),
             Lower = apply(average, 2, stats::quantile, .025, na.rm = TRUE),
             Upper = apply(average, 2, stats::quantile, .975, na.rm = TRUE),
             PersonMin = apply(per_person, 2, min, na.rm = TRUE), PersonMax = apply(per_person, 2, max, na.rm = TRUE),
             row.names = NULL)
}

# Cross-lagged effects on the within-person standardised scale, as mlts computes them (each
# person's effect in every draw scaled by that person's own observed SDs, then averaged).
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

# One line per chain over the post-warm-up draws (thinned): chains that overlap and wander around
# the same band have mixed; a chain on its own level or a slow drift means more iterations.
dsem_trace_plot <- function(trace, param, label = param) {
  x <- trace[, , param, drop = TRUE]
  if (is.null(dim(x))) x <- matrix(x, ncol = 1)
  colours <- rep(c("#33526B", "#A65A34", "#6F5F9E", "#5E8A6A"), length.out = ncol(x))
  graphics::par(mar = c(4, 4.2, 2.6, 1), family = "sans", cex.axis = .9)
  graphics::matplot(x, type = "l", lty = 1, lwd = .8, col = grDevices::adjustcolor(colours, .75),
                    xlab = "Draw (after warm-up, thinned)", ylab = label, bty = "l")
  # Legend in the top margin, clear of the lines.
  graphics::legend("bottomleft", inset = c(0, 1), xpd = TRUE, legend = paste("Chain", seq_len(ncol(x))), col = colours,
                   lty = 1, lwd = 1.5, bty = "n", horiz = TRUE, cex = .85)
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
tolower_first <- function(x) paste0(tolower(substr(x, 1, 1)), substring(x, 2))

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
      r_re = "Random-effect correlation",
      re_pred = { parts <- strsplit(sub("^b_", "", param), ".ON.", fixed = TRUE)[[1]]; sprintf("%s \u2192 %s", parts[2], tolower_first(name_of(parts[1]))) },
      out_pred = { parts <- strsplit(sub("^b_", "", param), ".ON.", fixed = TRUE)[[1]]; sprintf("%s \u2192 %s", name_of(parts[2]), parts[1]) },
      alpha_out = sprintf("Intercept %s", sub("^alpha_", "", param)),
      sigma_out = sprintf("Residual SD %s", sub("^sigma_", "", param)))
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
  lagged <- effects[effects$Type %in% c("phi_auto", "phi_cross"), ]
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
    "Each person's cross-lag is standardised in every draw with that person's observed within-person SDs (as mlts does), then averaged over persons, so effects on different scales can be compared.",
    refs = "schuurman",
    plain = "Puts both cross-lagged effects in the same units, to see which is larger.")
  r2 <- result$r2_within
  if (!is.null(r2) && nrow(r2) && all(is.finite(r2$Estimate))) out$r2 <- finding("info",
    paste0("Within-person R\u00b2 (averaged over persons): ",
           paste(sprintf("%s = %s %s", result$vars[r2$Variable], num0(r2$Estimate, 2), ci(r2$Lower, r2$Upper, 2, bounded = TRUE)), collapse = "; ")),
    paste0("Share of each person's within-person variance that the lagged effects explain, from the model-implied variance in every draw.",
           # With fixed lagged effects and innovation variances every person has the same R²: no range to give.
           if (any(r2$PersonMax - r2$PersonMin > .005)) paste0(" Persons range from ", paste(sprintf("%s to %s (%s)", num0(r2$PersonMin, 2), num0(r2$PersonMax, 2), result$vars[r2$Variable]), collapse = ", "), ".")
           else " With no random lagged effects or innovation variances it is the same for every person."),
    refs = "hamaker_2018",
    plain = "How much of the day-to-day ups and downs yesterday's values predict. The rest is new each day.")
  for (kind in c("re_pred", "out_pred")) {
    rows <- effects[effects$Type == kind, ]
    if (!nrow(rows)) next
    clear <- rows$Lower > 0 | rows$Upper < 0
    out[[kind]] <- finding(if (any(clear)) "ok" else "info",
      paste0(if (kind == "re_pred") "Person-level predictors of the random effects: " else "Random effects predicting person-level outcomes: ",
             paste(sprintf("%s = %s %s", rows$Effect, num(rows$Estimate, 3), ci(rows$Lower, rows$Upper, 3)), collapse = "; ")),
      if (kind == "re_pred") "Predictors are grand-mean centred, so the fixed effects are the values at the sample mean. With a predictor, each random-effect SD is a residual SD."
      else if (identical(result$outcomes_method, "plausible values")) "Estimated in a second step: the outcome was regressed on the person parameters in each of 50 posterior draws and the results pooled with Rubin's rules, so the uncertainty of the person parameters is carried into the intervals."
      else "All random effects enter the outcome regression together, so each coefficient holds the others constant; their uncertainty is part of the posterior.",
      refs = "hamaker_2018",
      plain = if (kind == "re_pred") "Whether people who score higher on the measured-once variable have different levels or dynamics."
              else "Whether people's usual level or carry-over goes with the outcome measured once.",
      tag = if (any(clear)) "CrI \u2260 0" else "CrI \u220b 0")
  }
  spread <- effects[effects$Type == "sigma_phi", ]
  if (nrow(spread)) out$spread <- finding("info",
    paste0("Between-person SDs of the random lagged effects: ", paste(sprintf("%s = %s", vapply(spread$Param, dsem_symbol, "", html = FALSE), num(spread$Estimate, 3)), collapse = ", ")),
    "With a fixed effect φ and SD σ, about 95% of persons' effects lie within φ ± 1.96σ, assuming normally distributed random effects.",
    plain = "People differ in how long their states linger or spill over.")
  if (length(result$prior_moved)) out$prior <- finding("info",
    sprintf("Prior for the mean of %s centred on its observed mean", paste(result$prior_moved, collapse = " and ")),
    "mlts's default Normal(0, 10) prior would sit far from these means and pull them towards 0, so it was centred on the observed grand mean, with the same width.",
    plain = "The starting guess for the average was moved to where the data are, so it does not drag the estimate.")
  if (!is.null(result$censor_left)) out$censor <- finding("info", sprintf("Floor effect modelled: scores of %s are treated as left-censored", format(result$censor_left)),
    "Values at the floor are imputed below it during estimation, so the lagged effects are not flattened by people who cannot go lower.",
    plain = "Some days are at the lowest possible score; the model allows that the true value may be lower still.")
  c(out, list(finding("info", "Within-level parameters with latent person-mean centring", refs = c("asparouhov_dsem", "hamaker_grasman"),
    plain = "DSEM separates each person's usual level from their ups and downs without the bias of subtracting the observed mean.")))
}

# Checks for diary data before anything is fitted.
diary_readiness <- function(df, id, time, vars, day = NULL, overnight = 1) {
  if (!is.null(day) && !nzchar(day)) day <- NULL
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
  skipped <- if (is.null(day)) dsem_skipped(df, id, time) else 0L
  if (!is.null(day)) {
    beeps <- dsem_running_beep(df[[id]], df[[day]], df[[time]])
    days <- tapply(beeps$day, df[[id]], function(d) length(unique(d)))
    per_day <- stats::median(tapply(df[[time]], paste(df[[id]], df[[day]]), length))
    out$days <- finding("info", sprintf("Several prompts a day: median %s days and %s prompts a day per person", format(stats::median(days)), format(per_day)),
      sprintf("%d missing %s added after each day, so no lag spans a night.%s", as.integer(overnight), if (overnight == 1) "row is" else "rows are",
              if (beeps$restarts) sprintf(" %s restarts each day, so it is counted on across days (up to %d a day).", time, beeps$per_day) else ""),
      refs = "asparouhov_dsem",
      plain = "The model should not treat last night's final prompt as the moment just before this morning's first one.")
  }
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
  floor_share <- vapply(vars, function(v) { x <- df[[v]]; mean(x == min(x, na.rm = TRUE), na.rm = TRUE) }, 0)
  if (any(floor_share > .10)) out$floor <- finding("attention",
    sprintf("Many scores at the lowest value: %s", paste(sprintf("%s %.0f%%", vars, 100 * floor_share)[floor_share > .10], collapse = ", ")),
    "A floor effect flattens the lagged effects. Consider modelling the lowest score as censored (DSEM page, Person-level and data options).")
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
      paste0("riclpm_model <- '\n", build_panel_model(res$series, "riclpm", res$stationary, res$cross), "\n'"),
      paste0("clpm_model <- '\n", build_panel_model(res$series, "clpm", res$stationary, res$cross), "\n'"),
      sprintf("riclpm <- lavaan::lavaan(riclpm_model, data = df, estimator = \"%s\", missing = \"%s\", meanstructure = TRUE, int.ov.free = TRUE)", res$estimator, res$missing),
      sprintf("clpm <- lavaan::lavaan(clpm_model, data = df, estimator = \"%s\", missing = \"%s\", meanstructure = TRUE, int.ov.free = TRUE)", res$estimator, res$missing),
      "summary(riclpm, standardized = TRUE, fit.measures = TRUE)",
      "lavaan::lavTestLRT(riclpm, clpm)", "")
  }
  if (!is.null(rv$growth_result) && is_lav(rv$growth_result$fit)) {
    g <- rv$growth_result
    out <- c(out, sprintf("# Latent growth curve (%s), lavaan::growth()", tolower(GROWTH_SHAPES[[g$shape]]$label)),
      paste0("growth_model <- '\n", build_growth_model(g$series, g$shape, g$times, covariates = g$covariates %||% character(0)), "\n'"),
      sprintf("growth_fit <- lavaan::growth(growth_model, data = df, estimator = \"%s\", missing = \"%s\")", g$estimator, g$missing),
      "summary(growth_fit, standardized = TRUE, fit.measures = TRUE)",
      "# Shapes compared from no growth upward (unconditional models)",
      sprintf("shape_fits <- lapply(c(none = '%s', linear = '%s'), function(m) lavaan::growth(m, data = df, estimator = \"%s\", missing = \"%s\"))",
              gsub("\n", "\\n", build_growth_model(g$series, "none")), gsub("\n", "\\n", build_growth_model(g$series, "linear", g$times)), g$estimator, g$missing),
      "lavaan::lavTestLRT(shape_fits$linear, shape_fits$none)",
      "sapply(shape_fits, lavaan::fitMeasures, fit.measures = c(\"cfi\", \"rmsea\", \"bic\"))", "")
  }
  if (!is.null(rv$panel_net)) {
    series <- rv$lon$series %||% rv$panel_result$series
    out <- c(out, "# Panel networks (Epskamp, 2020)",
      sprintf("design <- rbind(%s)", paste(sprintf("%s = c(%s)", names(series), vapply(series, function(s) paste0('"', s, '"', collapse = ", "), "")), collapse = ", ")),
      "net <- psychonetrics::runmodel(psychonetrics::panelgvar(df, vars = design, estimator = \"FIML\"))",
      if (isTRUE(rv$panel_net$pruned)) c("net <- psychonetrics::runmodel(psychonetrics::prune(net, alpha = 0.01))",
                                          "net <- psychonetrics::stepup(net, criterion = \"bic\")   # add edges back while BIC improves"),
      "psychonetrics::getmatrix(net, \"PDC\")                  # temporal",
      "psychonetrics::getmatrix(net, \"omega_zeta_within\")    # contemporaneous",
      "psychonetrics::getmatrix(net, \"omega_zeta_between\")   # between people", "")
  }
  if (!is.null(rv$dsem_result)) {
    r <- rv$dsem_result
    st <- r$structure %||% dsem_structure(length(r$vars), r$preset %||% "means")
    pv_outcomes <- identical(r$outcomes_method, "plausible values")
    args <- Filter(Negate(is.null), c(dsem_model_args(length(r$vars), st, unique(c(r$covariates, if (pv_outcomes) r$outcomes)),
                                                      if (!pv_outcomes) r$outcomes),
                                      list(censor_left = r$censor_left)))
    id_col <- rv$lon$id %||% "id"; beep_col <- rv$lon$time %||% "beep"; day_col <- rv$lon$day %||% "day"
    restarts <- !is.null(r$beeps_per_day)
    restart <- if (isTRUE(r$day)) c(
      "# mlts counts days from 1 and expects a prompt number that runs on across days.",
      sprintf("df$day_index <- as.numeric(df$%s) - ave(as.numeric(df$%s), df$%s, FUN = min) + 1", day_col, day_col, id_col),
      if (restarts) sprintf("df$beep_running <- (df$day_index - 1) * %d + df$%s   # %s restarts each day (up to %d a day)",
                            as.integer(r$beeps_per_day), beep_col, beep_col, as.integer(r$beeps_per_day)))
    timing <- if (isTRUE(r$day)) sprintf("beep = \"%s\", days = \"day_index\", n_overnight_NAs = %d,", if (restarts) "beep_running" else beep_col,
                                         as.integer(r$overnight %||% 1))
              else sprintf("time = \"%s\",%s", rv$lon$time %||% "time", if (identical(r$tinterval, 1)) " tinterval = 1," else "")
    out <- c(out, "# ── Longitudinal models: dynamic SEM (Asparouhov, Hamaker & Muth\u00e9n, 2018) with the mlts package ──",
      "# ranef_zero: parameters fixed to be the same for every person; fixef_zero: effects omitted",
      sprintf("dsem_model <- mlts::mlts_model(%s)", paste(sprintf("%s = %s", names(args), vapply(args, function(a)
        if (is.character(a)) if (length(a) == 1) sprintf('"%s"', a) else sprintf("c(%s)", paste0('"', a, '"', collapse = ", ")) else format(a), "")), collapse = ", ")),
      restart,
      sprintf("dsem <- mlts::mlts_fit(model = dsem_model, data = df, id = \"%s\", ts = c(%s), %s iter = %d, chains = %d,\n                       monitor_person_pars = TRUE, seed = 2026)",
              rv$lon$id %||% "id", paste0('"', r$vars, '"', collapse = ", "), timing, r$iter, r$chains),
      "summary(dsem)",
      if (pv_outcomes) sprintf("# %s: regressed on the person parameters in 50 posterior draws (as.matrix(dsem$stanfit), b_free[person, effect]) and pooled with Rubin's rules, because mlts 2.0.1 samples outcomes only when every parameter is random.",
                               paste(r$outcomes, collapse = ", ")),
      sprintf("matplot(dsem$posteriors[, , \"%s\"], type = \"l\", lty = 1)   # trace plot: one line per chain", dsem_param_names(length(r$vars))$auto[1]),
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

# ── Panel data: latent growth curves ───────────────────────────────────────────
# Each measure's waves load on an intercept and a slope (and optionally a quadratic) factor whose
# means are the average trajectory and whose variances are how much people differ around it
# (Curran, Obeidat & Losardo, 2010). With two or more measures the growth factors of all of them
# are estimated together and correlate (a parallel-process model).

GROWTH_SHAPES <- list(
  linear = list(label = "Linear", text = "A straight line: a starting level and a constant rate of change."),
  quadratic = list(label = "Quadratic", text = "A curve: change that speeds up or slows down. Needs four or more waves."),
  free = list(label = "Free (latent basis)", text = "The shape is estimated: first and last wave fixed at 0 and 1, the waves between free.")
)

# Growth-factor names that cannot clash with data columns: i_stress, s_stress, q_stress.
# shape "none" is the no-growth baseline (intercept only); equal_residuals constrains each measure's
# residual variance to be the same at every wave; covariates predict every growth factor
# (a conditional growth model; Curran et al., 2010).
build_growth_model <- function(series, shape = c("linear", "quadratic", "free", "none"), times = NULL,
                               equal_residuals = FALSE, covariates = character(0)) {
  shape <- match.arg(shape)
  waves <- unique(lengths(series))
  if (length(waves) != 1) stop("Every measure needs the same number of waves.")
  if (waves < 3) stop("A growth curve needs at least three waves.")
  if (shape == "quadratic" && waves < 4) stop("A quadratic growth curve needs at least four waves.")
  times <- times %||% (seq_len(waves) - 1)
  if (length(times) != waves) stop("Give one time score per wave.")
  lines <- character(0)
  for (v in names(series)) {
    cols <- series[[v]]
    lines <- c(lines, sprintf("i_%s =~ %s", v, paste0("1*", cols, collapse = " + ")))
    if (equal_residuals) lines <- c(lines, sprintf("%s ~~ e_%s*%s", cols, v, cols))
    if (length(covariates)) lines <- c(lines, sprintf("%s ~ %s", c(paste0("i_", v), if (shape != "none") paste0("s_", v),
                                                                   if (shape == "quadratic") paste0("q_", v)), paste(covariates, collapse = " + ")))
    if (shape == "none") next
    slope <- if (shape == "free") c(paste0("0*", cols[1]), cols[-c(1, waves)], paste0("1*", cols[waves]))
             else paste0(format(times, trim = TRUE), "*", cols)
    lines <- c(lines, sprintf("s_%s =~ %s", v, paste(slope, collapse = " + ")))
    if (shape == "quadratic") lines <- c(lines, sprintf("q_%s =~ %s", v, paste0(format(times^2, trim = TRUE), "*", cols, collapse = " + ")))
  }
  # Parallel process: the measures' residuals at the same wave covary (occasion-specific influences
  # shared by both), as is usual in multivariate growth models.
  if (length(series) > 1) for (t in seq_len(waves)) {
    at_t <- vapply(series, `[`, "", t)
    pairs <- utils::combn(at_t, 2)
    lines <- c(lines, sprintf("%s ~~ %s", pairs[1, ], pairs[2, ]))
  }
  paste(lines, collapse = "\n")
}

fit_growth <- function(df, series, shape = "linear", times = NULL, estimator = "MLR", missing = "fiml", covariates = character(0)) {
  fit_one <- function(sh, eq = FALSE, cov = covariates) tryCatch(suppressWarnings(lavaan::growth(
      build_growth_model(series, sh, times, equal_residuals = eq, covariates = cov), data = df, estimator = estimator, missing = missing)),
    error = function(e) list(error = conditionMessage(e)))
  main <- fit_one(shape)
  out <- list(fit = main, shape = shape, series = series, times = times %||% (seq_len(length(series[[1]])) - 1),
              estimator = estimator, missing = missing, n = nrow(df), covariates = covariates)
  if (!is_lav(main)) return(out)
  # The shape of change is chosen by comparing nested models, starting from no growth (Curran et al.,
  # 2010; Ghisletta & McArdle, 2012). The comparison uses the unconditional models.
  shapes <- unique(c("none", "linear", shape))
  fits <- lapply(stats::setNames(shapes, shapes), function(sh) if (sh == shape && !length(covariates)) main else fit_one(sh, cov = character(0)))
  fits <- Filter(is_lav, fits)
  out$shape_table <- do.call(rbind, lapply(names(fits), function(sh) {
    fi <- lavaan::fitMeasures(fits[[sh]], c("chisq", "df", "cfi", "rmsea", "aic", "bic"))
    data.frame(Shape = c(none = "No growth (intercept only)", GROWTH_LABELS)[[sh]], ChiSq = fi[["chisq"]], df = fi[["df"]],
               CFI = fi[["cfi"]], RMSEA = fi[["rmsea"]], AIC = fi[["aic"]], BIC = fi[["bic"]], stringsAsFactors = FALSE)
  }))
  lrt <- function(a, b) tryCatch(utils::tail(as.data.frame(lavaan::lavTestLRT(fits[[a]], fits[[b]])), 1), error = function(e) NULL)
  if (all(c("none", "linear") %in% names(fits))) out$lrt_growth <- lrt("linear", "none")
  # A non-linear shape is compared with the straight line it extends.
  if (shape != "linear" && all(c(shape, "linear") %in% names(fits))) out$comparison <- lavaan::lavTestLRT(fits[[shape]], fits[["linear"]])
  # Equal residual variances across waves, tested against free ones.
  eq <- fit_one(shape, eq = TRUE, cov = character(0))
  if (is_lav(eq) && shape %in% names(fits)) out$lrt_residuals <- tryCatch(utils::tail(as.data.frame(lavaan::lavTestLRT(fits[[shape]], eq)), 1), error = function(e) NULL)
  out
}
GROWTH_LABELS <- c(linear = "Linear", quadratic = "Quadratic", free = "Free (latent basis)")

# Means, variances and correlations of the growth factors.
growth_parameters <- function(res) {
  if (!is_lav(res$fit)) return(NULL)
  p <- lavaan::parameterEstimates(res$fit, standardized = TRUE)
  gf <- lavaan::lavNames(res$fit, "lv")
  kind <- function(x) c(i = "Intercept", s = "Slope", q = "Quadratic")[sub("_.*", "", x)]
  measure <- function(x) sub("^[isq]_", "", x)
  means <- p[p$op == "~1" & p$lhs %in% gf, ]
  vars <- p[p$op == "~~" & p$lhs %in% gf & p$lhs == p$rhs, ]
  covs <- p[p$op == "~~" & p$lhs %in% gf & p$rhs %in% gf & p$lhs != p$rhs, ]
  regs <- p[p$op == "~" & p$lhs %in% gf, ]
  cond <- length(res$covariates %||% character(0)) > 0   # with predictors, means are intercepts, variances residual
  out <- rbind(
    data.frame(Measure = measure(means$lhs), Parameter = paste("Mean", tolower(kind(means$lhs))), Estimate = means$est, SE = means$se,
               p = means$pvalue, r = NA_real_, stringsAsFactors = FALSE),
    data.frame(Measure = measure(vars$lhs), Parameter = paste("Variance", tolower(kind(vars$lhs))), Estimate = vars$est, SE = vars$se,
               p = vars$pvalue, r = NA_real_, stringsAsFactors = FALSE),
    if (nrow(covs)) data.frame(Measure = ifelse(measure(covs$lhs) == measure(covs$rhs), measure(covs$lhs), paste(measure(covs$lhs), measure(covs$rhs), sep = " \u2013 ")),
               Parameter = sprintf("Covariance %s \u2013 %s", tolower(kind(covs$lhs)), tolower(kind(covs$rhs))),
               Estimate = covs$est, SE = covs$se, p = covs$pvalue, r = covs$std.all, stringsAsFactors = FALSE),
    if (nrow(regs)) data.frame(Measure = measure(regs$lhs), Parameter = sprintf("%s on %s", kind(regs$lhs), regs$rhs),
               Estimate = regs$est, SE = regs$se, p = regs$pvalue, r = regs$std.all, stringsAsFactors = FALSE))
  if (cond) out$Parameter <- sub("^Mean ", "Intercept of the ", sub("^Variance ", "Residual variance of the ", sub("^Covariance ", "Residual covariance ", out$Parameter)))
  out
}

explain_growth <- function(res) {
  if (!is_lav(res$fit)) return(list(finding("attention", "The growth model could not be estimated", res$fit$error %||% "",
    "Check that the waves are in order; try the linear shape, or fewer measures.")))
  if (!isTRUE(lavaan::lavInspect(res$fit, "converged"))) return(list(finding("attention", "The growth model did not converge",
    action = "Try the linear shape, or fix the slope variance if people barely differ in change.")))
  fi <- get_fit_indices(res$fit)
  good <- isTRUE(fi$cfi >= .95 && fi$rmsea <= .08)
  poor <- isTRUE(fi$cfi < .90 || fi$rmsea > .10)
  out <- list(overfit = overfit_check(fi), fit = finding(if (good) "ok" else if (poor) "attention" else "info", paste("Fit:", apa_fit(fi)),
    "Fit of the growth shape to the means and covariances of the waves.", refs = "curran_growth",
    action = if (poor) { if (identical(res$shape, "linear")) "The change may not be a straight line: compare the free (latent basis) or quadratic shape." else "Read the growth factors with caution; the shape does not describe the waves well." } else NULL))
  gp <- growth_parameters(res)
  if (!is.null(res$shape_table) && nrow(res$shape_table) > 1) {
    lg <- res$lrt_growth
    out$shapes <- finding("info", paste0("Shape of change: ", paste(sprintf("%s BIC = %s", res$shape_table$Shape, num(res$shape_table$BIC, 1)), collapse = "; ")),
      paste0(if (!is.null(lg)) sprintf("Linear growth against no growth: \u0394\u03c7\u00b2(%d) = %s, %s. ", as.integer(lg[["Df diff"]]), num(lg[["Chisq diff"]], 2), pval(lg[["Pr(>Chisq)"]])) else "",
             if (!is.null(res$comparison)) { cm <- utils::tail(as.data.frame(res$comparison), 1)
               sprintf("%s against linear: \u0394\u03c7\u00b2(%d) = %s, %s. ", GROWTH_LABELS[[res$shape]], as.integer(cm[["Df diff"]]), num(cm[["Chisq diff"]], 2), pval(cm[["Pr(>Chisq)"]])) } else "",
             "Lower BIC is better; nested shapes are compared with likelihood-ratio tests."),
      refs = c("curran_growth", "ghisletta_mcardle"))
  }
  if (!is.null(res$lrt_residuals)) { lr <- res$lrt_residuals
    out$residuals <- finding("info", sprintf("Equal residual variances across waves: \u0394\u03c7\u00b2(%d) = %s, %s", as.integer(lr[["Df diff"]]), num(lr[["Chisq diff"]], 2), pval(lr[["Pr(>Chisq)"]])),
      if (isTRUE(lr[["Pr(>Chisq)"]] < .05)) "The residual variances differ between waves; the model keeps them free, as it does by default." else "Equal residual variances fit as well as free ones; either can be reported.",
      refs = "ghisletta_mcardle") }
  regs <- gp[grepl(" on ", gp$Parameter), ]
  if (nrow(regs)) out$predictors <- finding(if (any(regs$p < .05, na.rm = TRUE)) "ok" else "info",
    paste0("Predictors of the growth factors: ", paste(sprintf("%s (%s) %s, \u03b2 = %s, %s", regs$Parameter, regs$Measure, num(regs$Estimate, 3), num0(regs$r, 2), vapply(regs$p, pval, "")), collapse = "; ")),
    "With predictors, the growth-factor means become intercepts (expected values when the predictors are 0).", refs = "curran_growth")
  neg <- gp[grepl("^Variance|^Residual variance", gp$Parameter) & gp$Estimate < 0, ]
  if (nrow(neg)) out$negative <- finding("attention",
    sprintf("Negative variance estimate: %s", paste(sprintf("%s (%s) = %s", tolower(neg$Parameter), neg$Measure, num(neg$Estimate, 3)), collapse = "; ")),
    "A variance cannot be negative: the model is misspecified for these data, or that variance is close to zero.",
    "Use the linear shape, or fix that variance to 0 if people do not differ in it.")
  for (v in names(res$series)) {
    m <- gp[gp$Measure == v & gp$Parameter %in% c("Mean slope", "Intercept of the slope"), ]
    sv <- gp[gp$Measure == v & gp$Parameter %in% c("Variance slope", "Residual variance of the slope"), ]
    if (!nrow(m)) next
    sig <- !is.na(m$p) && m$p < .05
    unit <- if (res$shape == "free") "from the first to the last wave (each free loading is the share of that total change reached by its wave)" else "per unit of time"
    out[[paste0("slope_", v)]] <- finding(if (sig) "ok" else "info",
      sprintf("%s: mean slope = %s (SE = %s), %s; slope variance = %s, %s", v, num(m$Estimate, 3), num(m$SE, 3), pval(m$p),
              num(sv$Estimate, 3), pval(sv$p)),
      sprintf("The slope is the average change %s; its variance is how much people differ in that change.", unit),
      plain = paste0(if (sig) sprintf("On average %s %s over time. ", v, if (m$Estimate > 0) "rises" else "falls")
                     else sprintf("On average %s does not clearly change over time. ", v),
                     if (nrow(sv) && !is.na(sv$p) && sv$p < .05) "People differ in how much it changes." else ""))
  }
  cors <- gp[!is.na(gp$r) & grepl("slope", gp$Parameter), ]
  if (nrow(cors)) out$cors <- finding("info",
    paste0("Correlations involving the slopes: ", paste(sprintf("%s (%s) r = %s, %s", sub("Covariance ", "", cors$Parameter), cors$Measure, num0(cors$r, 2), vapply(cors$p, pval, "")), collapse = "; ")),
    "Intercept\u2013slope: whether people who start higher change differently. Across measures: whether change in one goes with change in the other.",
    plain = "Whether the starting point and the change go together, and whether two measures change together.")
  if (!is.null(res$comparison)) {
    cmp <- res$comparison
    d <- utils::tail(cmp[["Chisq diff"]], 1); ddf <- utils::tail(cmp[["Df diff"]], 1); pv <- utils::tail(cmp[["Pr(>Chisq)"]], 1)
    if (!is.na(pv)) out$compare <- finding(if (pv < .05) "ok" else "info",
      sprintf("%s vs linear: \u0394\u03c7\u00b2(%d) = %s, %s", GROWTH_SHAPES[[res$shape]]$label, as.integer(ddf), num(d), pval(pv)),
      if (pv < .05) "The curve fits better than a straight line." else "A straight line describes the change about as well; prefer it.",
      refs = "satorra_bentler")
  }
  out
}

# People's observed trajectories (a sample) and the model's average trajectory, one panel per measure.
growth_plot <- function(df, res, max_people = 60) {
  k <- length(res$series)
  graphics::par(mfrow = c(1, k), mar = c(4, 4.2, 2, 1), family = "sans", cex.axis = .9)
  imp <- tryCatch(lavaan::fitted(res$fit)$mean, error = function(e) NULL)
  set.seed(1)
  rows <- if (nrow(df) > max_people) sample(nrow(df), max_people) else seq_len(nrow(df))
  for (v in names(res$series)) {
    cols <- res$series[[v]]; x <- res$times
    y <- as.matrix(df[rows, cols, drop = FALSE])
    graphics::matplot(x, t(y), type = "l", lty = 1, col = grDevices::adjustcolor("#5B6472", .25), xlab = "Time", ylab = v, main = v,
                      font.main = 1, cex.main = 1, bty = "l", xaxt = "n", las = 1)
    graphics::axis(1, at = x, labels = x)
    if (!is.null(imp)) graphics::lines(x, imp[cols], col = "#33526B", lwd = 3, type = "b", pch = 19)
  }
}
