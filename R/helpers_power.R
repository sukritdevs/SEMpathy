#' @include helpers_guidance.R
NULL

# Power and sample size, three ways:
#   1. RMSEA-based power for the model as a whole (MacCallum, Browne & Sugawara, 1996): tests of
#      exact, close and not-close fit, from the noncentral chi-square distribution.
#   2. Power for one parameter (Satorra & Saris, 1985), through semPower (Moshagen & Bader, 2024):
#      the sample size needed to tell a population model from the same model with that parameter at 0.
#   3. Monte Carlo power (Muthen & Muthen, 2002): simulate data from a population model many times
#      at each sample size, refit, and count how often each parameter (indirect effects included)
#      comes out significant.
# Methods 2 and 3 take a population model: lavaan syntax with a value for every parameter, filled
# in from a fitted model's standardised solution or written by hand before any data exist.

# ── 1. RMSEA-based ───────────────────────────────────────────────────────────

RMSEA_TESTS <- list(
  exact = list(label = "Exact fit (RMSEA = 0)", rmsea0 = 0, rmsea1 = .05,
               text = "H0: the model fits exactly. Power to reject it when the true RMSEA is the alternative."),
  close = list(label = "Close fit (RMSEA \u2264 .05)", rmsea0 = .05, rmsea1 = .08,
               text = "H0: close fit. Power to reject it when the true fit is mediocre (RMSEA .08)."),
  not_close = list(label = "Not-close fit (RMSEA \u2265 .05)", rmsea0 = .05, rmsea1 = .01,
                   text = "H0: the fit is not close. Power to reject it, and so to show good fit, when the true RMSEA is .01.")
)

# Power of the RMSEA test at sample size n: the noncentrality is (n - 1) df rmsea^2. When the
# alternative RMSEA is below the null value (test of not-close fit), H0 is rejected in the lower tail.
power_rmsea <- function(n, df, rmsea0, rmsea1, alpha = .05) {
  lam0 <- (n - 1) * df * rmsea0^2; lam1 <- (n - 1) * df * rmsea1^2
  if (rmsea1 > rmsea0) 1 - stats::pchisq(stats::qchisq(1 - alpha, df, ncp = lam0), df, ncp = lam1)
  else stats::pchisq(stats::qchisq(alpha, df, ncp = lam0), df, ncp = lam1)
}

# The smallest n with at least the target power (NA when it is beyond max_n).
n_rmsea <- function(df, rmsea0, rmsea1, alpha = .05, power = .80, max_n = 1e6) {
  if (df < 1 || rmsea0 == rmsea1) return(NA_integer_)
  f <- function(n) power_rmsea(n, df, rmsea0, rmsea1, alpha) - power
  hi <- 10
  while (f(hi) < 0) { hi <- hi * 2; if (hi > max_n) return(NA_integer_) }
  lo <- 2
  while (hi - lo > 1) { mid <- floor((lo + hi) / 2); if (f(mid) >= 0) hi <- mid else lo <- mid }
  as.integer(hi)
}

# ── Population models ────────────────────────────────────────────────────────

# lavaan syntax with every loading, path, variance and covariance set to its value in the fitted
# model's completely standardised solution (latent variances 1), plus the model's defined effects.
population_syntax <- function(fit, digits = 3) {
  s <- lavaan::standardizedSolution(fit, se = FALSE)
  s <- s[s$op %in% c("=~", "~", "~~"), , drop = FALSE]
  lines <- sprintf("%s %s %s*%s", s$lhs, s$op, formatC(s$est.std, format = "f", digits = digits), s$rhs)
  pt <- lavaan::parTable(fit)
  defs <- pt[pt$op == ":=", , drop = FALSE]
  labelled <- pt[nzchar(pt$label) & pt$op %in% c("=~", "~", "~~"), , drop = FALSE]
  # Labels are needed by the defined effects; written as a second term on the same parameter.
  lab_lines <- if (nrow(labelled) && nrow(defs)) sprintf("%s %s %s*%s", labelled$lhs, labelled$op, labelled$label, labelled$rhs) else character(0)
  c(lines, lab_lines, if (nrow(defs)) sprintf("%s := %s", defs$lhs, defs$rhs))
}

# The parameters of a population model: one row per loading, path or (co)variance written in it.
population_params <- function(pop) {
  pt <- lavaan::lavaanify(paste(pop, collapse = "\n"), auto.var = FALSE)
  pt <- pt[pt$user == 1 & pt$op %in% c("=~", "~", "~~", ":="), , drop = FALSE]
  pt <- pt[!duplicated(paste(pt$lhs, pt$op, pt$rhs)), , drop = FALSE]
  value <- ifelse(pt$op == ":=", NA_real_, pt$ustart)
  # A defined effect's population value, from the values of the labelled parameters it uses.
  all <- lavaan::lavaanify(paste(pop, collapse = "\n"), auto.var = FALSE)
  lab <- all[nzchar(all$label) & !is.na(all$ustart), , drop = FALSE]
  env <- stats::setNames(as.list(lab$ustart), lab$label)
  for (i in which(pt$op == ":=")) value[i] <- tryCatch(eval(parse(text = pt$rhs[i]), envir = env), error = function(e) NA_real_)
  data.frame(id = paste(pt$lhs, pt$op, pt$rhs), lhs = pt$lhs, op = pt$op, rhs = pt$rhs, value = value,
             stringsAsFactors = FALSE)
}

# The analysis model: the population model with every value freed; `fix0` (an id from
# population_params) is fixed to 0 instead.
analysis_syntax <- function(pop, fix0 = NULL) {
  pop <- unlist(strsplit(paste(pop, collapse = "\n"), "\n"))
  out <- character(0)
  for (line in pop) {
    if (!nzchar(trimws(line))) next
    if (grepl(":=", line, fixed = TRUE)) { out <- c(out, line); next }
    m <- regmatches(line, regexec("^\\s*(\\S+)\\s*(=~|~~|~)\\s*(.*)$", line))[[1]]
    if (length(m) != 4) { out <- c(out, line); next }
    terms <- trimws(strsplit(m[4], "+", fixed = TRUE)[[1]])
    terms <- vapply(terms, function(t) {
      parts <- strsplit(t, "*", fixed = TRUE)[[1]]
      rhs <- trimws(utils::tail(parts, 1)); pre <- if (length(parts) > 1) trimws(parts[1]) else ""
      id <- paste(m[2], m[3], rhs)
      if (!is.null(fix0) && id %in% fix0) paste0("0*", rhs)
      else if (nzchar(pre) && !grepl("^-?[0-9.]+([eE]-?[0-9]+)?$", pre)) paste0(pre, "*", rhs)   # a label stays
      else rhs
    }, "")
    out <- c(out, sprintf("%s %s %s", m[2], m[3], paste(unique(terms), collapse = " + ")))
  }
  # Every variance is free in the analysis model; lavaan's default (first loading = 1) sets the scale.
  out
}

# Defined effects (":=") belong to the analysis model only: in the population their parameters are
# fixed values, and in a model with one of them fixed to 0 the definition no longer holds.
.without_definitions <- function(lines) { lines <- unlist(strsplit(paste(lines, collapse = "\n"), "\n")); lines[!grepl(":=", lines, fixed = TRUE)] }

# ── 2. One parameter (semPower) ──────────────────────────────────────────────

# The likelihood-ratio test of the parameter is the comparison of the model with the parameter
# fixed to 0 (H0) and the same model with it free (H1): a 1-df test.
power_parameter <- function(pop, param, alpha = .05, power = .80, n = NULL) {
  if (!requireNamespace("semPower", quietly = TRUE)) stop("The semPower package is not installed.")
  args <- list(modelPop = paste(.without_definitions(pop), collapse = "\n"),
               modelH0 = paste(.without_definitions(analysis_syntax(pop, fix0 = param)), collapse = "\n"),
               modelH1 = paste(.without_definitions(analysis_syntax(pop)), collapse = "\n"), alpha = alpha)
  res <- suppressMessages(if (is.null(n)) do.call(semPower::semPower.powerLav, c(list(type = "a-priori", power = power), args))
         else do.call(semPower::semPower.powerLav, c(list(type = "post-hoc", N = n), args)))
  list(param = param, alpha = alpha, target = power, df = res$df %||% NA,
       n = if (is.null(n)) res$requiredN %||% NA else n,
       power = if (is.null(n)) res$impliedPower %||% NA else res$power %||% NA)
}

# ── 3. Monte Carlo ───────────────────────────────────────────────────────────

# For each sample size: `reps` data sets from the population model, each fitted with the analysis
# model by ML. Returns, per parameter and n, the share of converged fits in which the parameter is
# significant, its mean standardised estimate, and the convergence rate.
power_monte_carlo <- function(pop, ns, reps = 500, alpha = .05, seed = 2026, progress = NULL) {
  pop_txt <- paste(.without_definitions(pop), collapse = "\n")
  ana_txt <- paste(analysis_syntax(pop), collapse = "\n")
  params <- population_params(pop)
  rows <- list(); step <- 0; total <- length(ns) * reps
  for (n in ns) {
    sig <- matrix(NA, reps, nrow(params), dimnames = list(NULL, params$id)); est <- sig; se <- sig; cover <- sig
    ok <- logical(reps)
    for (r in seq_len(reps)) {
      d <- lavaan::simulateData(pop_txt, sample.nobs = n, seed = seed + 1000 * n + r)
      fit <- tryCatch(suppressWarnings(lavaan::sem(ana_txt, data = d, estimator = "ML")), error = function(e) NULL)
      ok[r] <- !is.null(fit) && isTRUE(lavaan::lavInspect(fit, "converged")) && isTRUE(tryCatch(lavaan::lavInspect(fit, "post.check"), error = function(e) TRUE))
      if (ok[r]) {
        pe <- lavaan::parameterEstimates(fit)
        m <- match(params$id, paste(pe$lhs, pe$op, pe$rhs))
        sig[r, ] <- pe$pvalue[m] < alpha
        # The population values are standardised, so bias and coverage are judged on the standardised solution.
        ss <- lavaan::standardizedSolution(fit)
        ms <- match(params$id, paste(ss$lhs, ss$op, ss$rhs))
        est[r, ] <- ss$est.std[ms]; se[r, ] <- ss$se[ms]
        cover[r, ] <- ss$ci.lower[ms] <= params$value & params$value <= ss$ci.upper[ms]
      }
      step <- step + 1
      if (is.function(progress) && step %% 10 == 0) progress(step / total)
    }
    k <- ok
    m_est <- colMeans(est[k, , drop = FALSE], na.rm = TRUE)
    sd_est <- apply(est[k, , drop = FALSE], 2, stats::sd, na.rm = TRUE)
    rows[[length(rows) + 1]] <- data.frame(n = n, id = params$id, op = params$op, population = params$value,
      power = colMeans(sig[k, , drop = FALSE], na.rm = TRUE), mean_estimate = m_est,
      # Muthen & Muthen (2002), as applied by Wolf et al. (2013): relative bias of the estimate and of its
      # standard error (against the SD of the estimates over replications), and 95% CI coverage.
      bias = ifelse(abs(params$value) > 1e-8, (m_est - params$value) / params$value, NA_real_),
      se_bias = (colMeans(se[k, , drop = FALSE], na.rm = TRUE) - sd_est) / sd_est,
      coverage = colMeans(cover[k, , drop = FALSE], na.rm = TRUE),
      converged = mean(ok), reps = reps, stringsAsFactors = FALSE, row.names = NULL)
  }
  out <- do.call(rbind, rows)
  out[!is.na(out$power) | out$op == ":=", , drop = FALSE]
}

# Muthen & Muthen (2002) criteria as used by Wolf et al. (2013): parameter and standard-error bias within
# 5%, coverage of at least .90 (Muthen & Muthen give 10% and .91 to .98). The upper limit is Muthen &
# Muthen's: coverage above .98 means the standard errors are too large.
MC_CRITERIA <- list(bias = .05, se_bias = .05, coverage = .90, coverage_max = .98)

# Rows (parameter at a sample size) that fail a criterion.
mc_problems <- function(mc, ids) {
  x <- mc[mc$id %in% ids, , drop = FALSE]
  x[(!is.na(x$bias) & abs(x$bias) > MC_CRITERIA$bias) | (!is.na(x$se_bias) & abs(x$se_bias) > MC_CRITERIA$se_bias) |
      (!is.na(x$coverage) & (x$coverage < MC_CRITERIA$coverage | x$coverage > MC_CRITERIA$coverage_max)), , drop = FALSE]
}

# The chosen sample size simulated again with a different seed (Muthen & Muthen, 2002: "more than one
# seed should be used"; Wolf et al., 2013, found the minimum N changed in half their models).
MC_SECOND_SEED <- 4052L
mc_second_seed <- function(pop, n, ids, reps, alpha, target, progress = NULL) {
  mc <- power_monte_carlo(pop, n, reps, alpha, seed = MC_SECOND_SEED, progress = progress)
  x <- mc[mc$id %in% ids, , drop = FALSE]
  list(n = n, seed = MC_SECOND_SEED, mc = mc,
       holds = nrow(x) > 0 && all(x$power >= target, na.rm = TRUE) && !nrow(mc_problems(mc, ids)))
}

# The smallest simulated n at which every chosen parameter reaches the target power (NA if none).
mc_required_n <- function(mc, ids, power = .80) {
  by_n <- tapply(seq_len(nrow(mc)), mc$n, function(i) { x <- mc[i, ]; x <- x[x$id %in% ids, ]; nrow(x) > 0 && all(x$power >= power, na.rm = TRUE) })
  hit <- as.numeric(names(by_n)[by_n])
  if (length(hit)) min(hit) else NA_real_
}
