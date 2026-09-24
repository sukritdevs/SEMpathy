## ============================================================================
## test_recent_fixes.R
##
## Standalone regression test for the two most recent SEMpathy fixes:
##   1. Measurement invariance: Scalar/Strict no longer collapse to Metric
##      for categorical (ordinal) indicators (thresholds + theta parameterization).
##   2. APA report export: no longer crashes on a missing "Title" style.
##
## Usage:
##   Run from the project root (the folder containing app.R / R / config.R):
##     setwd("D:/1 Work/1 Coding Project/SEM Automation/SEMpathy_standalone")
##     source("test_recent_fixes.R")
##   or from a terminal:
##     Rscript test_recent_fixes.R
##
## This script does NOT touch app.R / shiny. It sources R/helpers.R directly
## and drives the underlying functions with synthetic data, so it runs in a
## few seconds without needing to open the app.
## ============================================================================

# ---- 0. Setup ---------------------------------------------------------------

`%||%` <- function(a, b) if (!is.null(a)) a else b

PROJECT_ROOT <- getwd()
config_path  <- file.path(PROJECT_ROOT, "config.R")
helpers_path <- file.path(PROJECT_ROOT, "R", "helpers.R")
if (!file.exists(helpers_path) || !file.exists(config_path)) {
  stop(
    "Could not find config.R / R/helpers.R relative to the current working directory (",
    PROJECT_ROOT, "). setwd() into the SEMpathy_standalone project folder first."
  )
}

required_pkgs <- c("lavaan", "semTools", "officer", "flextable", "psych")
missing_pkgs  <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop(
    "Missing required package(s): ", paste(missing_pkgs, collapse = ", "),
    ". Install them (e.g. via install_dependencies.R) before running this test."
  )
}

suppressMessages({
  library(lavaan)
})

source(config_path)
source(helpers_path)

set.seed(2026)

results <- list()   # name -> TRUE/FALSE
notes   <- list()   # name -> character vector of detail lines

record <- function(name, passed, ...) {
  results[[name]] <<- isTRUE(passed)
  notes[[name]]   <<- c(...)
}

hr <- function(title) cat("\n== ", title, " ", strrep("=", max(0, 70 - nchar(title))), "\n", sep = "")

## ============================================================================
## PART 1: Normality z-test helpers (se_skewness / se_kurtosis / z_normality_tier
##         / run_normality_tests) — sanity-checked as a warm-up, since they sit
##         right next to the other Normality-tab changes touched this session.
## ============================================================================
hr("PART 1: Normality helpers")

n_test <- 150
se_s <- se_skewness(n_test)
se_k <- se_kurtosis(n_test)
tier <- z_normality_tier(n_test)

ok_formulas <- isTRUE(all.equal(se_s, sqrt((6 * n_test * (n_test - 1)) /
                                            ((n_test - 2) * (n_test + 1) * (n_test + 3))))) &&
               isTRUE(all.equal(se_k, sqrt((24 * n_test * (n_test - 1)^2) /
                                            ((n_test - 3) * (n_test - 2) * (n_test + 3) * (n_test + 5))))) &&
               isTRUE(all.equal(tier$crit, 3.29)) && isTRUE(tier$usable)

record("1a_se_formulas_and_tier", ok_formulas,
       sprintf("SE(skew)=%.5f  SE(kurt)=%.5f  n=%d tier: crit=%s usable=%s",
               se_s, se_k, n_test, tier$crit, tier$usable))

# Build one clearly non-normal (heavily skewed) variable and one normal variable
df_norm <- data.frame(
  normal_var = rnorm(300, 0, 1),
  skewed_var = rexp(300, rate = 1)   # right-skewed, non-normal
)
norm_tbl <- run_normality_tests(df_norm, c("normal_var", "skewed_var"))

has_cols <- all(c("SK_Normal", "Z_skew", "Z_kurt", "Z_sig") %in% names(norm_tbl))
skewed_flagged_no  <- norm_tbl$SK_Normal[norm_tbl$Variable == "skewed_var"] == "No" ||
                      norm_tbl$Z_sig[norm_tbl$Variable == "skewed_var"] == "No"
normal_not_flagged <- norm_tbl$SK_Normal[norm_tbl$Variable == "normal_var"] == "Yes"

record("1b_run_normality_tests_flags", has_cols && skewed_flagged_no && normal_not_flagged,
       "Expected: skewed_var flagged non-normal (SK_Normal or Z_sig == 'No'); normal_var flagged normal.",
       capture.output(print(norm_tbl[, c("Variable","N","Skewness","Kurtosis","SK_Normal","Z_skew","Z_kurt","Z_sig")])))


## ============================================================================
## PART 2: Invariance testing fix
##   Bug: for ordinal/categorical indicators, Scalar ("intercepts") and Strict
##   ("residuals") constraints were silent no-ops under lavaan's default delta
##   parameterization, so Scalar/Strict fit collapsed to be identical to Metric.
##   Fix: categorical models now use group.equal = "thresholds" (Scalar) and
##   parameterization = "theta" (so "residuals" is meaningful at Strict).
## ============================================================================
hr("PART 2: Invariance testing (categorical vs continuous)")

simulate_two_group_data <- function(n_per_group = 400, ordinal = FALSE) {
  make_group <- function(loading_shift = 0) {
    f1 <- rnorm(n_per_group)
    loadings <- c(0.8, 0.7, 0.75) + loading_shift
    items <- sapply(loadings, function(l) l * f1 + rnorm(n_per_group, sd = sqrt(1 - l^2)))
    colnames(items) <- paste0("x", 1:3)
    as.data.frame(items)
  }
  g1 <- make_group(0); g2 <- make_group(0)
  g1$group <- "A"; g2$group <- "B"
  df <- rbind(g1, g2)
  if (ordinal) {
    for (v in c("x1", "x2", "x3")) {
      df[[v]] <- as.ordered(cut(df[[v]], breaks = c(-Inf, -1, 0, 1, Inf), labels = FALSE))
    }
  }
  df
}

model_1f <- build_model_string(list(F1 = c("x1", "x2", "x3")))

## ---- 2a. Continuous indicators: sanity check the (already-working) path ----
df_cont <- simulate_two_group_data(400, ordinal = FALSE)
inv_cont <- run_invariance_tests(
  model = model_1f, df = df_cont, group_var = "group",
  ordinal_cols = character(0), estimator = "ML", missing_method = "listwise",
  type = "cfa"
)

cont_all_fit <- all(vapply(inv_cont[c("config","metric","scalar","strict")], inherits, logical(1), "lavaan"))
record("2a_continuous_models_fit", cont_all_fit,
       "All four continuous-data invariance models (config/metric/scalar/strict) should fit without error.")

if (cont_all_fit) {
  npar_cont <- vapply(inv_cont[c("config","metric","scalar","strict")], function(f) lavInspect(f, "npar"), numeric(1))
  # npar should be strictly non-increasing as more equality constraints are added
  cont_npar_decreasing <- all(diff(npar_cont) <= 0) && npar_cont["scalar"] < npar_cont["metric"] &&
                           npar_cont["strict"] < npar_cont["scalar"]
  record("2b_continuous_npar_decreasing", cont_npar_decreasing,
         paste("npar by step:", paste(names(npar_cont), npar_cont, sep = "=", collapse = ", ")),
         "Each invariance step should add real constraints (fewer free parameters) relative to the previous step.")
} else {
  record("2b_continuous_npar_decreasing", FALSE, "Skipped: continuous models did not all fit.")
}

record("2c_continuous_categorical_flag", isTRUE(inv_cont$categorical == FALSE),
       sprintf("inv_cont$categorical = %s (expected FALSE)", inv_cont$categorical))

## ---- 2d. Ordinal/categorical indicators: THE bug that was reported --------
df_ord <- simulate_two_group_data(400, ordinal = TRUE)
inv_ord <- run_invariance_tests(
  model = model_1f, df = df_ord, group_var = "group",
  ordinal_cols = c("x1", "x2", "x3"), estimator = "WLSMV", missing_method = "listwise",
  type = "cfa"
)

ord_all_fit <- all(vapply(inv_ord[c("config","metric","scalar","strict")], inherits, logical(1), "lavaan"))
record("2d_ordinal_models_fit", ord_all_fit,
       "All four ordinal-data invariance models (config/metric/scalar/strict) should fit without error.",
       if (!ord_all_fit) paste("Failures:", paste(
         names(inv_ord)[!vapply(inv_ord[c("config","metric","scalar","strict")], inherits, logical(1), "lavaan")],
         collapse = ", ")) else NULL)

record("2e_ordinal_categorical_flag", isTRUE(inv_ord$categorical == TRUE),
       sprintf("inv_ord$categorical = %s (expected TRUE)", inv_ord$categorical))

if (ord_all_fit) {
  # (i) Strict model should actually be fit under theta parameterization
  strict_param <- tryCatch(inv_ord$strict@Options$parameterization, error = function(e) NA)
  record("2f_theta_parameterization_used", isTRUE(strict_param == "theta"),
         sprintf("Strict-step parameterization = '%s' (expected 'theta')", strict_param))

  # (ii) The actual reported bug: Scalar and Strict fit measures must differ from
  #      each other (and from Metric) -- previously they were numerically identical
  #      because the "intercepts"/"residuals" constraints were no-ops for ordinal data.
  fm_metric <- fitMeasures(inv_ord$metric, c("chisq", "df", "cfi", "rmsea"))
  fm_scalar <- fitMeasures(inv_ord$scalar, c("chisq", "df", "cfi", "rmsea"))
  fm_strict <- fitMeasures(inv_ord$strict, c("chisq", "df", "cfi", "rmsea"))

  metric_vs_scalar_differ <- !isTRUE(all.equal(unname(fm_metric), unname(fm_scalar), tolerance = 1e-6))
  scalar_vs_strict_differ <- !isTRUE(all.equal(unname(fm_scalar), unname(fm_strict), tolerance = 1e-6))
  df_increases <- (fm_scalar["df"] > fm_metric["df"]) && (fm_strict["df"] > fm_scalar["df"])

  record("2g_scalar_strict_no_longer_identical",
         metric_vs_scalar_differ && scalar_vs_strict_differ && df_increases,
         sprintf("Metric  chisq=%.3f df=%.0f cfi=%.3f rmsea=%.3f", fm_metric["chisq"], fm_metric["df"], fm_metric["cfi"], fm_metric["rmsea"]),
         sprintf("Scalar  chisq=%.3f df=%.0f cfi=%.3f rmsea=%.3f", fm_scalar["chisq"], fm_scalar["df"], fm_scalar["cfi"], fm_scalar["rmsea"]),
         sprintf("Strict  chisq=%.3f df=%.0f cfi=%.3f rmsea=%.3f", fm_strict["chisq"], fm_strict["df"], fm_strict["cfi"], fm_strict["rmsea"]),
         "PASS means df/chisq/cfi/rmsea genuinely change step-to-step (this is what was broken before the fix).")

  # (iii) group.equal actually contains "thresholds" at Scalar/Strict, not "intercepts"
  scalar_geq <- tryCatch(inv_ord$scalar@Options$group.equal, error = function(e) character(0))
  record("2h_scalar_uses_thresholds_not_intercepts",
         ("thresholds" %in% scalar_geq) && !("intercepts" %in% scalar_geq),
         sprintf("Scalar group.equal = [%s]", paste(scalar_geq, collapse = ", ")))
} else {
  for (k in c("2f_theta_parameterization_used", "2g_scalar_strict_no_longer_identical", "2h_scalar_uses_thresholds_not_intercepts"))
    record(k, FALSE, "Skipped: ordinal models did not all fit.")
}

## ---- 2i. summarise_invariance() + the rv$invariance_result shape used by app.R
summ_ord <- summarise_invariance(inv_ord)
inv_result_shape <- c(
  summ_ord[c("fit_table", "diff_table", "fits")],
  list(conclusion = "test", inv_level_decisions = NULL, structural_comparison = NULL,
       group_var = "group", step_errors = summ_ord$step_errors,
       categorical = inv_ord$categorical, model = inv_ord$model, type = inv_ord$type)
)
record("2j_rv_invariance_result_shape",
       !is.null(inv_result_shape$categorical) && !is.null(inv_result_shape$group_var) &&
       is.data.frame(inv_result_shape$fit_table),
       "Confirms categorical/model/type survive being packed into rv$invariance_result the same way app.R does.")


## ============================================================================
## PART 3: APA report export fix + navy/zebra restyle
##   Bug: officer::body_add_par(doc, "Results", style = "Title") crashed because
##   the blank officer template has no "Title" style.
##   Fix: title is now direct bold/20pt formatting via fpar/ftext, no named style.
##   The dynamic check below (3b/3c) also exercises the full report generator end to
##   end, including the navy-header/zebra-striped table theme and colored section
##   headings added afterward -- if any flextable/officer call in that styling layer
##   is wrong, this will surface as a crash or an invalid .docx here.
## ============================================================================
hr("PART 3: APA report export ('Title' style crash) + table/heading restyle")

# 3a. Static check: make sure no risky named styles remain in the source
helpers_src <- readLines(helpers_path, warn = FALSE)
risky_style_lines <- grep('style\\s*=\\s*"(Title|Subtitle)"', helpers_src, value = TRUE)
record("3a_no_risky_named_styles_in_source", length(risky_style_lines) == 0,
       if (length(risky_style_lines) > 0)
         paste("Found risky style= references:", paste(risky_style_lines, collapse = " | "))
       else "No 'Title'/'Subtitle' style references found in R/helpers.R.")

# 3b. Dynamic check: actually build a minimal rv and call generate_apa_report()
tmp_docx <- tempfile(fileext = ".docx")

rv_fake <- list(
  df = df_ord,
  estimator = "WLSMV",
  missing_choice = "listwise",
  ordinal_cols = c("x1", "x2", "x3"),
  cfa_fit = inv_ord$config,          # any lavaan fit is enough to trigger lavaan_cite branch
  reliability_results = data.frame(Factor = "F1", N_Items = 3, Alpha = 0.81, Omega = 0.83),
  desc_result = data.frame(Variable = c("x1","x2","x3"), N = 800, Mean = 0, SD = 1, Skewness = 0.1, Kurtosis = -0.2),
  normality_result = norm_tbl,
  invariance_result = inv_result_shape
)

apa_error <- NULL
apa_ok <- tryCatch({
  generate_apa_report(rv_fake, tmp_docx)
  TRUE
}, error = function(e) { apa_error <<- conditionMessage(e); FALSE })

file_valid <- apa_ok && file.exists(tmp_docx) && file.info(tmp_docx)$size > 0

# A .docx is a zip archive; confirm it's structurally a real docx, not just a
# non-empty file (catches "wrote garbage but didn't crash" false positives).
docx_readback_ok <- FALSE
if (file_valid) {
  docx_readback_ok <- tryCatch({
    d <- officer::read_docx(tmp_docx)
    TRUE
  }, error = function(e) FALSE)
}

record("3b_generate_apa_report_no_crash", apa_ok,
       if (!apa_ok) paste("generate_apa_report() raised an error:", apa_error) else "generate_apa_report() completed without error.")
record("3c_docx_file_written_and_valid", file_valid && docx_readback_ok,
       sprintf("Output file: %s (exists=%s, size=%s bytes, re-readable as docx=%s)",
               tmp_docx, file.exists(tmp_docx),
               if (file.exists(tmp_docx)) file.info(tmp_docx)$size else NA, docx_readback_ok))

if (!apa_ok) unlink(tmp_docx, force = TRUE)


## ============================================================================
## PART 4: semTools::reliability() deprecation fix
##   Bug: get_model_implied_reliability() called the deprecated semTools::reliability(),
##   which triggers a deprecation warning (and will eventually stop working entirely).
##   Fix: replaced with semTools::compRelSEM() (alpha/omega) + semTools::AVE(), with
##   auto-detected bifactor general-factor handling so omega-hierarchical is still correct.
## ============================================================================
hr("PART 4: semTools::reliability() -> compRelSEM()/AVE() migration")

deprecated_calls <- grep("semTools::reliability\\s*\\(", helpers_src, value = TRUE)
record("4a_no_deprecated_reliability_calls", length(deprecated_calls) == 0,
       if (length(deprecated_calls) > 0)
         paste("Found semTools::reliability( calls:", paste(deprecated_calls, collapse = " | "))
       else "No semTools::reliability( calls remain in R/helpers.R.")

# 4b. Simple structure (single factor, no cross-loadings): should behave like the old function.
mrel_simple <- tryCatch(get_model_implied_reliability(inv_cont$config), error = function(e) list(error = conditionMessage(e)))
simple_ok <- is.data.frame(mrel_simple) && nrow(mrel_simple) == 1 &&
             all(c("Factor", "α (Cronbach)", "ω_h (hierarchical)", "ω_t (total)", "AVE") %in% names(mrel_simple)) &&
             !is.na(mrel_simple[["α (Cronbach)"]][1])
record("4b_simple_structure_reliability_table", simple_ok,
       if (is.data.frame(mrel_simple)) paste("Columns:", paste(names(mrel_simple), collapse = ", "),
                                              "| alpha =", mrel_simple[["α (Cronbach)"]][1])
       else paste("Returned:", if (!is.null(mrel_simple$error)) mrel_simple$error else "unexpected result"))

# 4c. Bifactor structure: General factor loads on every item; S1/S2 are orthogonal specific
# factors. omega-hierarchical for General should be LOWER than omega-total for General,
# since ωH excludes the specific factors' contribution -- this is the auto-detection this
# fix depends on (previously handled automatically inside the now-deprecated function).
bi_df <- simulate_two_group_data(400, ordinal = FALSE)
bi_df <- bi_df[bi_df$group == "A", c("x1","x2","x3")]
bi_df$x4 <- 0.7 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.7)
bi_df$x5 <- 0.65 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.75)
bi_df$x6 <- 0.6 * rnorm(nrow(bi_df)) + rnorm(nrow(bi_df), sd = 0.8)

bi_model <- paste(
  "General =~ x1 + x2 + x3 + x4 + x5 + x6",
  "S1 =~ x1 + x2 + x3",
  "S2 =~ x4 + x5 + x6",
  "General ~~ 0*S1", "General ~~ 0*S2", "S1 ~~ 0*S2",
  sep = "\n"
)
bi_fit <- tryCatch(
  lavaan::cfa(bi_model, data = bi_df, std.lv = TRUE, orthogonal = TRUE),
  error = function(e) NULL
)

if (!is.null(bi_fit)) {
  mrel_bi <- tryCatch(get_model_implied_reliability(bi_fit), error = function(e) list(error = conditionMessage(e)))
  bi_ok <- is.data.frame(mrel_bi) && "General" %in% mrel_bi$Factor
  if (bi_ok) {
    gen_row  <- mrel_bi[mrel_bi$Factor == "General", ]
    omega_h  <- gen_row[["ω_h (hierarchical)"]]
    omega_t  <- gen_row[["ω_t (total)"]]
    bi_ok <- bi_ok && !is.na(omega_h) && !is.na(omega_t) && (omega_h < omega_t)
  }
  record("4c_bifactor_general_factor_omega_h_detected", bi_ok,
         if (is.data.frame(mrel_bi)) {
           gen_row <- mrel_bi[mrel_bi$Factor == "General", ]
           sprintf("General row: omega_h = %s, omega_t = %s (omega_h should be < omega_t)",
                   gen_row[["ω_h (hierarchical)"]], gen_row[["ω_t (total)"]])
         } else paste("Returned:", if (!is.null(mrel_bi$error)) mrel_bi$error else "unexpected result"))
} else {
  record("4c_bifactor_general_factor_omega_h_detected", FALSE, "Skipped: bifactor test model did not fit.")
}

## ============================================================================
## Summary
## ============================================================================
hr("SUMMARY")

for (nm in names(results)) {
  status <- if (results[[nm]]) "PASS" else "FAIL"
  cat(sprintf("[%s] %s\n", status, nm))
  for (line in notes[[nm]]) cat("       ", line, "\n", sep = "")
}

n_pass <- sum(unlist(results))
n_total <- length(results)
cat("\n", n_pass, "/", n_total, " checks passed.\n", sep = "")

if (n_pass < n_total) {
  cat("\nSome checks FAILED -- see details above before trusting the invariance/APA-report fixes.\n")
} else {
  cat("\nAll checks passed. Remember this only covers the two fixes from this session --\n")
  cat("please still click through the Invariance tab and Export tab in the live app once.\n")
}

if (exists("tmp_docx") && file.exists(tmp_docx)) {
  cat("\nGenerated test APA report at:", tmp_docx, "\n")
  cat("(Open it in Word to visually confirm the title/heading formatting looks right.)\n")
}
