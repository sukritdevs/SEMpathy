# ── Data loading ──────────────────────────────────────────────────────────────

read_data_file <- function(path) {
  ext <- tolower(tools::file_ext(path))
  df  <- if (ext == "csv") readr::read_csv(path, show_col_types = FALSE)
         else if (ext %in% c("xlsx", "xls")) readxl::read_excel(path)
         else stop("Unsupported file type. Use CSV or Excel.")
  as.data.frame(df)
}

detect_ordinal_candidates <- function(df) {
  names(df)[sapply(df, function(col) {
    is.numeric(col) &&
      dplyr::n_distinct(col, na.rm = TRUE) <= ORDINAL_MAX_UNIQUE &&
      dplyr::n_distinct(col, na.rm = TRUE) >= 2
  })]
}

# ── Significance stars ────────────────────────────────────────────────────────

sig_stars <- function(p) {
  if (is.na(p)) return("—")
  if (p < .001) return("***")
  if (p < .01)  return("**")
  if (p < .05)  return("*")
  return("✗")
}

# ── Reverse coding detection ──────────────────────────────────────────────────

check_reverse_coding <- function(df, scale_groups) {
  rows <- lapply(names(scale_groups), function(prefix) {
    items <- scale_groups[[prefix]]
    avail <- items[items %in% names(df)]
    if (length(avail) < 2) return(NULL)

    r_items   <- avail[grepl("\\d[rR]$", avail, perl = TRUE)]
    neg_items <- character(0)

    item_df <- df[, avail, drop = FALSE]
    cors    <- tryCatch(cor(item_df, use = "pairwise.complete.obs"), error = function(e) NULL)
    if (!is.null(cors)) {
      diag(cors) <- NA
      neg_items <- avail[!is.na(rowMeans(cors, na.rm = TRUE)) & rowMeans(cors, na.rm = TRUE) < 0]
    }

    flagged <- unique(c(r_items, neg_items))
    if (length(flagged) == 0) return(NULL)

    data.frame(
      Scale  = prefix,
      Item   = flagged,
      Reason = sapply(flagged, function(it) {
        paste(Filter(nchar, c(
          if (it %in% r_items)   "R-suffix in name",
          if (it %in% neg_items) "negative inter-item correlation"
        )), collapse = " + ")
      }),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(out) || nrow(out) == 0) NULL else out
}

reverse_item <- function(vals) {
  mn <- min(vals, na.rm = TRUE)
  mx <- max(vals, na.rm = TRUE)
  mn + mx - vals
}

# ── Prefix detection ──────────────────────────────────────────────────────────

extract_prefix <- function(x) {
  trimws(gsub("[_\\-\\.\\s]?\\d+[rR]?$", "", x, perl = TRUE))
}

get_prefix_groups <- function(df) {
  cols     <- names(df)
  prefixes <- sapply(cols, extract_prefix)
  groups   <- split(cols, prefixes)
  list(
    scale_groups = groups[sapply(groups, length) >= 2],
    singletons   = unlist(groups[sapply(groups, length) == 1], use.names = FALSE)
  )
}

# ── Reliability ───────────────────────────────────────────────────────────────

run_reliability <- function(df, latent_vars, method = "both") {
  if (!requireNamespace("psych", quietly = TRUE))
    return(data.frame(Error = "Package 'psych' not installed. Run: install.packages('psych')",
                      stringsAsFactors = FALSE))

  rows <- lapply(names(latent_vars), function(name) {
    items   <- latent_vars[[name]]
    avail   <- items[items %in% names(df)]
    item_df <- na.omit(df[, avail, drop = FALSE])

    row <- data.frame(Factor = name, N_Items = length(avail),
                      Alpha = NA_real_, Alpha_95_CI = "—",
                      Omega = NA_real_, stringsAsFactors = FALSE)

    if (nrow(item_df) < 5 || ncol(item_df) < 2) return(row)

    if (method %in% c("alpha", "both")) {
      tryCatch({
        a  <- psych::alpha(item_df, check.keys = FALSE)
        ra <- a$total$raw_alpha
        se <- a$total$ase
        row$Alpha       <- round(ra, 3)
        row$Alpha_95_CI <- if (!is.na(se)) sprintf("[%.3f, %.3f]", ra - 1.96*se, ra + 1.96*se) else "—"
      }, error = function(e) NULL)
    }

    if (method %in% c("omega", "both") && length(avail) >= 3) {
      tryCatch({
        o <- suppressWarnings(psych::omega(item_df, nfactors = 1, plot = FALSE))
        row$Omega <- round(o$omega.tot, 3)
      }, error = function(e) NULL)
    }
    row
  })
  do.call(rbind, rows)
}

interpret_reliability <- function(v) {
  if (is.na(v)) return("—")
  if (v >= .90) "Excellent (≥.90)"
  else if (v >= .80) "Good (.80–.89)"
  else if (v >= .70) "Acceptable (.70–.79)"
  else if (v >= .60) "Questionable (.60–.69)"
  else "Poor (< .60)"
}

# Model-implied reliability via semTools
get_model_implied_reliability <- function(cfa_fit) {
  if (!requireNamespace("semTools", quietly = TRUE))
    return(list(error = "semTools not installed. Run: install.packages('semTools')"))
  tryCatch({
    rel <- semTools::reliability(cfa_fit)
    rel_df <- as.data.frame(t(rel))
    rel_df$Factor <- rownames(rel_df)
    rownames(rel_df) <- NULL
    cols_keep <- intersect(c("Factor","alpha","omega","omega2","omega3","avevar"), names(rel_df))
    rel_df <- rel_df[, cols_keep, drop = FALSE]
    col_rename <- c(alpha = "Alpha (model)", omega = "Omega_h", omega2 = "Omega_t",
                    omega3 = "Omega_total", avevar = "AVE")
    names(rel_df) <- ifelse(names(rel_df) %in% names(col_rename),
                            col_rename[names(rel_df)], names(rel_df))
    for (nm in setdiff(names(rel_df), "Factor"))
      rel_df[[nm]] <- round(as.numeric(rel_df[[nm]]), 3)
    rel_df
  }, error = function(e) list(error = e$message))
}

# ── Scale totals ──────────────────────────────────────────────────────────────

compute_scale_totals <- function(df, latent_vars, type = "mean") {
  added <- character(0)
  for (nm in names(latent_vars)) {
    items <- latent_vars[[nm]]
    avail <- items[items %in% names(df)]
    if (length(avail) < 1) next
    item_df <- df[, avail, drop = FALSE]
    if (type %in% c("mean", "both")) {
      col_name <- paste0(nm, "_mean")
      df[[col_name]] <- rowMeans(item_df, na.rm = TRUE)
      added <- c(added, col_name)
    }
    if (type %in% c("sum", "both")) {
      col_name <- paste0(nm, "_sum")
      df[[col_name]] <- rowSums(item_df, na.rm = TRUE)
      added <- c(added, col_name)
    }
  }
  list(df = df, added = added)
}

# ── Descriptive statistics ────────────────────────────────────────────────────

get_descriptive_stats <- function(df, vars) {
  vars <- vars[vars %in% names(df)]
  if (length(vars) == 0) return(data.frame())

  rows <- lapply(vars, function(v) {
    x   <- df[[v]]
    x_c <- x[!is.na(x)]
    n   <- length(x_c)
    if (n < 2) {
      return(data.frame(
        Variable = v, N = n, Mean = NA_real_, SD = NA_real_,
        Median = NA_real_, Min = NA_real_, Max = NA_real_,
        Skewness = NA_real_, Kurtosis = NA_real_,
        Skew_flag = "—", Kurt_flag = "—",
        stringsAsFactors = FALSE
      ))
    }

    mn  <- mean(x_c)
    sd  <- sd(x_c)
    med <- median(x_c)
    mi  <- min(x_c)
    mx  <- max(x_c)

    # Skewness and excess kurtosis
    skew <- if (sd > 0) {
      sum(((x_c - mn) / sd)^3) * n / ((n - 1) * (n - 2))
    } else 0

    # Excess kurtosis (Fisher's definition, subtracts 3)
    kurt <- if (sd > 0 && n > 3) {
      k4 <- sum(((x_c - mn) / sd)^4)
      (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * k4 -
        (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
    } else NA_real_

    # Use psych::describe if available for more accurate estimates
    if (requireNamespace("psych", quietly = TRUE)) {
      tryCatch({
        d    <- psych::describe(x_c)
        skew <- d$skew[1]
        kurt <- d$kurtosis[1]
      }, error = function(e) NULL)
    }

    skew_flag <- if (is.na(skew)) "—" else if (abs(skew) > 2) "Flag" else "OK"
    kurt_flag <- if (is.na(kurt)) "—" else if (abs(kurt) > 7) "Severe" else if (abs(kurt) > 3) "Moderate" else "OK"

    data.frame(
      Variable = v, N = n,
      Mean     = round(mn,  3),
      SD       = round(sd,  3),
      Median   = round(med, 3),
      Min      = round(mi,  3),
      Max      = round(mx,  3),
      Skewness = round(skew, 3),
      Kurtosis = round(kurt, 3),
      Skew_flag = skew_flag,
      Kurt_flag = kurt_flag,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# ── Zero-order correlations ───────────────────────────────────────────────────

get_correlations <- function(df, vars, method = "pearson") {
  vars  <- vars[vars %in% names(df)]
  if (length(vars) < 2) return(list(r = NULL, p = NULL, method = method))
  mat <- as.matrix(df[, vars, drop = FALSE])
  r_mat <- cor(mat, method = method, use = "pairwise.complete.obs")
  n     <- nrow(mat)
  # p-values via t-distribution: t = r * sqrt(n-2) / sqrt(1 - r^2), df = n-2
  p_mat <- matrix(NA_real_, nrow = nrow(r_mat), ncol = ncol(r_mat),
                  dimnames = dimnames(r_mat))
  for (i in seq_len(nrow(r_mat))) {
    for (j in seq_len(ncol(r_mat))) {
      if (i == j) { p_mat[i, j] <- NA_real_; next }
      r_val <- r_mat[i, j]
      if (is.na(r_val) || abs(r_val) >= 1) { p_mat[i, j] <- NA_real_; next }
      t_val <- r_val * sqrt(n - 2) / sqrt(1 - r_val^2)
      p_mat[i, j] <- 2 * pt(-abs(t_val), df = n - 2)
    }
  }
  list(r = r_mat, p = p_mat, method = method)
}

# ── Normality tests ───────────────────────────────────────────────────────────

run_normality_tests <- function(df, vars) {
  vars <- vars[vars %in% names(df)]
  if (length(vars) == 0) return(data.frame())

  has_nortest <- requireNamespace("nortest", quietly = TRUE)

  rows <- lapply(vars, function(v) {
    x   <- df[[v]]
    x_c <- x[!is.na(x)]
    n   <- length(x_c)

    # Defaults
    sw_stat <- NA_real_; sw_p <- NA_real_
    ad_stat <- NA_real_; ad_p <- NA_real_
    ks_stat <- NA_real_; ks_p <- NA_real_
    skew    <- NA_real_; kurt <- NA_real_

    if (n >= 3) {
      # Shapiro-Wilk (only n <= 5000)
      if (n <= 5000) {
        tryCatch({
          sw <- shapiro.test(x_c)
          sw_stat <- sw$statistic; sw_p <- sw$p.value
        }, error = function(e) NULL)
      }

      # Anderson-Darling
      if (has_nortest) {
        tryCatch({
          ad <- nortest::ad.test(x_c)
          ad_stat <- ad$statistic; ad_p <- ad$p.value
        }, error = function(e) NULL)
      }

      # KS test
      tryCatch({
        ks <- ks.test(x_c, "pnorm", mean(x_c), sd(x_c))
        ks_stat <- ks$statistic; ks_p <- ks$p.value
      }, error = function(e) NULL)

      # Skewness and excess kurtosis
      mn <- mean(x_c); sd_v <- sd(x_c)
      if (!is.na(sd_v) && sd_v > 0) {
        skew <- sum(((x_c - mn) / sd_v)^3) * n / ((n - 1) * (n - 2))
        if (n > 3) {
          k4   <- sum(((x_c - mn) / sd_v)^4)
          kurt <- (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * k4 -
                  (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
        }
      }
      if (requireNamespace("psych", quietly = TRUE)) {
        tryCatch({
          d <- psych::describe(x_c)
          skew <- d$skew[1]; kurt <- d$kurtosis[1]
        }, error = function(e) NULL)
      }
    }

    pfmt <- function(p) {
      if (is.na(p)) "—"
      else if (p < .001) "< .001"
      else sprintf("%.3f", p)
    }
    sfmt <- function(s) if (is.na(s)) "—" else sprintf("%.4f", s)
    sig_sw <- if (is.na(sw_p)) "—" else if (sw_p < .05) "Yes" else "No"
    sig_ad <- if (is.na(ad_p)) "—" else if (ad_p < .05) "Yes" else "No"
    sig_ks <- if (is.na(ks_p)) "—" else if (ks_p < .05) "Yes" else "No"

    data.frame(
      Variable  = v,
      N         = n,
      Skewness  = round(skew, 3),
      Kurtosis  = round(kurt, 3),
      SW_W      = sfmt(sw_stat),
      SW_p      = pfmt(sw_p),
      SW_sig    = sig_sw,
      AD_A      = sfmt(ad_stat),
      AD_p      = pfmt(ad_p),
      AD_sig    = sig_ad,
      KS_D      = sfmt(ks_stat),
      KS_p      = pfmt(ks_p),
      KS_sig    = sig_ks,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# ── Model string ──────────────────────────────────────────────────────────────

build_model_string <- function(latent_vars, extra_params = character(0)) {
  lines <- mapply(function(name, items) {
    paste0(name, " =~ ", paste(items, collapse = " + "))
  }, names(latent_vars), latent_vars, SIMPLIFY = TRUE)
  paste(c(lines, extra_params), collapse = "\n")
}

# ── Fit evaluation ────────────────────────────────────────────────────────────

get_fit_indices <- function(fit_obj) {
  all_fm <- lavaan::fitMeasures(fit_obj)
  pick   <- function(s, b) {
    if (s %in% names(all_fm)) unname(all_fm[s])
    else if (b %in% names(all_fm)) unname(all_fm[b])
    else NA_real_
  }
  list(
    cfi         = pick("cfi.scaled",            "cfi"),
    tli         = pick("tli.scaled",            "tli"),
    rmsea       = pick("rmsea.scaled",          "rmsea"),
    rmsea_lower = pick("rmsea.ci.lower.scaled", "rmsea.ci.lower"),
    rmsea_upper = pick("rmsea.ci.upper.scaled", "rmsea.ci.upper"),
    srmr        = if ("srmr" %in% names(all_fm)) unname(all_fm["srmr"])
                  else if ("wrmr" %in% names(all_fm)) unname(all_fm["wrmr"])
                  else NA_real_,
    srmr_label  = if ("srmr" %in% names(all_fm)) "SRMR" else "WRMR",
    chisq       = pick("chisq.scaled", "chisq"),
    df          = pick("df.scaled",    "df"),
    pvalue      = pick("pvalue.scaled","pvalue")
  )
}

evaluate_fit <- function(fi) {
  ok_cfi <- !is.na(fi$cfi)   && fi$cfi   >= FIT_THRESHOLDS$cfi_acceptable
  ok_rm  <- !is.na(fi$rmsea) && fi$rmsea <= FIT_THRESHOLDS$rmsea_acceptable
  g_cfi  <- !is.na(fi$cfi)   && fi$cfi   >= FIT_THRESHOLDS$cfi_good
  g_rm   <- !is.na(fi$rmsea) && fi$rmsea <= FIT_THRESHOLDS$rmsea_good
  g_srmr <- !is.na(fi$srmr)  && fi$srmr  <= FIT_THRESHOLDS$srmr_good
  if (g_cfi && g_rm && g_srmr) "GOOD"
  else if (ok_cfi && ok_rm)    "ACCEPTABLE"
  else                          "POOR"
}

interpret_fit <- function(fi) {
  parts <- character(0)
  q <- function(val, good, acc, dir = "ge") {
    if (dir == "ge") { if (val >= good) "good" else if (val >= acc) "acceptable" else "poor" }
    else             { if (val <= good) "good" else if (val <= acc) "acceptable" else "poor" }
  }
  if (!is.na(fi$cfi))
    parts <- c(parts, sprintf("CFI = %.3f (%s)", fi$cfi,
      q(fi$cfi, FIT_THRESHOLDS$cfi_good, FIT_THRESHOLDS$cfi_acceptable)))
  if (!is.na(fi$tli))
    parts <- c(parts, sprintf("TLI = %.3f (%s)", fi$tli,
      q(fi$tli, FIT_THRESHOLDS$cfi_good, FIT_THRESHOLDS$cfi_acceptable)))
  if (!is.na(fi$rmsea)) {
    ci    <- if (!is.na(fi$rmsea_lower)) sprintf(" [%.3f–%.3f]", fi$rmsea_lower, fi$rmsea_upper) else ""
    parts <- c(parts, sprintf("RMSEA = %.3f%s (%s)", fi$rmsea, ci,
      q(fi$rmsea, FIT_THRESHOLDS$rmsea_good, FIT_THRESHOLDS$rmsea_acceptable, "le")))
  }
  if (!is.na(fi$srmr))
    parts <- c(parts, sprintf("%s = %.3f (%s)", fi$srmr_label, fi$srmr,
      q(fi$srmr, FIT_THRESHOLDS$srmr_good, FIT_THRESHOLDS$srmr_acceptable, "le")))
  if (length(parts) == 0) return("Fit indices unavailable.")
  lead <- switch(evaluate_fit(fi),
    GOOD = "Good fit:", ACCEPTABLE = "Acceptable fit:",
    "Poor fit — consider applying modification indices:")
  paste0(lead, " ", paste(parts, collapse = "; "), ".")
}

# ── Factor loadings ───────────────────────────────────────────────────────────

get_factor_loadings <- function(fit_obj) {
  p    <- lavaan::parameterEstimates(fit_obj, standardized = TRUE)
  ld   <- p[p$op == "=~", ]
  if (nrow(ld) == 0) return(NULL)
  pfmt <- function(pv) if (is.na(pv)) "—" else if (pv < .001) "< .001" else sprintf("%.3f", pv)
  data.frame(
    Factor   = ld$lhs,
    Item     = ld$rhs,
    B        = round(ld$est,     3),
    SE       = round(ld$se,      3),
    p        = sapply(ld$pvalue, pfmt),
    Sig      = sapply(ld$pvalue, sig_stars),
    Beta     = round(ld$std.all, 3),
    Strength = sapply(abs(ld$std.all), function(l) {
      if (is.na(l)) "—" else if (l >= .70) "Strong" else if (l >= .40) "Moderate" else "Weak"
    }),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# ── CFA / SEM fitting ─────────────────────────────────────────────────────────

fit_cfa <- function(model_string, df, ordinal_cols, estimator,
                     missing_method = "pairwise", orthogonal = FALSE) {
  tryCatch(
    lavaan::cfa(model_string, data = df, estimator = estimator,
                ordered = if (length(ordinal_cols) > 0) ordinal_cols else NULL,
                missing = missing_method, orthogonal = orthogonal),
    error = function(e) list(error = e$message)
  )
}

fit_sem_model <- function(model_string, df, ordinal_cols, estimator,
                           missing_method = "pairwise") {
  tryCatch(
    lavaan::sem(model_string, data = df, estimator = estimator,
                ordered = if (length(ordinal_cols) > 0) ordinal_cols else NULL,
                missing = missing_method),
    error = function(e) list(error = e$message)
  )
}