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
    # rel is a matrix: rows = metrics (alpha, omega, ...), cols = factors
    # Transpose so factors are rows, metrics are columns
    rel_df <- as.data.frame(t(rel))
    rel_df$Factor <- rownames(rel_df)
    rownames(rel_df) <- NULL

    # semTools versions differ in exact names; handle both alpha and alpha.ord
    # omega3 = omega_t (total); omega = omega_h (hierarchical); omega2 = partial hierarchical (omit)
    # Prefer "alpha" column, fall back to "alpha.ord"
    if (!"alpha" %in% names(rel_df) && "alpha.ord" %in% names(rel_df))
      names(rel_df)[names(rel_df) == "alpha.ord"] <- "alpha"

    # Keep only the meaningful columns; drop omega2 (partial hierarchical — confusing for users)
    cols_want   <- c("Factor", "alpha", "omega", "omega3", "avevar")
    cols_keep   <- intersect(cols_want, names(rel_df))
    rel_df      <- rel_df[, cols_keep, drop = FALSE]

    col_rename  <- c(alpha = "α (Cronbach)", omega = "ω_h (hierarchical)",
                     omega3 = "ω_t (total)", avevar = "AVE")
    names(rel_df) <- ifelse(names(rel_df) %in% names(col_rename),
                            col_rename[names(rel_df)], names(rel_df))
    for (nm in setdiff(names(rel_df), "Factor"))
      rel_df[[nm]] <- round(suppressWarnings(as.numeric(rel_df[[nm]])), 3)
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
    Beta     = round(ld$std.all, 3),
    Sig      = sapply(ld$pvalue, sig_stars),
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

# ── SEM path extraction ───────────────────────────────────────────────────────

get_sem_paths <- function(fit_obj, latent_names) {
  p  <- lavaan::parameterEstimates(fit_obj, standardized = TRUE)
  st <- p[p$op == "~" & p$lhs %in% latent_names, ]
  if (nrow(st) == 0) return(NULL)
  pfmt <- function(pv) if (is.na(pv)) "—" else if (pv < .001) "< .001" else sprintf("%.3f", pv)
  data.frame(
    Path     = paste0(st$lhs, " ~ ", st$rhs),
    B        = round(st$est,     3),
    SE       = round(st$se,      3),
    p        = sapply(st$pvalue, pfmt),
    Beta     = round(st$std.all, 3),
    Sig      = sapply(st$pvalue, sig_stars),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# ── Modification indices ──────────────────────────────────────────────────────

get_within_factor_mi <- function(fit_obj, latent_vars, already_added = character(0)) {
  mi_df <- tryCatch(lavaan::modindices(fit_obj, sort. = TRUE, maximum.number = 50),
                    error = function(e) NULL)
  if (is.null(mi_df) || nrow(mi_df) == 0) return(NULL)
  all_items     <- unlist(latent_vars)
  var_to_factor <- setNames(rep(names(latent_vars), sapply(latent_vars, length)), all_items)
  mi_f <- mi_df[mi_df$op == "~~" & mi_df$lhs %in% all_items & mi_df$rhs %in% all_items &
                mi_df$lhs != mi_df$rhs & !is.na(mi_df$mi) & mi_df$mi > MI_THRESHOLD, ]
  if (nrow(mi_f) > 0) {
    same <- mapply(function(l, r) var_to_factor[l] == var_to_factor[r], mi_f$lhs, mi_f$rhs)
    mi_f <- mi_f[same, ]
  }
  if (nrow(mi_f) > 0 && length(already_added) > 0) {
    fwd <- paste0(mi_f$lhs, " ~~ ", mi_f$rhs); rev <- paste0(mi_f$rhs, " ~~ ", mi_f$lhs)
    mi_f <- mi_f[!(fwd %in% already_added | rev %in% already_added), ]
  }
  if (nrow(mi_f) == 0) return(NULL)
  data.frame(Parameter = paste0(mi_f$lhs, " ~~ ", mi_f$rhs), MI = round(mi_f$mi, 2),
             EPC = round(mi_f$epc, 3), Factor = var_to_factor[mi_f$lhs],
             stringsAsFactors = FALSE, row.names = NULL) |> head(15)
}

get_structural_mi <- function(fit_obj, latent_names, already_added = character(0)) {
  mi_df <- tryCatch(lavaan::modindices(fit_obj, sort. = TRUE, maximum.number = 50),
                    error = function(e) NULL)
  if (is.null(mi_df) || nrow(mi_df) == 0) return(NULL)
  mi_f <- mi_df[!is.na(mi_df$mi) & mi_df$mi > MI_THRESHOLD &
    ((mi_df$op == "~~" & mi_df$lhs %in% latent_names & mi_df$rhs %in% latent_names &
        mi_df$lhs != mi_df$rhs) |
     (mi_df$op == "~"  & mi_df$lhs %in% latent_names & mi_df$rhs %in% latent_names)), ]
  if (nrow(mi_f) == 0) return(NULL)
  pstr <- paste(mi_f$lhs, mi_f$op, mi_f$rhs); rstr <- paste(mi_f$rhs, mi_f$op, mi_f$lhs)
  if (length(already_added) > 0) mi_f <- mi_f[!(pstr %in% already_added | rstr %in% already_added), ]
  if (nrow(mi_f) == 0) return(NULL)
  data.frame(Parameter = paste(mi_f$lhs, mi_f$op, mi_f$rhs), MI = round(mi_f$mi, 2),
             EPC = round(mi_f$epc, 3), stringsAsFactors = FALSE, row.names = NULL) |> head(15)
}

# ── modsem ────────────────────────────────────────────────────────────────────

inject_interaction <- function(model_string, outcome, x_var, z_var) {
  term  <- paste0(x_var, ":", z_var)
  lines <- strsplit(model_string, "\n")[[1]]
  idx   <- grep(paste0("^\\s*", outcome, "\\s*~"), lines)
  if (length(idx) > 0) {
    eq <- lines[idx[1]]
    if (!grepl(paste0("\\b", x_var, "\\b"), eq)) eq <- paste0(eq, " + ", x_var)
    if (!grepl(paste0("\\b", z_var, "\\b"), eq)) eq <- paste0(eq, " + ", z_var)
    lines[idx[1]] <- paste0(eq, " + ", term)
  } else {
    lines <- c(lines, paste0(outcome, " ~ ", x_var, " + ", z_var, " + ", term))
  }
  paste(lines, collapse = "\n")
}

run_modsem <- function(model_string, df, method, nodes = 24,
                        robust_se = FALSE, adaptive_quad = FALSE) {
  args <- list(model_string, df, method = method, verbose = FALSE)
  if (method == "lms") {
    args$nodes        <- nodes
    args$adaptive.quad <- adaptive_quad
  }
  if (robust_se && method %in% c("lms", "qml")) args$robust.se <- TRUE

  tryCatch({
    result <- NULL
    suppressMessages(invisible(capture.output(
      result <- do.call(modsem::modsem, args),
      type = "output"
    )))
    result
  }, error = function(e) list(error = e$message))
}

# Returns a cleaned character string (no EM iteration lines)
summarise_modsem <- function(fit_obj, method) {
  raw <- tryCatch({
    if (method %in% c("lms", "qml")) {
      capture.output(summary(fit_obj, standardized = TRUE, fit = TRUE, adjusted = TRUE))
    } else {
      capture.output(suppressMessages(summary(fit_obj, standardized = TRUE)))
    }
  }, error = function(e) {
    tryCatch(capture.output(summary(fit_obj)), error = function(e2) "Summary unavailable.")
  })

  drop <- grepl(
    "Eval=|ΔLL=|relΔLL=|LogLik=|^\\s*iter|^\\s*EM|convergence|^\\s*$",
    raw, perl = TRUE, ignore.case = TRUE
  )
  clean <- raw[!drop]

  out <- character(0); prev_blank <- FALSE
  for (ln in clean) {
    is_blank <- !nzchar(trimws(ln))
    if (is_blank && prev_blank) next
    out       <- c(out, ln)
    prev_blank <- is_blank
  }
  paste(out, collapse = "\n")
}

# ── Simple slopes ─────────────────────────────────────────────────────────────

extract_modsem_params <- function(fit_obj) {
  r <- tryCatch(lavaan::parameterEstimates(fit_obj, standardized = TRUE), error = function(e) NULL)
  if (!is.null(r) && is.data.frame(r) && "est" %in% names(r) && nrow(r) > 0) return(r)

  r <- tryCatch(lavaan::parameterEstimates(fit_obj@lavaan, standardized = TRUE), error = function(e) NULL)
  if (!is.null(r) && is.data.frame(r) && nrow(r) > 0) return(r)

  r <- tryCatch({
    fn <- utils::getFromNamespace("parameter_estimates", "modsem")
    fn(fit_obj)
  }, error = function(e) NULL)
  if (!is.null(r) && is.data.frame(r) && "est" %in% names(r)) return(r)

  cfs <- tryCatch(coef(fit_obj), error = function(e) NULL)
  if (!is.null(cfs) && length(cfs) > 0 && !is.null(names(cfs))) {
    nms   <- names(cfs)
    tilde <- grepl("~", nms, fixed = TRUE)
    if (any(tilde)) {
      pts  <- strsplit(nms[tilde], "~", fixed = TRUE)
      lhs  <- sapply(pts, `[`, 1)
      rhs  <- sapply(pts, function(p) paste(p[-1], collapse = "~"))
      return(data.frame(
        lhs = lhs, op = "~", rhs = rhs,
        est = unname(cfs[tilde]),
        se = NA_real_, z = NA_real_, pvalue = NA_real_, std.all = NA_real_,
        stringsAsFactors = FALSE
      ))
    }
  }
  NULL
}

# Simple slopes at -1 SD, mean (0), and +1 SD of the moderator
run_simple_slopes <- function(fit_obj, x_var, z_var, y_var) {
  term <- paste0(x_var, ":", z_var)

  params <- extract_modsem_params(fit_obj)
  b_x    <- numeric(0)
  b_xz   <- numeric(0)

  if (!is.null(params) && is.data.frame(params) && "est" %in% names(params)) {
    if (all(c("lhs", "op", "rhs") %in% names(params))) {
      b_x  <- params$est[params$lhs == y_var & params$op == "~" & params$rhs == x_var]
      b_xz <- params$est[params$lhs == y_var & params$op == "~" & params$rhs == term]
    }
  }

  if (length(b_x) == 0 || length(b_xz) == 0) {
    cfs <- tryCatch(coef(fit_obj), error = function(e) NULL)
    if (!is.null(cfs) && !is.null(names(cfs))) {
      nms <- names(cfs)
      find_param <- function(pat) {
        idx <- which(grepl(pat, nms, perl = TRUE))
        if (length(idx) > 0) unname(cfs[idx[1]]) else numeric(0)
      }
      if (length(b_x)  == 0) b_x  <- find_param(sprintf("^%s\\s*~\\s*%s$",  y_var, x_var))
      if (length(b_xz) == 0) b_xz <- find_param(sprintf("^%s\\s*~\\s*%s\\s*:\\s*%s$",
                                                          y_var, x_var, z_var))
    }
  }

  if (length(b_x) == 0 || length(b_xz) == 0) {
    avail <- tryCatch(paste(names(coef(fit_obj)), collapse = ", "), error = function(e) "unknown")
    return(list(error = paste0(
      "Could not locate the path coefficients for '", y_var, " ~ ", x_var, "' and/or '",
      y_var, " ~ ", term, "'. Available parameters: ", avail
    )))
  }

  b_x <- b_x[1]; b_xz <- b_xz[1]
  slope_low  <- b_x + b_xz * (-1)
  slope_mean <- b_x                    # effect at mean of Z (z = 0)
  slope_high <- b_x + b_xz * (+1)

  vcov_mat <- tryCatch(vcov(fit_obj), error = function(e) NULL)
  se_low <- NA; se_mean <- NA; se_high <- NA
  t_low  <- NA; t_mean  <- NA; t_high  <- NA
  p_low  <- NA; p_mean  <- NA; p_high  <- NA

  if (!is.null(vcov_mat) && !is.null(rownames(vcov_mat))) {
    rn  <- rownames(vcov_mat)
    xi  <- which(rn %in% c(paste0(y_var, "~", x_var), paste0(y_var, " ~ ", x_var)))
    xzi <- which(rn %in% c(paste0(y_var, "~", term),  paste0(y_var, " ~ ", term)))
    if (length(xi) > 0 && length(xzi) > 0) {
      vx   <- vcov_mat[xi[1], xi[1]]
      vxz  <- vcov_mat[xzi[1], xzi[1]]
      cxxz <- vcov_mat[xi[1], xzi[1]]

      se_mean_v <- sqrt(max(0, vx))
      t_mean_v  <- if (se_mean_v > 0) slope_mean / se_mean_v else NA
      se_mean   <- se_mean_v
      t_mean    <- t_mean_v
      p_mean    <- if (!is.na(t_mean)) 2 * pnorm(-abs(t_mean)) else NA

      for (zval in c(-1, 1)) {
        se_v <- sqrt(max(0, vx + zval^2 * vxz + 2 * zval * cxxz))
        slp  <- b_x + b_xz * zval
        t_v  <- if (se_v > 0) slp / se_v else NA
        p_v  <- if (!is.na(t_v)) 2 * pnorm(-abs(t_v)) else NA
        if (zval == -1) { se_low  <- se_v; t_low  <- t_v; p_low  <- p_v }
        else            { se_high <- se_v; t_high <- t_v; p_high <- p_v }
      }
    }
  }

  list(
    slope_low  = slope_low,  se_low  = se_low,  t_low  = t_low,  p_low  = p_low,
    slope_mean = slope_mean, se_mean = se_mean, t_mean = t_mean, p_mean = p_mean,
    slope_high = slope_high, se_high = se_high, t_high = t_high, p_high = p_high,
    b_x = b_x, b_xz = b_xz, x_var = x_var, z_var = z_var, y_var = y_var
  )
}

# Difference test: H0: slope_high == slope_low (equivalently H0: beta_XZ == 0)
run_difference_test <- function(slopes) {
  b_xz  <- slopes$b_xz
  delta <- slopes$slope_high - slopes$slope_low  # always = 2 * b_xz

  se_delta <- NA_real_; t_delta <- NA_real_; p_delta <- NA_real_

  if (!is.na(slopes$se_high) && !is.na(slopes$se_low) && !is.na(slopes$se_mean)) {
    vx    <- slopes$se_mean^2
    vxz   <- (slopes$se_high^2 + slopes$se_low^2) / 2 - vx
    se_xz <- sqrt(max(0, vxz))
    se_delta <- 2 * se_xz
    if (se_delta > 0) {
      t_delta <- delta / se_delta
      p_delta <- 2 * pnorm(-abs(t_delta))
    }
  }

  list(b_xz = b_xz, delta = delta, se_delta = se_delta,
       t_delta = t_delta, p_delta = p_delta)
}

# Johnson-Neyman: solve for Z values where the slope of X on Y crosses +/-z_crit
run_johnson_neyman <- function(slopes, alpha = 0.05) {
  if (is.na(slopes$se_high) || is.na(slopes$se_low) || is.na(slopes$se_mean))
    return(list(error = paste(
      "Johnson-Neyman requires standard errors.",
      "SEs are unavailable for DA methods (LMS/QML) without vcov() access.",
      "Try a PI method (e.g., dblcent) for J-N analysis."
    )))

  b_x  <- slopes$b_x;  b_xz <- slopes$b_xz
  vx   <- slopes$se_mean^2
  vxz  <- (slopes$se_high^2 + slopes$se_low^2) / 2 - vx
  cov  <- (slopes$se_high^2 - slopes$se_low^2) / 4

  z_crit <- qnorm(1 - alpha / 2)

  A <- b_xz^2 - z_crit^2 * vxz
  B <- 2 * (b_x * b_xz - z_crit^2 * cov)
  C <- b_x^2 - z_crit^2 * vx

  jn_points <- NULL
  if (abs(A) < 1e-10) {
    if (abs(B) > 1e-10) jn_points <- c(-C / B)
  } else {
    disc <- B^2 - 4 * A * C
    if (disc >= 0) jn_points <- sort(c((-B - sqrt(disc)) / (2 * A), (-B + sqrt(disc)) / (2 * A)))
  }

  list(jn_points = jn_points, alpha = alpha, z_crit = z_crit,
       A = A, B = B, C = C, b_x = b_x, b_xz = b_xz, vx = vx, vxz = vxz, cov = cov)
}

# Johnson-Neyman plot: t-statistic of slope as a function of Z
plot_johnson_neyman <- function(jn_result, z_var, x_var, y_var, z_obs = NULL) {
  if (!is.null(jn_result$error)) {
    plot.new()
    text(0.5, 0.5, jn_result$error, cex = 0.85, col = "#b71c1c")
    return(invisible(NULL))
  }

  z_lo <- if (!is.null(z_obs)) min(quantile(z_obs, 0.01, na.rm = TRUE), -3) else -3
  z_hi <- if (!is.null(z_obs)) max(quantile(z_obs, 0.99, na.rm = TRUE),  3) else  3
  zr   <- seq(z_lo, z_hi, length.out = 300)

  b_x  <- jn_result$b_x;  b_xz <- jn_result$b_xz
  vx   <- jn_result$vx;   vxz  <- jn_result$vxz; cov <- jn_result$cov
  z_c  <- jn_result$z_crit

  slope_v <- b_x + b_xz * zr
  se_v    <- sqrt(pmax(0, vx + zr^2 * vxz + 2 * zr * cov))
  t_v     <- ifelse(se_v > 0, slope_v / se_v, NA_real_)

  df_jn <- data.frame(Z = zr, t_stat = t_v, sig = abs(t_v) >= z_c)

  pts_in <- if (!is.null(jn_result$jn_points))
    jn_result$jn_points[jn_result$jn_points >= z_lo & jn_result$jn_points <= z_hi]
  else NULL

  subtitle <- if (is.null(jn_result$jn_points) || length(jn_result$jn_points) == 0) {
    "No J-N points found — slope is non-significant throughout, or always significant."
  } else if (length(pts_in) == 0) {
    sprintf("J-N points (%.3f, %.3f) are outside the plotted range.",
            jn_result$jn_points[1], jn_result$jn_points[length(jn_result$jn_points)])
  } else {
    paste("J-N points (significance boundaries):",
          paste(sprintf("%.3f", pts_in), collapse = " and "))
  }

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    plot(zr, t_v, type = "l", col = "#2171B5", lwd = 2,
         xlab = z_var, ylab = "t-statistic of X->Y slope",
         main = "Johnson-Neyman: Region of Significance")
    abline(h = c(-z_c, z_c), lty = 2, col = "#c62828", lwd = 1.2)
    abline(h = 0, col = "grey60")
    if (!is.null(pts_in)) abline(v = pts_in, lty = 3, col = "#F57C00", lwd = 1.5)
    return(invisible(NULL))
  }

  p <- ggplot2::ggplot(df_jn, ggplot2::aes(x = Z, y = t_stat)) +
    ggplot2::geom_hline(yintercept = 0, color = "grey70", linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = c(-z_c, z_c), linetype = "dashed",
                        color = "#c62828", linewidth = 0.8) +
    ggplot2::geom_ribbon(
      data = df_jn[df_jn$sig == TRUE, ],
      ggplot2::aes(ymin = -Inf, ymax = Inf), fill = "#238B45", alpha = 0.10
    ) +
    ggplot2::geom_line(color = "#2171B5", linewidth = 1.3)

  if (!is.null(pts_in) && length(pts_in) > 0) {
    for (pt in pts_in)
      p <- p + ggplot2::geom_vline(xintercept = pt, linetype = "longdash",
                                    color = "#F57C00", linewidth = 1.0) +
               ggplot2::annotate("text", x = pt, y = max(t_v, na.rm = TRUE) * 0.9,
                                  label = sprintf("%.3f", pt), color = "#F57C00",
                                  hjust = -0.15, size = 3.5)
  }

  if (!is.null(z_obs))
    p <- p + ggplot2::geom_rug(data = data.frame(Z = z_obs), ggplot2::aes(x = Z, y = NULL),
                                color = "grey40", alpha = 0.35, sides = "b")

  p + ggplot2::annotate("text", x = z_lo + (z_hi - z_lo) * 0.02,
                          y = z_c + max(abs(t_v), na.rm = TRUE) * 0.06,
                          label = sprintf("+/-%.2f (alpha = %.2f)", z_c, jn_result$alpha),
                          color = "#c62828", size = 3, hjust = 0) +
    ggplot2::labs(
      x        = sprintf("%s (standardized)", z_var),
      y        = sprintf("t-statistic: effect of %s on %s", x_var, y_var),
      title    = "Johnson-Neyman: Region of Significance",
      subtitle = subtitle
    ) +
    ggplot2::theme_classic(base_size = 13) +
    ggplot2::theme(
      plot.title    = ggplot2::element_text(size = 12),
      plot.subtitle = ggplot2::element_text(size = 10, color = "#555555")
    )
}

# ── Simple slopes plot ────────────────────────────────────────────────────────

SLOPE_COLORS <- c(low = "#2171B5", mean_z = "#6A51A3", high = "#238B45")

plot_simple_slopes <- function(slopes, x_var, z_var, y_var,
                                show_mean = FALSE, show_ci = FALSE) {
  xr <- seq(-2.5, 2.5, 0.1)

  lvls <- list(
    list(id = "low",  label = sprintf("Low %s (-1 SD)", z_var),
         slope = slopes$slope_low,  se = slopes$se_low,  col = SLOPE_COLORS["low"]),
    list(id = "high", label = sprintf("High %s (+1 SD)", z_var),
         slope = slopes$slope_high, se = slopes$se_high, col = SLOPE_COLORS["high"])
  )
  if (show_mean)
    lvls <- append(lvls, list(
      list(id = "mean_z", label = sprintf("Mean %s (0 SD)", z_var),
           slope = slopes$slope_mean, se = slopes$se_mean, col = SLOPE_COLORS["mean_z"])
    ), after = 1)

  label_order <- sapply(lvls, `[[`, "label")
  col_map     <- setNames(sapply(lvls, `[[`, "col"), label_order)

  rows <- lapply(lvls, function(ld) {
    ci_ok <- show_ci && !is.na(ld$se) && ld$se > 0
    data.frame(
      X     = xr,
      Y     = ld$slope * xr,
      Level = ld$label,
      Y_lo  = if (ci_ok) (ld$slope - 1.96 * ld$se) * xr else NA_real_,
      Y_hi  = if (ci_ok) (ld$slope + 1.96 * ld$se) * xr else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  df_p        <- do.call(rbind, rows)
  df_p$Level  <- factor(df_p$Level, levels = label_order)

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    yr <- range(c(slopes$slope_low * xr, slopes$slope_high * xr,
                  if (show_mean) slopes$slope_mean * xr else NULL), na.rm = TRUE)
    plot(xr, slopes$slope_low * xr, type = "l", lwd = 2,
         col = SLOPE_COLORS["low"], ylim = yr,
         xlab = paste(x_var, "(standardized)"),
         ylab = paste(y_var, "(standardized)"),
         main = sprintf("Simple Slopes: %s -> %s by levels of %s", x_var, y_var, z_var))
    if (show_mean) lines(xr, slopes$slope_mean * xr, lwd = 2, col = SLOPE_COLORS["mean_z"])
    lines(xr, slopes$slope_high * xr, lwd = 2, col = SLOPE_COLORS["high"])
    abline(h = 0, lty = 2, col = "grey60", lwd = 0.8)
    leg_labs <- label_order
    leg_cols <- unname(col_map[leg_labs])
    legend("topleft", legend = leg_labs, col = leg_cols, lwd = 2, bty = "n")
    return(invisible(NULL))
  }

  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = X, y = Y, color = Level)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey70", linewidth = 0.6) +
    ggplot2::geom_line(linewidth = 1.4) +
    ggplot2::scale_color_manual(values = col_map) +
    ggplot2::labs(
      x     = sprintf("%s (standardized)", x_var),
      y     = sprintf("%s (standardized)", y_var),
      title = sprintf("Simple Slopes: Effect of %s on %s at levels of %s", x_var, y_var, z_var),
      color = NULL
    ) +
    ggplot2::theme_classic(base_size = 13) +
    ggplot2::theme(legend.position = "bottom",
                   plot.title = ggplot2::element_text(size = 12))

  has_ci <- show_ci && any(!is.na(df_p$Y_lo))
  if (has_ci)
    p <- p +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = Y_lo, ymax = Y_hi, fill = Level),
                           alpha = 0.12, color = NA) +
      ggplot2::scale_fill_manual(values = col_map, guide = "none")

  p
}

# ── Mediation (indirect effects) — supports simple, parallel, serial ──────────

# med_paths: list of lists, each with:
#   type = "simple": list(type="simple", x, m, y)
#   type = "parallel": list(type="parallel", x, ms=c("M1","M2",...), y)
#   type = "serial": list(type="serial", x, m1, m2, y)
#
# For backward compatibility: old-style list(x, m, y) treated as simple.
run_mediation_sem <- function(cfa_model, df, ordinal_cols, estimator, missing_method,
                               med_paths, n_bootstrap = 200, use_bootstrap = TRUE) {
  if (length(med_paths) == 0) return(list(error = "No mediation paths defined."))

  # Bootstrap in lavaan requires plain ML — only override when bootstrapping.
  # When use_bootstrap=FALSE the user's chosen estimator is kept unchanged.
  estimator_note <- NULL
  med_estimator  <- estimator
  if (use_bootstrap && toupper(estimator) != "ML") {
    med_estimator  <- "ML"
    estimator_note <- paste0(
      "Bootstrap requires the plain ML estimator. Your main estimator (",
      estimator, ") was switched to ML for this step. ",
      "Indicators are treated as continuous — interpret indirect effects accordingly."
    )
  }

  # Build labeled structural syntax for all path types
  a_lines   <- character(0)
  b_lines   <- character(0)
  def_lines <- character(0)
  def_counter <- 0L

  for (i in seq_along(med_paths)) {
    p <- med_paths[[i]]

    # Backward compat: old-style list(x, m, y) = simple
    ptype <- if (!is.null(p$type)) p$type else "simple"

    if (ptype == "simple") {
      def_counter <- def_counter + 1L
      idx         <- def_counter
      a_lb <- sprintf("a%d", idx); b_lb <- sprintf("b%d", idx); c_lb <- sprintf("cp%d", idx)
      a_lines   <- c(a_lines,   sprintf("%s ~ %s * %s", p$m, a_lb, p$x))
      b_lines   <- c(b_lines,   sprintf("%s ~ %s * %s", p$y, b_lb, p$m))
      b_lines   <- c(b_lines,   sprintf("%s ~ %s * %s", p$y, c_lb, p$x))
      def_lines <- c(def_lines,
        sprintf("ind%d := %s * %s", idx, a_lb, b_lb),
        sprintf("tot%d := %s * %s + %s", idx, a_lb, b_lb, c_lb)
      )

    } else if (ptype == "parallel") {
      ms <- p$ms
      if (is.null(ms) || length(ms) < 2) next
      # Direct effect
      def_counter <- def_counter + 1L
      idx         <- def_counter
      c_lb        <- sprintf("cp%d", idx)
      b_lines     <- c(b_lines, sprintf("%s ~ %s * %s", p$y, c_lb, p$x))
      ind_terms   <- character(0)
      for (j in seq_along(ms)) {
        a_lb <- sprintf("a%d_%d", idx, j); b_lb <- sprintf("b%d_%d", idx, j)
        a_lines   <- c(a_lines, sprintf("%s ~ %s * %s", ms[j], a_lb, p$x))
        b_lines   <- c(b_lines, sprintf("%s ~ %s * %s", p$y,   b_lb, ms[j]))
        def_lines <- c(def_lines,
          sprintf("ind%d_%d := %s * %s", idx, j, a_lb, b_lb))
        ind_terms <- c(ind_terms, sprintf("%s * %s", a_lb, b_lb))
      }
      def_lines <- c(def_lines,
        sprintf("total_ind%d := %s", idx, paste(ind_terms, collapse = " + ")),
        sprintf("tot%d := %s + %s", idx, paste(ind_terms, collapse = " + "), c_lb)
      )

    } else if (ptype == "serial") {
      def_counter <- def_counter + 1L
      idx         <- def_counter
      a_lb  <- sprintf("a%d",  idx); d_lb  <- sprintf("d%d",  idx)
      b_lb  <- sprintf("b%d",  idx); c_lb  <- sprintf("cp%d", idx)
      a_lines   <- c(a_lines,   sprintf("%s ~ %s * %s",  p$m1, a_lb, p$x))
      a_lines   <- c(a_lines,   sprintf("%s ~ %s * %s",  p$m2, d_lb, p$m1))
      b_lines   <- c(b_lines,   sprintf("%s ~ %s * %s",  p$y,  b_lb, p$m2))
      b_lines   <- c(b_lines,   sprintf("%s ~ %s * %s",  p$y,  c_lb, p$x))
      def_lines <- c(def_lines,
        sprintf("ind_serial%d := %s * %s * %s", idx, a_lb, d_lb, b_lb),
        sprintf("tot%d := %s * %s * %s + %s",  idx, a_lb, d_lb, b_lb, c_lb)
      )
    }
  }

  struct <- paste(unique(c(a_lines, b_lines, def_lines)), collapse = "\n")
  full   <- paste(c(cfa_model, struct), collapse = "\n")

  tryCatch({
    if (use_bootstrap) {
      fit <- lavaan::sem(full, data = df, estimator = med_estimator,
                         ordered  = if (length(ordinal_cols) > 0) ordinal_cols else NULL,
                         missing  = missing_method,
                         se       = "bootstrap", bootstrap = n_bootstrap,
                         parallel = "no")
      params <- lavaan::parameterEstimates(fit, boot.ci.type = "bca.simple", level = 0.95)
    } else {
      fit <- lavaan::sem(full, data = df, estimator = estimator,
                         ordered  = if (length(ordinal_cols) > 0) ordinal_cols else NULL,
                         missing  = missing_method,
                         se       = "standard")
      params <- lavaan::parameterEstimates(fit, level = 0.95)
      estimator_note <- if (!is.null(estimator_note)) estimator_note else NULL
    }

    ind_rows <- params[grepl("^(ind|tot|total_ind)", params$lhs) & params$op == ":=", ]
    if (nrow(ind_rows) == 0) return(list(error = "No indirect effects found in output."))

    pfmt <- function(pv) if (is.na(pv)) "—" else if (pv < .001) "< .001" else sprintf("%.3f", pv)
    tbl  <- data.frame(
      Effect   = ind_rows$lhs,
      Estimate = round(ind_rows$est, 4),
      SE       = round(ind_rows$se, 4),
      `95% CI` = sprintf("[%.4f, %.4f]", ind_rows$ci.lower, ind_rows$ci.upper),
      p        = sapply(ind_rows$pvalue, pfmt),
      Sig      = sapply(ind_rows$pvalue, sig_stars),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    list(fit = fit, table = tbl, model_string = full,
         estimator_note = estimator_note, use_bootstrap = use_bootstrap)
  }, error = function(e) list(error = e$message))
}

# ── Enumerate moderation paths from mediation chains ──────────────────────────

enumerate_moderation_paths <- function(med_paths) {
  paths <- list()
  seen  <- character(0)
  add_path <- function(x, y, label) {
    key <- paste(x, y, sep = "->")
    if (!key %in% seen) {
      paths[[length(paths) + 1]] <<- list(x = x, y = y, label = label)
      seen <<- c(seen, key)
    }
  }
  for (p in med_paths) {
    ptype <- p$type %||% "simple"
    if (ptype == "simple") {
      add_path(p$x, p$m, sprintf("a-path: %s → %s", p$x, p$m))
      add_path(p$m, p$y, sprintf("b-path: %s → %s", p$m, p$y))
      add_path(p$x, p$y, sprintf("direct: %s → %s", p$x, p$y))
    } else if (ptype == "parallel") {
      for (m in p$ms) {
        add_path(p$x, m,   sprintf("a-path: %s → %s", p$x, m))
        add_path(m,   p$y, sprintf("b-path: %s → %s", m,   p$y))
      }
      add_path(p$x, p$y, sprintf("direct: %s → %s", p$x, p$y))
    } else if (ptype == "serial") {
      add_path(p$x,  p$m1, sprintf("a-path: %s → %s", p$x,  p$m1))
      add_path(p$m1, p$m2, sprintf("d-path: %s → %s", p$m1, p$m2))
      add_path(p$m2, p$y,  sprintf("b-path: %s → %s", p$m2, p$y))
      add_path(p$x,  p$y,  sprintf("direct: %s → %s", p$x,  p$y))
    }
  }
  paths
}

# ── Multi-path moderation test helper ─────────────────────────────────────────

test_moderated_path <- function(cfa_model, df, ordinal_cols, y_var, x_var, w_var,
                                 modsem_method, nodes = 24) {
  # Build minimal structural model: x -> y with w as moderator
  interaction_term <- paste0(x_var, ":", w_var)
  struct_line <- sprintf("%s ~ %s + %s + %s", y_var, x_var, w_var, interaction_term)
  model_string <- paste(c(cfa_model, struct_line), collapse = "\n")

  result <- run_modsem(model_string, df, modsem_method, nodes)

  if (is.list(result) && !is.null(result[["error"]])) {
    return(list(error = result[["error"]]))
  }

  params <- extract_modsem_params(result)
  if (is.null(params) || !is.data.frame(params)) {
    return(list(error = "Could not extract parameters from modsem result."))
  }

  # Find interaction term
  int_row <- NULL
  if (all(c("lhs", "op", "rhs") %in% names(params))) {
    int_row <- params[params$lhs == y_var & params$op == "~" &
                        params$rhs == interaction_term, ]
  }
  if (is.null(int_row) || nrow(int_row) == 0) {
    # Try alternate naming
    alt_term <- paste0(w_var, ":", x_var)
    if (all(c("lhs", "op", "rhs") %in% names(params))) {
      int_row <- params[params$lhs == y_var & params$op == "~" &
                          params$rhs == alt_term, ]
    }
  }
  if (is.null(int_row) || nrow(int_row) == 0) {
    return(list(error = paste("Interaction term not found. Available:",
                              paste(params$rhs[params$lhs == y_var], collapse = ", "))))
  }

  row <- int_row[1, ]
  list(
    est = row$est,
    se  = if ("se"     %in% names(row)) row$se     else NA_real_,
    t   = if ("z"      %in% names(row)) row$z      else if ("t" %in% names(row)) row$t else NA_real_,
    p   = if ("pvalue" %in% names(row)) row$pvalue else NA_real_,
    fit = result  # full modsem fit object for downstream simple slopes / JN analysis
  )
}

# ── Shared semPlot helper ─────────────────────────────────────────────────────

draw_sem_diagram <- function(fit_obj) {
  old_par <- par(mar = c(1, 1, 1, 1))
  on.exit(par(old_par))
  semPlot::semPaths(
    fit_obj,
    what         = "std",
    layout       = "tree2",
    style        = "lisrel",
    edge.label.cex = 0.72,
    nCharNodes   = 0,
    title        = FALSE,
    fade         = FALSE,
    residuals    = FALSE,
    intercepts   = FALSE,
    sizeMan      = 5,
    sizeLat      = 9,
    curve        = 1.5,
    rotation     = 2
  )
}

# ── CFA-only export ───────────────────────────────────────────────────────────

generate_cfa_output_dir <- function(cfa_fit, latent_vars, cfa_extra,
                                     estimator = "WLSMV", missing_method = "pairwise") {
  tmp <- file.path(tempdir(), paste0("cfa_", format(Sys.time(), "%H%M%S")))
  dir.create(tmp, showWarnings = FALSE)

  fi <- get_fit_indices(cfa_fit)
  write.csv(data.frame(
    CFI = round(fi$cfi, 4), TLI = round(fi$tli, 4),
    RMSEA = round(fi$rmsea, 4), RMSEA_lower = round(fi$rmsea_lower, 4),
    RMSEA_upper = round(fi$rmsea_upper, 4),
    SRMR = round(fi$srmr, 4), SRMR_type = fi$srmr_label,
    Chisq = round(fi$chisq, 3), df = fi$df, pvalue = round(fi$pvalue, 4),
    Estimator = estimator, Missing = missing_method,
    Status = evaluate_fit(fi), stringsAsFactors = FALSE
  ), file.path(tmp, "cfa_fit_indices.csv"), row.names = FALSE)

  params <- tryCatch(lavaan::parameterEstimates(cfa_fit, standardized = TRUE),
                     error = function(e) lavaan::parameterEstimates(cfa_fit))
  write.csv(params, file.path(tmp, "cfa_parameter_estimates.csv"), row.names = FALSE)

  ld <- get_factor_loadings(cfa_fit)
  if (!is.null(ld)) write.csv(ld, file.path(tmp, "cfa_loadings.csv"), row.names = FALSE)

  writeLines(
    capture.output(lavaan::summary(cfa_fit, fit.measures = TRUE, standardized = TRUE)),
    file.path(tmp, "cfa_lavaan_summary.txt")
  )

  if (length(cfa_extra) > 0)
    writeLines(c("# Residual covariances added during CFA phase:", cfa_extra),
               file.path(tmp, "modification_history.txt"))

  tryCatch({
    grDevices::png(file.path(tmp, "cfa_path_diagram.png"), width = 1600, height = 1100, res = 130)
    draw_sem_diagram(cfa_fit)
    grDevices::dev.off()
  }, error = function(e) try(grDevices::dev.off(), silent = TRUE))

  tmp
}

# ── APA formatting helper ─────────────────────────────────────────────────────

apa_p <- function(p) {
  if (is.na(p)) return("—")
  if (p < .001) return("< .001")
  sprintf(".%s", sub("^0\\.", "", sprintf("%.3f", p)))
}

apa_format_table <- function(df) {
  if (!is.data.frame(df)) return(df)
  for (nm in names(df)) {
    col <- df[[nm]]
    if (is.numeric(col) && !is.integer(col)) {
      if (grepl("^p$|^pvalue$|^p\\.value$|p_val|^p\\b", nm, ignore.case = TRUE)) {
        df[[nm]] <- vapply(col, apa_p, character(1))
      } else {
        df[[nm]] <- round(col, 3)
      }
    }
  }
  df
}

# ── Full SEM export ───────────────────────────────────────────────────────────

generate_output_dir <- function(sem_result, cfa_extra, modsem_result = NULL,
                                 med_result = NULL, multipath_result = NULL,
                                 slopes_result = NULL, jn_result = NULL,
                                 invariance_result = NULL) {
  tmp <- file.path(tempdir(), paste0("sempathy_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  dir.create(tmp, showWarnings = FALSE)

  # ── SEM fit indices ──────────────────────────────────────────────────────────
  fi <- get_fit_indices(sem_result$fit)
  fit_df <- data.frame(
    CFI = round(fi$cfi, 3), TLI = round(fi$tli, 3),
    RMSEA = round(fi$rmsea, 3), RMSEA_lower = round(fi$rmsea_lower, 3),
    RMSEA_upper = round(fi$rmsea_upper, 3), SRMR = round(fi$srmr, 3),
    SRMR_type = fi$srmr_label, ChiSq = round(fi$chisq, 3),
    df = fi$df, p = sapply(fi$pvalue, apa_p),
    Estimator = sem_result$estimator, Missing = sem_result$missing_method,
    Status = evaluate_fit(fi), stringsAsFactors = FALSE
  )
  write.csv(fit_df, file.path(tmp, "01_sem_fit_indices.csv"), row.names = FALSE)

  # ── Parameter estimates (APA) ────────────────────────────────────────────────
  safe_write <- function(expr_fn, path) {
    tryCatch(expr_fn(), error = function(e)
      writeLines(paste("[Export error]", e$message), path))
  }

  safe_write(function() {
    params <- tryCatch(lavaan::parameterEstimates(sem_result$fit, standardized = TRUE),
                       error = function(e) lavaan::parameterEstimates(sem_result$fit))
    write.csv(apa_format_table(params), file.path(tmp, "02_sem_parameter_estimates.csv"),
              row.names = FALSE)
  }, file.path(tmp, "02_sem_parameter_estimates.csv"))

  writeLines(sem_result$model_string %||% "", file.path(tmp, "03_lavaan_syntax.txt"))

  safe_write(function() {
    writeLines(
      capture.output(
        suppressWarnings(
          lavaan::summary(sem_result$fit, fit.measures = TRUE, standardized = TRUE)
        )
      ),
      file.path(tmp, "04_lavaan_summary.txt")
    )
  }, file.path(tmp, "04_lavaan_summary.txt"))

  if (length(cfa_extra) > 0)
    writeLines(c("# Residual covariances added during CFA:", cfa_extra),
               file.path(tmp, "05_modification_history.txt"))

  # ── Path diagram ─────────────────────────────────────────────────────────────
  tryCatch({
    grDevices::png(file.path(tmp, "06_path_diagram.png"), width = 1600, height = 1100, res = 130)
    draw_sem_diagram(sem_result$fit)
    grDevices::dev.off()
  }, error = function(e) try(grDevices::dev.off(), silent = TRUE))

  # ── Single-path moderation ───────────────────────────────────────────────────
  if (!is.null(modsem_result) && is.null(modsem_result[["error"]])) {
    writeLines(summarise_modsem(modsem_result$fit, modsem_result$method),
               file.path(tmp, "07_moderation_results.txt"))
    writeLines(modsem_result$model_string, file.path(tmp, "08_modsem_syntax.txt"))
  }

  # ── Simple slopes plot ───────────────────────────────────────────────────────
  if (!is.null(slopes_result) && is.null(slopes_result$error)) {
    tryCatch({
      grDevices::png(file.path(tmp, "10b_simple_slopes_plot.png"),
                     width = 1400, height = 900, res = 130)
      print(plot_simple_slopes(slopes_result,
                               slopes_result$x_var, slopes_result$z_var, slopes_result$y_var,
                               show_mean = FALSE, show_ci = FALSE))
      grDevices::dev.off()
    }, error = function(e) try(grDevices::dev.off(), silent = TRUE))
  }

  # ── Johnson-Neyman plot ──────────────────────────────────────────────────────
  if (!is.null(jn_result) && is.null(jn_result$error) && !is.null(slopes_result)) {
    tryCatch({
      grDevices::png(file.path(tmp, "11b_johnson_neyman_plot.png"),
                     width = 1400, height = 900, res = 130)
      print(plot_johnson_neyman(jn_result,
                                slopes_result$z_var, slopes_result$x_var, slopes_result$y_var,
                                z_obs = NULL))
      grDevices::dev.off()
    }, error = function(e) try(grDevices::dev.off(), silent = TRUE))
  }

  # ── Multi-path moderation ────────────────────────────────────────────────────
  if (!is.null(multipath_result) && is.data.frame(multipath_result)) {
    safe_write(function()
      write.csv(multipath_result, file.path(tmp, "09_multipath_moderation.csv"), row.names = FALSE),
      file.path(tmp, "09_multipath_moderation.csv"))
  }

  # ── Simple slopes ────────────────────────────────────────────────────────────
  if (!is.null(slopes_result) && is.null(slopes_result$error)) {
    safe_write(function() {
      s <- slopes_result
      sl_df <- data.frame(
        Level = c("Low (−1 SD)", "Mean (0 SD)", "High (+1 SD)"),
        Slope = round(c(s$slope_low, s$slope_mean, s$slope_high), 3),
        SE    = round(c(s$se_low,    s$se_mean,    s$se_high),    3),
        t     = round(c(s$t_low,     s$t_mean,     s$t_high),     3),
        p     = vapply(c(s$p_low, s$p_mean, s$p_high), apa_p, character(1)),
        Sig   = vapply(c(s$p_low, s$p_mean, s$p_high), sig_stars, character(1)),
        stringsAsFactors = FALSE
      )
      write.csv(sl_df, file.path(tmp, "10_simple_slopes.csv"), row.names = FALSE)
    }, file.path(tmp, "10_simple_slopes.csv"))
  }

  # ── Johnson-Neyman ───────────────────────────────────────────────────────────
  if (!is.null(jn_result) && is.null(jn_result$error)) {
    safe_write(function() {
      pts <- jn_result$jn_points %||% numeric(0)
      jn_txt <- if (length(pts) == 0)
        "No transition points found. Slope is significant across all moderator values."
      else
        sprintf("JN transition point(s): W = %s (alpha = %.2f)\nSlope is significant at moderator values outside this boundary.",
                paste(round(pts, 3), collapse = " and "),
                jn_result$alpha %||% 0.05)
      writeLines(jn_txt, file.path(tmp, "11_johnson_neyman.txt"))
    }, file.path(tmp, "11_johnson_neyman.txt"))
  }

  # ── Mediation indirect effects ───────────────────────────────────────────────
  if (!is.null(med_result) && !is.null(med_result$table)) {
    safe_write(function() {
      write.csv(apa_format_table(med_result$table),
                file.path(tmp, "12_mediation_indirect_effects.csv"), row.names = FALSE)
    }, file.path(tmp, "12_mediation_indirect_effects.csv"))
    if (!is.null(med_result$model_string) && nzchar(med_result$model_string))
      writeLines(med_result$model_string, file.path(tmp, "13_mediation_syntax.txt"))
  }

  # ── Invariance testing ───────────────────────────────────────────────────────
  if (!is.null(invariance_result)) {
    if (!is.null(invariance_result$fit_table))
      safe_write(function()
        write.csv(invariance_result$fit_table,
                  file.path(tmp, "14_invariance_fit_table.csv"), row.names = FALSE),
        file.path(tmp, "14_invariance_fit_table.csv"))
    if (!is.null(invariance_result$diff_table))
      safe_write(function()
        write.csv(invariance_result$diff_table,
                  file.path(tmp, "15_invariance_difference_tests.csv"), row.names = FALSE),
        file.path(tmp, "15_invariance_difference_tests.csv"))
    if (!is.null(invariance_result$conclusion))
      writeLines(invariance_result$conclusion,
                 file.path(tmp, "16_invariance_interpretation.txt"))
    sc <- invariance_result$structural_comparison
    if (!is.null(sc) && is.null(sc$error)) {
      if (!is.null(sc$lrt))
        safe_write(function() {
          lrt_df <- as.data.frame(sc$lrt)
          names(lrt_df) <- make.names(names(lrt_df))
          write.csv(lrt_df, file.path(tmp, "17_structural_group_comparison_lrt.csv"),
                    row.names = TRUE)
        }, file.path(tmp, "17_structural_group_comparison_lrt.csv"))
      if (!is.null(sc$params))
        safe_write(function()
          write.csv(apa_format_table(sc$params),
                    file.path(tmp, "18_structural_group_params.csv"), row.names = FALSE),
          file.path(tmp, "18_structural_group_params.csv"))
    }
  }

  # ── README ───────────────────────────────────────────────────────────────────
  readme <- c(
    "SEMpathy — Results Export",
    paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    "",
    "Files in this archive:",
    "  01_sem_fit_indices.csv         — Global model fit (CFI, TLI, RMSEA, SRMR, chi-square)",
    "  02_sem_parameter_estimates.csv — All path coefficients (standardised and unstandardised)",
    "  03_lavaan_syntax.txt           — lavaan model syntax",
    "  04_lavaan_summary.txt          — Full lavaan output",
    "  05_modification_history.txt    — Residual covariances freed during CFA (if any)",
    "  06_path_diagram.png            — Standardised path diagram",
    "  07_moderation_results.txt      — Single-path moderation (modsem) output",
    "  08_modsem_syntax.txt           — modsem model syntax",
    "  09_multipath_moderation.csv    — Multi-path moderation test results",
    "  10_simple_slopes.csv           — Simple slopes at low/mean/high moderator",
    "  10b_simple_slopes_plot.png     — Simple slopes plot",
    "  11_johnson_neyman.txt          — Johnson-Neyman region of significance",
    "  11b_johnson_neyman_plot.png    — Johnson-Neyman region of significance plot",
    "  12_mediation_indirect_effects.csv — Indirect and total effects",
    "  13_mediation_syntax.txt        — Mediation model syntax",
    "  14_invariance_fit_table.csv    — Fit indices for each invariance model",
    "  15_invariance_difference_tests.csv — Delta-chi-square, ΔCFI, ΔRMSEA between models",
    "  16_invariance_interpretation.txt   — Interpretation of invariance level supported",
    "  17_structural_group_comparison_lrt.csv — LRT for group differences in structural paths",
    "  18_structural_group_params.csv         — Group-specific structural path coefficients",
    "",
    "Note: Files are only present if the corresponding analysis was run in this session.",
    "p-values are reported in APA format (< .001 or .xxx without leading zero).",
    "All continuous coefficients are rounded to 3 decimal places."
  )
  writeLines(readme, file.path(tmp, "README.txt"))

  tmp
}

# ── Measurement invariance ────────────────────────────────────────────────────

run_invariance_tests <- function(model, df, group_var, ordinal_cols, estimator,
                                  missing_method, type = "cfa") {
  fitter <- if (type == "sem") lavaan::sem else lavaan::cfa
  ord    <- if (length(ordinal_cols) > 0) ordinal_cols else NULL

  safe_fit <- function(...) tryCatch(fitter(...), error = function(e) list(error = e$message))

  base_args <- list(model = model, data = df, group = group_var,
                    estimator = estimator, ordered = ord, missing = missing_method)

  fit_config <- do.call(safe_fit, base_args)
  fit_metric <- do.call(safe_fit, c(base_args, list(group.equal = "loadings")))
  fit_scalar <- do.call(safe_fit, c(base_args, list(group.equal = c("loadings", "intercepts"))))
  fit_strict  <- do.call(safe_fit, c(base_args,
                                      list(group.equal = c("loadings", "intercepts", "residuals"))))

  list(config = fit_config, metric = fit_metric, scalar = fit_scalar, strict = fit_strict,
       group_var = group_var, model = model, type = type)
}

summarise_invariance <- function(inv_fits) {
  fits_named <- list(Configural = inv_fits$config, Metric = inv_fits$metric,
                     Scalar = inv_fits$scalar, Strict = inv_fits$strict)

  # Collect which steps failed and their error messages
  step_errors <- list()

  fit_rows <- lapply(names(fits_named), function(nm) {
    f <- fits_named[[nm]]
    if (!inherits(f, "lavaan")) {
      err_msg <- if (is.list(f) && !is.null(f$error)) f$error else "Unknown error"
      step_errors[[nm]] <<- err_msg
      return(data.frame(Model = nm, CFI = NA_real_, TLI = NA_real_, RMSEA = NA_real_,
                        SRMR = NA_real_, ChiSq = NA_real_, df = NA_real_, p = "—",
                        Status = "FAILED", Error = substr(err_msg, 1, 80),
                        stringsAsFactors = FALSE))
    }
    fi <- get_fit_indices(f)
    data.frame(
      Model  = nm, CFI = round(fi$cfi, 3), TLI = round(fi$tli, 3),
      RMSEA  = round(fi$rmsea, 3), SRMR = round(fi$srmr, 3),
      ChiSq  = round(fi$chisq, 3), df   = as.integer(fi$df),
      p      = apa_p(fi$pvalue), Status = evaluate_fit(fi), Error = "",
      stringsAsFactors = FALSE
    )
  })
  fit_table <- do.call(rbind, fit_rows)

  pairs <- list(c("Configural","Metric"), c("Metric","Scalar"), c("Scalar","Strict"))
  diff_rows <- lapply(pairs, function(pr) {
    f1 <- fits_named[[pr[1]]]; f2 <- fits_named[[pr[2]]]
    label <- paste(pr[1], "→", pr[2])

    if (!inherits(f1, "lavaan") || !inherits(f2, "lavaan")) {
      reason <- if (!inherits(f1, "lavaan")) paste(pr[1], "model failed")
                else paste(pr[2], "model failed")
      return(data.frame(
        Comparison = label,
        "Δχ²" = NA_real_, "Δdf" = NA_integer_,
        "p(Δχ²)" = reason, "χ² verdict" = "—",
        "ΔCFI" = NA_real_,   "CFI verdict" = "—",
        "ΔRMSEA" = NA_real_, "RMSEA verdict" = "—",
        "Overall" = "Cannot compute", check.names = FALSE,
        stringsAsFactors = FALSE
      ))
    }

    lrt    <- tryCatch(lavaan::lavTestLRT(f1, f2), error = function(e) NULL)
    fi1    <- get_fit_indices(f1); fi2 <- get_fit_indices(f2)
    dcfi   <- round(fi2$cfi   - fi1$cfi,   3)
    drmsea <- round(fi2$rmsea - fi1$rmsea, 3)

    if (!is.null(lrt) && nrow(lrt) >= 2) {
      dchisq <- round(lrt[["Chisq diff"]][2], 3)
      ddf    <- as.integer(lrt[["Df diff"]][2])
      p_val  <- lrt[["Pr(>Chisq)"]][2]
    } else { dchisq <- NA_real_; ddf <- NA_integer_; p_val <- NA_real_ }

    chi_verdict  <- if (is.na(p_val))  "—"
                    else if (p_val < .05) sprintf("FAIL p=%s (N-sensitive)", apa_p(p_val))
                    else sprintf("PASS p=%s", apa_p(p_val))
    # ΔCFI: reject if |ΔCFI| > .01 (Cheung & Rensvold 2002)
    cfi_verdict  <- if (is.na(dcfi))   "—"
                    else if (abs(dcfi) > .01) sprintf("FAIL ΔCFI=%.3f (>|.01|)", dcfi)
                    else sprintf("PASS ΔCFI=%.3f (≤|.01|)", dcfi)
    # ΔRMSEA: reject if ΔRMSEA > .015 (Chen 2007)
    rmsea_verdict <- if (is.na(drmsea)) "—"
                     else if (drmsea > .015) sprintf("FAIL ΔRMSEA=%.3f (>.015)", drmsea)
                     else sprintf("PASS ΔRMSEA=%.3f (≤.015)", drmsea)

    cfi_fail   <- !is.na(dcfi)   && abs(dcfi)  > .01
    rmsea_fail <- !is.na(drmsea) && drmsea      > .015
    overall    <- if (cfi_fail || rmsea_fail) "Constraints NOT supported" else "Constraints supported"

    data.frame(
      Comparison = label,
      "Δχ²" = dchisq, "Δdf" = ddf,
      "p(Δχ²)" = apa_p(p_val), "χ² verdict" = chi_verdict,
      "ΔCFI" = dcfi,     "CFI verdict" = cfi_verdict,
      "ΔRMSEA" = drmsea, "RMSEA verdict" = rmsea_verdict,
      "Overall" = overall, check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  diff_table <- do.call(rbind, diff_rows)

  list(fit_table = fit_table, diff_table = diff_table, fits = fits_named,
       step_errors = step_errors)
}

interpret_invariance <- function(diff_table) {
  levels      <- c("Configural", "Metric", "Scalar", "Strict")
  comparisons_new <- c("Configural → Metric", "Metric → Scalar", "Scalar → Strict")
  comparisons_old <- c("Configural vs Metric", "Metric vs Scalar", "Scalar vs Strict")
  supported        <- "Configural"
  prior_rejected   <- FALSE
  prior_rejected_at <- NULL

  level_decisions <- list()
  level_decisions[["Configural"]] <- list(level = "Configural", status = "supported",
                                           reason = "Baseline model — always supported")

  for (i in seq_along(comparisons_new)) {
    next_level <- levels[i + 1]
    row <- diff_table[diff_table$Comparison %in% c(comparisons_new[i], comparisons_old[i]), ]
    if (nrow(row) == 0) {
      level_decisions[[next_level]] <- list(level = next_level, status = "untestable",
                                             reason = "Comparison not found in results")
      next
    }
    row <- row[1, ]

    overall_col <- if ("Overall" %in% names(row)) row[["Overall"]] else ""
    if (grepl("Cannot compute", overall_col %||% "")) {
      level_decisions[[next_level]] <- list(level = next_level, status = "untestable",
                                             reason = paste(next_level, "model failed to converge"))
      prior_rejected   <- TRUE
      prior_rejected_at <- prior_rejected_at %||% levels[i]
      next
    }

    dcfi_col   <- if ("ΔCFI"   %in% names(row)) row[["ΔCFI"]]   else row[["DCFI"]]
    drmsea_col <- if ("ΔRMSEA" %in% names(row)) row[["ΔRMSEA"]] else row[["DRMSEA"]]
    dcfi   <- suppressWarnings(as.numeric(dcfi_col))
    drmsea <- suppressWarnings(as.numeric(drmsea_col))

    # Primary criterion: |ΔCFI| > .01 (Cheung & Rensvold, 2002)
    # Secondary criterion: ΔRMSEA > .015 (Chen, 2007)
    # Verdict is NOT based on Δχ² p-value — shown informational only
    cfi_fail   <- !is.na(dcfi)   && abs(dcfi)  > .01
    rmsea_fail <- !is.na(drmsea) && drmsea      > .015

    reason_parts <- character(0)
    if (!is.na(dcfi))
      reason_parts <- c(reason_parts,
        if (cfi_fail) sprintf("ΔCFI = %.3f (|.01| threshold) → REJECT", dcfi)
        else          sprintf("ΔCFI = %.3f (|.01| threshold) → PASS",   dcfi))
    if (!is.na(drmsea))
      reason_parts <- c(reason_parts,
        if (rmsea_fail) sprintf("ΔRMSEA = %.3f (.015 threshold) → REJECT", drmsea)
        else            sprintf("ΔRMSEA = %.3f (.015 threshold) → PASS",   drmsea))

    p_col <- if ("p(Δχ²)" %in% names(row)) row[["p(Δχ²)"]] else row[["p_dChiSq"]]
    p_num <- suppressWarnings(as.numeric(gsub("[<>]\\s*", "", p_col %||% "")))
    chi_note <- if (!is.na(p_num))
      sprintf("[Δχ²: p = %s — informational only, N-sensitive, not used for verdict]", apa_p(p_num))
    else "[Δχ²: not available]"
    reason_parts <- c(reason_parts, chi_note)

    full_reason <- paste(reason_parts, collapse = "; ")

    if (cfi_fail || rmsea_fail) {
      level_decisions[[next_level]] <- list(level = next_level, status = "rejected",
                                             reason = full_reason)
      prior_rejected    <- TRUE
      prior_rejected_at <- prior_rejected_at %||% next_level
    } else if (prior_rejected) {
      # Test was conducted, criteria passed, but a prior level was rejected —
      # cannot claim this level of invariance in a sequential framework
      caution_reason <- paste0(full_reason,
        sprintf(" [⚠ CAUTION: %s was rejected — this result is shown for completeness but ",
                prior_rejected_at),
        "do not claim this level of invariance in a strict sequential interpretation]")
      level_decisions[[next_level]] <- list(level = next_level, status = "supported_caution",
                                             reason = caution_reason)
    } else {
      level_decisions[[next_level]] <- list(level = next_level, status = "supported",
                                             reason = full_reason)
      supported <- next_level
    }
  }

  for (lv in levels) {
    if (is.null(level_decisions[[lv]])) {
      level_decisions[[lv]] <- list(level = lv, status = "supported", reason = "All criteria passed")
      supported <- lv
    }
  }

  descs <- list(
    Configural = "Configural invariance only: the same factor structure holds across groups, but loadings and intercepts may differ. Avoid comparing latent means or correlations across groups.",
    Metric     = "Metric (weak) invariance: factor loadings are equal across groups. Latent correlations and regression coefficients can be meaningfully compared, but not latent means.",
    Scalar     = "Scalar (strong) invariance: loadings and intercepts are equal. Full comparison of latent means and structural paths is justified.",
    Strict     = "Strict invariance: loadings, intercepts, and residual variances are all equal. Strongest evidence for measurement equivalence across groups."
  )

  criteria_note <- paste0(
    "\n\nDecision criteria: |ΔCFI| > .01 or ΔRMSEA > .015 indicates the more constrained model ",
    "fits significantly worse (Cheung & Rensvold, 2002; Chen, 2007). ",
    "Δχ² is shown for completeness but is N-sensitive and used only informally.")
  partial_note <- if (supported %in% c("Configural","Metric"))
    "\n\nPartial invariance note: if only a subset of loadings or intercepts are non-invariant, partial invariance testing may allow meaningful comparisons on the invariant portions."
  else ""

  main_text <- paste0("Highest supported level: ", supported, ".\n\n",
                       descs[[supported]], criteria_note, partial_note)

  list(
    text            = main_text,
    supported       = supported,
    level_decisions = level_decisions,
    descs           = descs
  )
}

run_structural_comparison <- function(sem_model, df, group_var, ordinal_cols,
                                       estimator, missing_method) {
  ord <- if (length(ordinal_cols) > 0) ordinal_cols else NULL
  fit_free <- tryCatch(
    lavaan::sem(sem_model, data = df, group = group_var, estimator = estimator,
                ordered = ord, missing = missing_method, group.equal = "loadings"),
    error = function(e) list(error = e$message)
  )
  if (!inherits(fit_free, "lavaan")) return(list(error = fit_free$error))

  fit_constrained <- tryCatch(
    lavaan::sem(sem_model, data = df, group = group_var, estimator = estimator,
                ordered = ord, missing = missing_method,
                group.equal = c("loadings", "regressions")),
    error = function(e) list(error = e$message)
  )
  if (!inherits(fit_constrained, "lavaan")) return(list(error = fit_constrained$error))

  lrt    <- tryCatch(lavaan::lavTestLRT(fit_free, fit_constrained), error = function(e) NULL)
  params <- tryCatch(lavaan::parameterEstimates(fit_free, standardized = TRUE),
                     error = function(e) NULL)

  list(fit_free = fit_free, fit_constrained = fit_constrained,
       lrt = lrt, params = params, group_var = group_var)
}

# ── R script generator ──────────────────────────────────────────────────────

generate_r_script <- function(rv_state) {
  lines <- character(0)
  L <- function(...) { lines <<- c(lines, paste0(...)) }

  L("# ============================================================")
  L("# SEMpathy – Reproducible Analysis Script")
  L("# Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  L("# ============================================================")
  L("")
  L("library(lavaan)")
  L("library(semPlot)")
  L("library(psych)")
  L("library(semTools)")
  if (!is.null(rv_state$modsem_result)) L("library(modsem)")
  L("library(dplyr)")
  L("")

  # ── Data ──────────────────────────────────────────────────────────────────
  L("# ── 1. Data ──────────────────────────────────────────────────────────")
  L("# Replace the path below with the path to your data file.")
  L("# df <- read.csv('your_data.csv')")
  L("# df <- readxl::read_excel('your_data.xlsx')")
  L("")

  # ── Scale definitions ──────────────────────────────────────────────────────
  lv <- rv_state$latent_vars
  if (length(lv) > 0) {
    L("# ── 2. Scale / latent variable definitions ───────────────────────────")
    for (nm in names(lv)) {
      items_str <- paste(shQuote(lv[[nm]]), collapse = ", ")
      L("lv_", make.names(nm), " <- c(", items_str, ")")
    }
    L("")

    # ── Reliability ──────────────────────────────────────────────────────────
    L("# ── 3. Reliability (pre-CFA) ─────────────────────────────────────────")
    for (nm in names(lv)) {
      vn <- make.names(nm)
      L("psych::alpha(df[, lv_", vn, "])   # Cronbach's alpha for ", nm)
      L("psych::omega(df[, lv_", vn, "])   # McDonald's omega for ", nm)
    }
    L("")

    # ── CFA model ──────────────────────────────────────────────────────────
    L("# ── 4. CFA ───────────────────────────────────────────────────────────")
    cfa_lines <- vapply(names(lv), function(nm) {
      paste0("  ", nm, " =~ ", paste(lv[[nm]], collapse = " + "))
    }, character(1))
    L("cfa_model <- '")
    for (cl in cfa_lines) L(cl)
    L("'")
    L("")
    ordinal_cols <- rv_state$ordinal_cols %||% character(0)
    if (length(ordinal_cols) > 0) {
      ord_str <- paste(shQuote(ordinal_cols), collapse = ", ")
      L("cfa_fit <- lavaan::cfa(cfa_model, data = df,")
      L("                       ordered = c(", ord_str, "),")
      L("                       estimator = 'WLSMV', missing = 'pairwise')")
    } else {
      L("cfa_fit <- lavaan::cfa(cfa_model, data = df,")
      L("                       estimator = 'ML', missing = 'pairwise')")
    }
    L("")
    L("summary(cfa_fit, fit.measures = TRUE, standardized = TRUE)")
    L("lavaan::fitMeasures(cfa_fit, c('cfi','rmsea','srmr','tli'))")
    L("lavaan::modindices(cfa_fit, sort. = TRUE, maximum.number = 20)")
    L("")
    L("# Reliability (model-implied)")
    L("semTools::reliability(cfa_fit)")
    L("")
  }

  # ── SEM model ──────────────────────────────────────────────────────────────
  sem_syntax <- rv_state$sem_syntax
  if (!is.null(sem_syntax) && nchar(trimws(sem_syntax)) > 0) {
    L("# ── 5. SEM ───────────────────────────────────────────────────────────")
    L("sem_model <- '")
    for (sl in strsplit(sem_syntax, "\n")[[1]]) L("  ", sl)
    L("'")
    L("")
    if (length(ordinal_cols) > 0) {
      ord_str <- paste(shQuote(ordinal_cols), collapse = ", ")
      L("sem_fit <- lavaan::sem(sem_model, data = df,")
      L("                       ordered = c(", ord_str, "),")
      L("                       estimator = 'WLSMV', missing = 'pairwise')")
    } else {
      L("sem_fit <- lavaan::sem(sem_model, data = df,")
      L("                       estimator = 'ML', missing = 'pairwise')")
    }
    L("")
    L("summary(sem_fit, fit.measures = TRUE, standardized = TRUE)")
    L("lavaan::fitMeasures(sem_fit, c('cfi','rmsea','srmr','tli'))")
    L("")
    L("semPlot::semPaths(sem_fit, what = 'std', layout = 'tree',")
    L("                  edge.label.cex = 0.8, residuals = FALSE)")
    L("")
  }

  # ── Mediation ──────────────────────────────────────────────────────────────
  med <- rv_state$mediation_result
  if (!is.null(med) && !is.null(med$model_syntax)) {
    L("# ── 6. Mediation ────────────────────────────────────────────────────")
    L("med_model <- '")
    for (ml in strsplit(med$model_syntax, "\n")[[1]]) L("  ", ml)
    L("'")
    L("med_fit <- lavaan::sem(med_model, data = df,")
    L("                       se = 'bootstrap', bootstrap = 1000,")
    L("                       estimator = 'ML', missing = 'pairwise')")
    L("lavaan::parameterEstimates(med_fit, boot.ci.type = 'bca.simple',")
    L("                           standardized = TRUE)")
    L("")
  }

  # ── Moderation ─────────────────────────────────────────────────────────────
  mod <- rv_state$modsem_result
  if (!is.null(mod)) {
    method <- rv_state$modsem_method %||% "qml"
    L("# ── 7. Moderation (modsem) ──────────────────────────────────────────")
    if (!is.null(mod$model_syntax)) {
      L("mod_model <- '")
      for (ml in strsplit(mod$model_syntax, "\n")[[1]]) L("  ", ml)
      L("'")
    }
    L("mod_fit <- modsem::modsem(mod_model, data = df, method = '", method, "')")
    L("summary(mod_fit)")
    L("")
  }

  # ── Measurement invariance ─────────────────────────────────────────────────
  inv <- rv_state$invariance_result
  if (!is.null(inv) && !is.null(inv$group_var) && length(lv) > 0) {
    L("# ── 8. Measurement invariance ───────────────────────────────────────")
    L("inv_configural <- lavaan::cfa(cfa_model, data = df,")
    L("                              group = '", inv$group_var, "',")
    L("                              estimator = 'ML', missing = 'pairwise')")
    L("inv_metric <- lavaan::cfa(cfa_model, data = df,")
    L("                          group = '", inv$group_var, "',")
    L("                          group.equal = 'loadings',")
    L("                          estimator = 'ML', missing = 'pairwise')")
    L("inv_scalar <- lavaan::cfa(cfa_model, data = df,")
    L("                          group = '", inv$group_var, "',")
    L("                          group.equal = c('loadings','intercepts'),")
    L("                          estimator = 'ML', missing = 'pairwise')")
    L("lavaan::lavTestLRT(inv_configural, inv_metric, inv_scalar)")
    L("")
  }

  L("# ── End of script ────────────────────────────────────────────────────")
  paste(lines, collapse = "\n")
}
