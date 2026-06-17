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