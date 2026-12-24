# ── Data loading ──────────────────────────────────────────────────────────────

read_data_file <- function(path) {
  ext <- tolower(tools::file_ext(path))
  df  <- if (ext == "csv") read_delimited_file(path)
         # guess_max: with the default (1000 rows) a column that is blank that far down is
         # typed as logical, and its later numbers silently become TRUE.
         else if (ext %in% c("xlsx", "xls")) readxl::read_excel(path, .name_repair = "minimal",
                                                                guess_max = 1048576)
         else stop("Unsupported file type. Use CSV or Excel.")
  as.data.frame(df)
}

# What separator, decimal mark and encoding a .csv file uses. "CSV" from Excel in many
# locales is semicolon-separated with decimal commas and Windows-1252 text; read as a
# plain CSV that loads as a single column (or fails on the first accented letter).
detect_csv_format <- function(path, n = 200L) {
  lines <- readLines(path, n = n, warn = FALSE, encoding = "bytes")
  encoding <- if (all(validUTF8(lines))) "UTF-8" else "windows-1252"
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) return(list(delim = ",", decimal = ".", encoding = encoding))
  unquoted <- function(x) gsub('"[^"]*"', "", x, useBytes = TRUE)
  # A quoted question text can run over several lines: the header ends where quotes pair up.
  quotes <- cumsum(lengths(regmatches(lines, gregexpr('"', lines, fixed = TRUE, useBytes = TRUE))))
  end <- which(quotes %% 2 == 0)[1]
  if (is.na(end)) end <- 1L
  header <- unquoted(paste(lines[seq_len(end)], collapse = " "))
  candidates <- c(",", ";", "\t")
  counts <- vapply(candidates, function(sep)
    lengths(regmatches(header, gregexpr(sep, header, fixed = TRUE, useBytes = TRUE))), integer(1))
  delim <- candidates[which.max(counts)]  # a tie, or no separator at all, means comma
  decimal <- "."
  if (delim != ",") {
    fields <- unlist(strsplit(gsub('"', "", lines[-seq_len(end)], useBytes = TRUE), delim,
                              fixed = TRUE, useBytes = TRUE))
    n_comma <- sum(grepl("^\\s*-?[0-9]*,[0-9]+\\s*$", fields, useBytes = TRUE))
    n_point <- sum(grepl("^\\s*-?[0-9]*\\.[0-9]+\\s*$", fields, useBytes = TRUE))
    if (n_comma > n_point) decimal <- ","
  }
  list(delim = delim, decimal = decimal, encoding = encoding)
}

read_delimited_file <- function(path) {
  fmt <- detect_csv_format(path)
  read <- function(encoding) readr::read_delim(path, delim = fmt$delim, trim_ws = TRUE,
    locale = readr::locale(decimal_mark = fmt$decimal, encoding = encoding,
                           grouping_mark = if (fmt$decimal == ",") "." else ","),
    show_col_types = FALSE, name_repair = "minimal")
  df <- read(fmt$encoding)
  # The detector only looks at the top of the file: an accented letter further down
  # still has to be read with the right encoding.
  text <- c(names(df), unlist(Filter(is.character, as.list(df)), use.names = FALSE))
  if (fmt$encoding == "UTF-8" && !all(validUTF8(text))) df <- read("windows-1252")
  as.data.frame(df)
}

# Keep lavaan syntax identifiers short and predictable while retaining the
# source column names as editable display labels in the data dictionary.
sanitize_sem_data_names <- function(df) {
  source_names <- names(df)
  if (is.null(source_names)) source_names <- rep("", ncol(df))
  labels <- source_names
  blank <- is.na(labels) | !nzchar(trimws(labels))
  labels[blank] <- paste("Column", which(blank))

  ids <- vapply(seq_along(source_names), function(i) {
    raw <- labels[i]
    ascii <- suppressWarnings(iconv(raw, from = "", to = "ASCII//TRANSLIT", sub = "_"))
    if (is.na(ascii)) ascii <- ""
    id <- gsub("[^A-Za-z0-9_]+", "_", ascii)
    id <- gsub("_+", "_", id)
    id <- gsub("^_|_$", "", id)
    if (!nzchar(id) || nchar(id) > 56L) id <- sprintf("item_%03d", i)
    if (!grepl("^[A-Za-z_]", id)) id <- paste0("v_", id)
    if (make.names(id) != id && !startsWith(id, "_")) id <- paste0(id, "_")  # reserved word, e.g. "if"
    id
  }, character(1))

  base_ids <- ids
  for (i in seq_along(ids)) {
    suffix <- 2L
    while (ids[i] %in% ids[seq_len(i - 1L)]) {
      ids[i] <- paste0(base_ids[i], "_", suffix)
      suffix <- suffix + 1L
    }
  }
  names(df) <- ids
  list(df = df, labels = stats::setNames(labels, ids))
}

# Upgrade older saved projects that used raw survey-question headers as data names.
# Keep the values, translate references to the new short IDs, and discard fitted
# objects whose stored lavaan syntax still refers to the old names.
migrate_sem_project_state <- function(snapshot) {
  if (!is.list(snapshot) || is.null(snapshot$df))
    return(list(snapshot = snapshot, names_changed = FALSE))

  old_names <- names(snapshot$df)
  migrated <- sanitize_sem_data_names(snapshot$df)
  new_names <- names(migrated$df)
  names_changed <- !identical(old_names, new_names)
  map_items <- function(x) {
    if (is.null(x)) return(x)
    values <- as.character(x)
    hit <- match(values, old_names)
    values[!is.na(hit)] <- new_names[hit[!is.na(hit)]]
    values
  }
  rename_frame <- function(data) {
    if (!is.null(data) && length(names(data))) {
      hit <- match(names(data), old_names)
      names(data)[!is.na(hit)] <- new_names[hit[!is.na(hit)]]
    }
    data
  }
  map_list <- function(x) lapply(x, map_items)

  snapshot$df <- migrated$df
  snapshot$df_original <- rename_frame(snapshot$df_original)
  old_labels <- snapshot$variable_labels
  if (is.null(old_labels) || !length(old_labels)) {
    snapshot$variable_labels <- migrated$labels
  } else {
    labels <- unname(old_labels[old_names])
    fallback <- unname(migrated$labels)
    missing <- is.na(labels) | !nzchar(labels)
    labels[missing] <- fallback[missing]
    snapshot$variable_labels <- stats::setNames(labels, new_names)
  }
  snapshot$ordinal_cols <- map_items(snapshot$ordinal_cols)
  snapshot$reversed_items <- map_items(snapshot$reversed_items)
  if (length(snapshot$reverse_ranges)) names(snapshot$reverse_ranges) <- map_items(names(snapshot$reverse_ranges))
  snapshot$totals_added <- map_items(snapshot$totals_added)
  snapshot$latent_vars <- map_list(snapshot$latent_vars %||% list())
  snapshot$custom_lvs <- map_list(snapshot$custom_lvs %||% list())
  for (field in c("desc_result", "normality_result")) {
    result <- snapshot[[field]]
    if (is.data.frame(result) && "Variable" %in% names(result))
      result$Variable <- map_items(result$Variable)
    snapshot[[field]] <- result
  }
  for (field in c("pearson_result", "spearman_result")) {
    result <- snapshot[[field]]
    if (!is.null(result$r) && !is.null(dimnames(result$r))) {
      dimnames(result$r) <- lapply(dimnames(result$r), map_items)
      if (!is.null(result$p) && !is.null(dimnames(result$p)))
        dimnames(result$p) <- lapply(dimnames(result$p), map_items)
    }
    snapshot[[field]] <- result
  }

  if (names_changed) {
    snapshot$cfa_fit <- NULL
    snapshot$sem_fit <- NULL
    snapshot$factor_fits <- list()
    snapshot$factor_extras <- list()
    snapshot$dim_compare <- NULL
    snapshot$modsem_result <- NULL
    snapshot$model_registry <- list()
    snapshot$cfa_extra <- character(0)
    snapshot$sem_extra <- character(0)
    snapshot$sem_model_history <- list()
    snapshot$gui_paths <- character(0)
    snapshot$med_result <- NULL
    snapshot$simple_slopes <- NULL
    snapshot$jn_result <- NULL
    snapshot$multipath_result <- NULL
    snapshot$multipath_fits <- list()
    snapshot$invariance_result <- NULL
    snapshot$cfa_model <- build_model_string(snapshot$latent_vars)
    snapshot$sem_model <- ""
  }
  list(snapshot = snapshot, names_changed = names_changed)
}

variable_choice_map <- function(vars, labels = NULL) {
  vars <- as.character(vars)
  shown <- if (!is.null(labels)) unname(labels[vars]) else vars
  missing <- is.na(shown) | !nzchar(shown)
  shown[missing] <- vars[missing]
  shown <- ifelse(shown == vars, shown, paste0(shown, "  [", vars, "]"))
  stats::setNames(vars, shown)
}

display_variable_labels <- function(vars, labels = NULL) {
  vars <- as.character(vars)
  shown <- if (!is.null(labels)) unname(labels[vars]) else vars
  missing <- is.na(shown) | !nzchar(shown)
  shown[missing] <- vars[missing]
  shown
}

lavaan_safe_name <- function(x) {
  x <- suppressWarnings(iconv(as.character(x), from = "", to = "ASCII//TRANSLIT", sub = "_"))
  x[is.na(x)] <- ""
  x <- gsub("[^A-Za-z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x[!nzchar(x)] <- "factor"
  x[!grepl("^[A-Za-z_]", x)] <- paste0("factor_", x[!grepl("^[A-Za-z_]", x)])
  reserved <- make.names(x) != x & !startsWith(x, "_")
  x[reserved] <- paste0(x[reserved], "_")
  x
}

detect_ordinal_candidates <- function(df) {
  names(df)[sapply(df, function(col) {
    is.numeric(col) &&
      dplyr::n_distinct(col, na.rm = TRUE) <= ORDINAL_MAX_UNIQUE &&
      dplyr::n_distinct(col, na.rm = TRUE) >= 2
  })]
}

# Richer per-variable measurement-level taxonomy for the Data tab's dictionary
# table. Only "binary"/"ordinal" ever feed lavaan's ordered= argument (see
# rv$ordinal_cols, derived from this) — "nominal" is flagged but never forced
# into ordered treatment since unordered 3+ category variables aren't valid
# CFA/SEM indicators without recoding.
detect_measurement_levels <- function(df) {
  vapply(df, function(col) {
    if (is.numeric(col)) {
      n_unique <- dplyr::n_distinct(col, na.rm = TRUE)
      if (n_unique <= 1) "continuous"
      else if (n_unique == 2) "binary"
      else if (n_unique <= ORDINAL_MAX_UNIQUE) "ordinal"
      else "continuous"
    } else if (is.ordered(col)) {
      "ordinal"
    } else {
      "nominal"
    }
  }, character(1))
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
    tryCatch({
      items <- scale_groups[[prefix]]
      avail <- items[!is.na(items) & items %in% names(df)]
      if (length(avail) < 2) return(NULL)

      r_items   <- avail[grepl("\\d[rR]$", avail, perl = TRUE)]
      neg_items <- character(0)

      item_df <- df[, avail, drop = FALSE]
      item_df <- item_df[, vapply(item_df, is.numeric, logical(1)), drop = FALSE]
      if (ncol(item_df) >= 2) {
        cors <- tryCatch(cor(item_df, use = "pairwise.complete.obs"), error = function(e) NULL)
        if (!is.null(cors) && nrow(cors) == ncol(item_df)) {
          diag(cors) <- NA
          rm_cors   <- rowMeans(cors, na.rm = TRUE)
          neg_items <- colnames(item_df)[!is.na(rm_cors) & rm_cors < 0]
        }
      }

      flagged <- unique(c(r_items, neg_items))
      if (length(flagged) == 0) return(NULL)

      data.frame(
        Scale  = prefix,
        Item   = flagged,
        Reason = vapply(flagged, function(it) {
          paste(Filter(nchar, c(
            if (it %in% r_items)   "R-suffix in name",
            if (it %in% neg_items) "negative inter-item correlation"
          )), collapse = " + ")
        }, character(1)),
        stringsAsFactors = FALSE
      )
    }, error = function(e) NULL)
  })
  out <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(out) || nrow(out) == 0) NULL else out
}

# `low` and `high` are the ends of the response scale the user confirmed. Without them
# the observed range is used, which is wrong when nobody chose an end category.
reverse_item <- function(vals, low = min(vals, na.rm = TRUE), high = max(vals, na.rm = TRUE)) {
  low + high - vals
}

# The response scale assumed for each item that is about to be reversed: the observed
# range of all numeric items in its scale (they normally share one answer format), shown
# to the user to confirm or correct.
assumed_reverse_coding <- function(df, scale_groups, to_reverse) {
  range_of <- function(cols) {
    v <- unlist(df[, cols, drop = FALSE], use.names = FALSE)
    v <- v[is.finite(v)]
    if (length(v)) range(v) else c(NA_real_, NA_real_)
  }
  rows <- lapply(to_reverse, function(item) {
    scale <- Filter(function(items) item %in% items, scale_groups)
    peers <- if (length(scale)) intersect(scale[[1]], names(df)) else item
    peers <- peers[vapply(df[peers], is.numeric, logical(1))]
    own <- range_of(item)
    pooled <- range_of(peers)
    data.frame(item = item, low = pooled[1], high = pooled[2],
               observed_low = own[1], observed_high = own[2], stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# NULL when `low`-`high` can be the response scale of these values, else why not.
reverse_range_problem <- function(vals, low, high) {
  if (length(low) != 1L || length(high) != 1L || !is.finite(low) || !is.finite(high))
    return("enter both the lowest and the highest answer option")
  if (low >= high) return("the lowest answer option must be below the highest")
  seen <- vals[is.finite(vals)]
  if (length(seen) && (min(seen) < low || max(seen) > high))
    return(sprintf("the data run from %s to %s, outside %s to %s",
                   format(min(seen)), format(max(seen)), format(low), format(high)))
  NULL
}

describe_reverse_coding <- function(low, high) {
  if (!isTRUE(is.finite(low) && is.finite(high) && low < high)) return("")
  if (low == round(low) && high == round(high) && high - low <= 10) {
    old <- seq(low, high)
    return(paste(sprintf("%s \u2192 %s", old, low + high - old), collapse = ", "))
  }
  sprintf("new = %s - old (so %s \u2192 %s and %s \u2192 %s)",
          format(low + high), format(low), format(high), format(high), format(low))
}

# ── Prefix detection ──────────────────────────────────────────────────────────

extract_prefix <- function(x) {
  trimws(gsub("[_\\-\\.\\s]?\\d+[rR]?$", "", x, perl = TRUE))
}

# Items measured at several waves (stress1_t1 ... stress4_t3) are grouped by scale and wave
# (stress_T1, stress_T2, ...), so each wave's items form their own scale; grouping on the name alone
# would put one item's waves together instead.
get_prefix_groups <- function(df) {
  cols     <- names(df)
  wc       <- wave_columns(cols)
  prefixes <- stats::setNames(vapply(cols, extract_prefix, ""), cols)
  if (nrow(wc)) prefixes[wc$col] <- paste0(vapply(wc$item, extract_prefix, ""), "_T", wc$wave)
  groups   <- split(cols, prefixes[cols])
  list(
    scale_groups = groups[sapply(groups, length) >= 2],
    singletons   = unlist(groups[sapply(groups, length) == 1], use.names = FALSE)
  )
}

# ── Reliability ───────────────────────────────────────────────────────────────

# Spread of one-factor standardised loadings above which alpha is flagged as a lower bound.
TAU_SPREAD <- .20

# Percentile bootstrap for omega's interval (Kelley & Pornprasertmanit, 2016; Flora, 2020). About
# 10 ms a resample with psych::omega, so 1,000 cost some 10 s per scale, spread over cores.
OMEGA_BOOT <- 1000L

run_reliability <- function(df, latent_vars, method = "both") {
  if (!requireNamespace("psych", quietly = TRUE))
    return(data.frame(Error = "Package 'psych' not installed. Run: install.packages('psych')",
                      stringsAsFactors = FALSE))

  one_scale <- function(name) {
    items   <- latent_vars[[name]]
    avail   <- intersect(items, names(df))
    numeric_items <- avail[vapply(df[avail], is.numeric, logical(1))]
    item_df <- df[, numeric_items, drop = FALSE]
    complete_n <- if (ncol(item_df)) sum(stats::complete.cases(item_df)) else 0L

    row <- data.frame(
      Factor = name, N_Items = length(numeric_items), N_Complete = complete_n,
      Alpha = NA_real_, Alpha_95_CI = if (method %in% c("alpha", "both")) "Not estimated" else "Not requested",
      Omega = NA_real_, Omega_95_CI = if (method %in% c("omega", "both")) "Not estimated" else "Not requested",
      Note = "",
      stringsAsFactors = FALSE
    )

    if (ncol(item_df) < 2) {
      row$Note <- "Select at least two numeric items."
      return(row)
    }

    if (method %in% c("alpha", "both")) {
      alpha_result <- tryCatch(
        suppressMessages(suppressWarnings(psych::alpha(item_df, check.keys = FALSE, use = "pairwise",
                                                       warnings = FALSE, delete = FALSE))),
        error = function(e) e
      )
      if (inherits(alpha_result, "error")) {
        row$Note <- paste("Alpha:", conditionMessage(alpha_result))
      } else {
        ra <- suppressWarnings(as.numeric(alpha_result$total$raw_alpha[1]))
        se <- suppressWarnings(as.numeric(alpha_result$total$ase[1]))
        if (length(ra) && is.finite(ra)) row$Alpha <- ra
        if (length(ra) && is.finite(ra) && length(se) && is.finite(se)) {
          ci <- c(ra - 1.96 * se, ra + 1.96 * se)
          row$Alpha_95_CI <- sprintf("[%.3f, %.3f]", ci[1], ci[2])
        }
      }
    }

    if (method %in% c("omega", "both")) {
      if (ncol(item_df) < 3) {
        row$Note <- paste(c(row$Note, "Omega requires at least three numeric items."), collapse = " ")
      } else if (complete_n < 5L) {
        row$Note <- paste(c(row$Note, "Omega requires five or more complete rows."), collapse = " ")
      } else {
        # flip = FALSE: psych::omega otherwise reverses negatively keyed items on its own,
        # which gives a high omega next to a near-zero alpha for the same un-reversed data.
        omega_one <- function(data) {
          out <- NULL
          utils::capture.output(out <- suppressMessages(suppressWarnings(
            psych::omega(data, nfactors = 1, flip = FALSE, plot = FALSE))))
          out
        }
        item_cor <- suppressWarnings(stats::cor(item_df, use = "pairwise.complete.obs"))
        diag(item_cor) <- NA
        if (any(rowMeans(item_cor, na.rm = TRUE) < 0, na.rm = TRUE))
          row$Note <- trimws(paste(row$Note,
            "At least one item correlates negatively with the others: reverse-code it first."))
        omega_result <- tryCatch(
          omega_one(item_df[stats::complete.cases(item_df), , drop = FALSE]),
          error = function(e) e
        )
        if (inherits(omega_result, "error")) {
          row$Note <- paste(c(row$Note, paste("Omega:", conditionMessage(omega_result))), collapse = " ")
        } else {
          omega <- suppressWarnings(as.numeric(omega_result$omega.tot[1]))
          if (length(omega) && is.finite(omega)) {
            row$Omega <- omega
            # Tau-equivalence: alpha equals reliability only when the items load equally; with
            # unequal loadings it is a lower bound (McNeish, 2018: loadings .21 to .76 clearly
            # unequal, .55 to .67 roughly equal). A spread of .20 or more is flagged (our cut-off).
            lam <- tryCatch(abs(omega_result$schmid$sl[, "g"]), error = function(e) NULL)
            if (length(lam) >= 3 && all(is.finite(lam)) && diff(range(lam)) >= TAU_SPREAD)
              row$Note <- trimws(paste(row$Note, sprintf(
                "Standardised loadings range from %s to %s: the items are not equally related to the construct, so alpha understates reliability; report omega.",
                sub("^0", "", sprintf("%.2f", min(lam))), sub("^0", "", sprintf("%.2f", max(lam))))))
            # Percentile bootstrap interval; the estimate itself remains available
            # even when the sample is too small or unstable to support an interval.
            if (complete_n >= 20L) {
              complete_items <- item_df[stats::complete.cases(item_df), , drop = FALSE]
              boot_omega <- replicate(OMEGA_BOOT, {
                take <- sample.int(nrow(complete_items), nrow(complete_items), replace = TRUE)
                boot <- tryCatch(
                  omega_one(complete_items[take, , drop = FALSE])$omega.tot[1],
                  error = function(e) NA_real_
                )
                suppressWarnings(as.numeric(boot))
              })
              boot_omega <- boot_omega[is.finite(boot_omega)]
              if (length(boot_omega) >= OMEGA_BOOT / 2) {
                ci <- stats::quantile(boot_omega, c(.025, .975), names = FALSE, na.rm = TRUE)
                row$Omega_95_CI <- sprintf("[%.3f, %.3f]", ci[1], ci[2])
              } else {
                row$Omega_95_CI <- "Unstable bootstrap"
              }
            } else {
              row$Omega_95_CI <- "Needs 20+ complete rows"
            }
          }
        }
      }
    }
    if (!nzchar(row$Note) && complete_n < 5L)
      row$Note <- "Fewer than five complete rows; estimates use available pairs where possible."
    row
  }
  # Each scale's omega bootstrap is independent, so scales run on separate cores. The worker
  # function is detached from the package namespace: workers only need base R and psych.
  workers <- if (method %in% c("omega", "both")) min(length(latent_vars), boot_workers(OMEGA_BOOT * length(latent_vars), min_jobs = 2L * OMEGA_BOOT)) else 1L
  rows <- if (workers > 1L) {
    environment(one_scale) <- list2env(list(df = df, latent_vars = latent_vars, method = method, OMEGA_BOOT = OMEGA_BOOT, TAU_SPREAD = TAU_SPREAD), parent = globalenv())
    cl <- parallel::makePSOCKcluster(workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterSetRNGStream(cl, 2026)
    parallel::parLapply(cl, names(latent_vars), one_scale)
  } else lapply(names(latent_vars), one_scale)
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
#
# semTools::reliability() was deprecated in 2022 in favor of compRelSEM() (composite
# reliability: alpha / omega) and AVE() (average variance extracted, now a standalone
# function). This helper reproduces the same four-column output (alpha, omega
# hierarchical, omega total, AVE) that reliability() used to return, computed instead
# from the replacement functions:
#   - alpha        : compRelSEM(..., tau.eq = TRUE)          — classic Cronbach's alpha
#   - omega_h       : compRelSEM(..., obs.var = FALSE)        — model-implied denominator
#   - omega_t       : compRelSEM(..., obs.var = TRUE)         — observed-covariance denominator
#   - AVE           : AVE()                                   — NA for cross-loaded items, by design
#
# Bifactor models (a general factor on every item plus orthogonal specific factors, e.g. the
# Dimensionality tab's Bifactor fit) do NOT take that route for the omegas: compRelSEM()
# cannot express omega hierarchical subscale, and with semTools 0.5.8 it stops with an error
# for ordinal items. They are computed by bifactor_reliability() below instead.
#
# Anything that cannot be computed is returned as NA AND explained in attr(x, "note"), so
# that no caller has to show unexplained blank cells.

# Returns list(general, specifics, items) when cfa_fit is a bifactor model, else NULL.
bifactor_structure <- function(cfa_fit) {
  if (lavaan::lavInspect(cfa_fit, "ngroups") != 1L) return(NULL)
  pt        <- lavaan::parTable(cfa_fit)
  load_rows <- pt[pt$op == "=~", ]
  factors   <- unique(load_rows$lhs)
  # Higher-order and structural models are not bifactor models.
  if (length(factors) < 2 || any(load_rows$rhs %in% factors) || any(pt$op == "~")) return(NULL)

  item_map  <- split(load_rows$rhs, factor(load_rows$lhs, levels = factors))
  all_items <- unique(load_rows$rhs)
  general   <- factors[vapply(factors, function(f) setequal(item_map[[f]], all_items), logical(1))]
  if (length(general) != 1L) return(NULL)

  # The variance decomposition is only valid when every factor covariance is fixed to 0.
  covs <- pt[pt$op == "~~" & pt$lhs %in% factors & pt$rhs %in% factors & pt$lhs != pt$rhs, ]
  if (any(covs$free != 0) || any(!is.na(covs$est) & covs$est != 0)) return(NULL)

  list(general = general, specifics = setdiff(factors, general),
       items = item_map, all_items = all_items)
}

# Bifactor omegas from standardized loadings (Rodriguez, Reise, & Haviland, 2016,
# doi:10.1037/met0000045). Over the items of one composite (all items for the general
# factor, a subscale's own items for a specific factor):
#   common = sum over factors of (sum of loadings)^2
#   total  = common + sum of residual (co)variances   [= sum(1 - h2) with no correlated errors]
#   omega_t = common / total
#   omega_h = (sum of the row factor's own loadings)^2 / total
# so the general row holds omega_t and omega_H, and each subscale row holds omega_s and
# omega_HS. For ordinal items these describe the latent response variables, not the
# observed category scores.
bifactor_reliability <- function(cfa_fit, bf) {
  std     <- lavaan::lavInspect(cfa_fit, "std")
  lambda  <- unclass(std$lambda)
  theta   <- unclass(std$theta)
  factors <- c(bf$general, bf$specifics)

  omega_for <- function(f) {
    items <- bf$items[[f]]
    # Only factors that actually load on these items: a specific factor with a broken
    # (NaN) solution must not contaminate the other subscales.
    loading_here <- factors[vapply(factors, function(g) any(bf$items[[g]] %in% items), logical(1))]
    parts <- vapply(loading_here, function(g) sum(lambda[intersect(items, bf$items[[g]]), g])^2,
                    numeric(1))
    total <- sum(parts) + sum(theta[items, items])
    c(h = unname(parts[f]) / total, t = sum(parts) / total)
  }
  omegas <- vapply(factors, omega_for, numeric(2))

  ordered_items <- intersect(lavaan::lavInspect(cfa_fit, "ordered"), bf$all_items)
  scale_label <- if (length(ordered_items) == 0) "Standardized items"
    else if (length(ordered_items) == length(bf$all_items)) "Latent response (ordinal items)"
    else "Mixed (latent response for ordinal items)"

  alpha_error <- NULL
  alpha <- tryCatch(
    suppressWarnings(
      if (length(ordered_items) == 0)
        semTools::compRelSEM(cfa_fit, tau.eq = TRUE, simplify = TRUE)
      else
        # Alpha from the polychoric correlations, on the same scale as the omegas.
        semTools::compRelSEM(cfa_fit, tau.eq = TRUE, ord.scale = FALSE, simplify = TRUE)),
    error = function(e) { alpha_error <<- conditionMessage(e); NULL })

  round3 <- function(x) {
    x <- unname(as.numeric(x))
    x[!is.finite(x)] <- NA_real_
    round(x, 3)
  }
  rel_df <- data.frame(Factor = factors, check.names = FALSE, stringsAsFactors = FALSE)
  rel_df[["Level"]] <- c("General: ωH / ω total",
                         rep("Subscale: ωHS / ωs", length(bf$specifics)))
  rel_df[["α (Cronbach)"]] <- round3(vapply(factors, function(f)
    if (!is.null(alpha) && f %in% names(alpha)) alpha[[f]] else NA_real_, numeric(1)))
  rel_df[["ω_h (hierarchical)"]] <- round3(omegas["h", ])
  rel_df[["ω_t (total)"]]        <- round3(omegas["t", ])
  rel_df[["AVE"]]                <- NA_real_
  rel_df[["Scale"]]              <- scale_label

  note <- c(
    paste("Bifactor solution: omegas are computed from standardized loadings (Rodriguez, Reise,",
          "& Haviland, 2016). General row: ω_h = ωH, ω_t = total ω. Subscale rows, over that",
          "subscale's items only: ω_h = ωHS (the specific factor alone), ω_t = ωs (general +",
          "specific). AVE is not defined when items load on two factors."),
    if (length(ordered_items) > 0)
      paste("Ordinal items: α and ω refer to the latent response variables underlying the items,",
            "not to sum scores of the observed categories."),
    if (!isTRUE(lavaan::lavInspect(cfa_fit, "converged")))
      "WARNING: the model did not converge; do not interpret these values.",
    if (any(diag(theta) < 0, na.rm = TRUE))
      "WARNING: negative residual variance (Heywood case); interpret these values with caution.",
    if (anyNA(rel_df[["ω_h (hierarchical)"]]) || anyNA(rel_df[["ω_t (total)"]]))
      paste("Some omegas could not be computed because the standardized solution is not finite",
            "(check for negative factor variances)."),
    if (anyNA(rel_df[["α (Cronbach)"]]))
      paste0("Alpha could not be computed",
             if (!is.null(alpha_error)) paste0(": ", sub("\n.*", "", alpha_error)) else ".")
  )
  attr(rel_df, "note") <- paste(note, collapse = " ")
  rel_df
}

# Categorical omega (Green & Yang, 2009): reliability of the sum of the observed category scores of
# ordinal items, from a one-group lavaan fit (delta parameterization). The numerator holds the
# covariances of the item scores implied by the factor (latent correlation lambda_j * lambda_k), the
# denominator those implied by the sample polychoric correlations, so the model need not fit
# perfectly (Kelley & Pornprasertmanit, 2016, who recommend it for categorical items). Matches
# MBESS::ci.reliability(type = "categorical"). semTools 0.5.8 stops with an error for ord.scale = TRUE.
# Uses only lavaan, pbivnorm (a lavaan dependency) and base R: the replication script embeds it.
categorical_omega <- function(fit, factor) {
  std <- lavaan::lavInspect(fit, "std")
  lam <- std$lambda[, factor]
  items <- names(lam)[abs(lam) > 0]
  if (!all(items %in% lavaan::lavNames(fit, "ov.ord"))) return(NA_real_)
  if (any(rowSums(abs(std$lambda[items, , drop = FALSE]) > 0) > 1)) return(NA_real_)
  lam <- lam[items]
  th  <- lavaan::lavInspect(fit, "th")
  taus <- lapply(items, function(i) unname(th[startsWith(names(th), paste0(i, "|"))]))
  R <- stats::cov2cor(lavaan::lavInspect(fit, "sampstat")$cov[items, items])
  score_cov <- function(t1, t2, rho) {
    g <- expand.grid(a = t1, b = t2)
    p2 <- if (rho >= 1 - 1e-12) stats::pnorm(pmin(g$a, g$b)) else pbivnorm::pbivnorm(g$a, g$b, rho)
    sum(p2 - stats::pnorm(g$a) * stats::pnorm(g$b))
  }
  num <- 0; den <- 0
  for (j in seq_along(items)) for (k in seq_along(items)) {
    num <- num + score_cov(taus[[j]], taus[[k]], lam[j] * lam[k])
    den <- den + score_cov(taus[[j]], taus[[k]], if (j == k) 1 else R[j, k])
  }
  num / den
}

# In models without a general or higher-order factor, the two omegas share the numerator and differ
# only in the denominator: model-implied variance (coefficient omega) or observed variance
# ("hierarchical omega" in Kelley & Pornprasertmanit's terms, which does not assume the model fits
# perfectly). They are labelled by that, not as omega-h / omega-t, which name a different contrast.
OMEGA_MODEL <- "\u03c9 (model-implied variance)"
OMEGA_OBS   <- "\u03c9 (observed variance)"
OMEGA_CAT   <- "Categorical \u03c9"
relabel_simple_omegas <- function(rel_df, cfa_fit) {
  names(rel_df)[names(rel_df) == "\u03c9_h (hierarchical)"] <- OMEGA_MODEL
  names(rel_df)[names(rel_df) == "\u03c9_t (total)"]        <- OMEGA_OBS
  ord <- intersect(lavaan::lavNames(cfa_fit, "ov.ord"), lavaan::lavNames(cfa_fit, "ov.ind"))
  cat_note <- NULL
  if (length(ord) && lavaan::lavInspect(cfa_fit, "ngroups") == 1L) {
    vals <- vapply(rel_df$Factor, function(f) tryCatch(categorical_omega(cfa_fit, f), error = function(e) NA_real_), numeric(1))
    if (any(is.finite(vals))) {
      pos <- match(OMEGA_OBS, names(rel_df))
      rel_df <- cbind(rel_df[seq_len(pos)], stats::setNames(data.frame(round(vals, 3), check.names = FALSE), OMEGA_CAT),
                      rel_df[-seq_len(pos)])
      cat_note <- paste("Categorical \u03c9 is the reliability of the sum of the observed category scores (Green & Yang, 2009);",
                        "for ordinal items it is the one to report (Kelley & Pornprasertmanit, 2016).",
                        if (anyNA(vals)) "It is blank for factors with non-ordinal or cross-loading items.")
    }
  }
  note <- attr(rel_df, "note") %||% ""
  note <- gsub("\u03c9_h uses the model-implied total variance, \u03c9_t the sample correlation matrix.",
               "The two \u03c9 columns differ only in the denominator: the model-implied variance assumes the model fits perfectly, the observed variance does not and is preferred (Kelley & Pornprasertmanit, 2016).",
               note, fixed = TRUE)
  if (!grepl("differ only in the denominator", note, fixed = TRUE))
    note <- trimws(paste(note, "The two \u03c9 columns differ only in the denominator: the model-implied variance assumes the model fits perfectly, the observed variance does not and is preferred (Kelley & Pornprasertmanit, 2016)."))
  note <- gsub("\u03c9_h", "\u03c9", gsub("\u03c9_t", "\u03c9", note, fixed = TRUE), fixed = TRUE)
  attr(rel_df, "note") <- trimws(paste(note, cat_note %||% ""))
  rel_df
}

# The omega to report from a reliability table: categorical for ordinal items, else observed variance.
preferred_omega <- function(rel_df) {
  for (nm in c(OMEGA_CAT, OMEGA_OBS, "\u03c9_t (total)"))
    if (nm %in% names(rel_df) && any(is.finite(rel_df[[nm]]))) return(rel_df[[nm]])
  NULL
}

# Composite reliability from lavaan's standardized solution, for the cases semTools 0.5.8
# cannot handle: it stops with an error for ordinal or mixed items on the observed scale,
# and in higher-order models it reports each subscale's share due to the higher-order
# factor in place of the subscale's own reliability. For all-ordinal first-order models
# these values match semTools::compRelSEM(..., ord.scale = FALSE).
# Uses only lavaan and base R, because the replication script embeds this function.
reliability_from_std <- function(cfa_fit) {
  std    <- lavaan::lavInspect(cfa_fit, "std")
  lambda <- unclass(std$lambda)
  theta  <- unclass(std$theta)
  # not "cor.lv": with a single factor lavaan returns the covariance there
  phi    <- stats::cov2cor(unclass(lavaan::lavInspect(cfa_fit, "cov.lv")))
  sigma  <- lambda %*% phi[colnames(lambda), colnames(lambda)] %*% t(lambda) + theta
  obs    <- stats::cov2cor(unclass(lavaan::lavInspect(cfa_fit, "sampstat")$cov))

  pt         <- lavaan::parTable(cfa_fit)
  load_rows  <- pt[pt$op == "=~", ]
  factors    <- unique(load_rows$lhs)
  indicators <- split(load_rows$rhs, factor(load_rows$lhs, levels = factors))
  higher     <- factors[vapply(indicators, function(x) any(x %in% factors), logical(1))]

  # Total effect of every latent variable on every item (higher-order loadings included).
  beta <- if (is.null(std$beta)) matrix(0, ncol(lambda), ncol(lambda)) else unclass(std$beta)
  total_effect <- lambda %*% solve(diag(ncol(lambda)) - beta)
  colnames(total_effect) <- colnames(lambda)

  # A second-order factor with fewer than three indicators is only identified if it is
  # related to some other latent variable.
  identified <- function(h) {
    links <- pt[pt$op %in% c("~~", "~") & pt$lhs != pt$rhs &
                  ((pt$lhs == h & pt$rhs %in% factors) | (pt$rhs == h & pt$lhs %in% factors)), ]
    length(indicators[[h]]) >= 3 ||
      (length(indicators[[h]]) == 2 && any(links$free > 0 | (!is.na(links$est) & links$est != 0)))
  }
  alpha_of <- function(items) {
    k <- length(items)
    if (k < 2) return(NA_real_)
    s <- obs[items, items]
    k / (k - 1) * (1 - sum(diag(s)) / sum(s))
  }

  rows <- lapply(factors, function(f) {
    if (f %in% higher) {
      items <- rownames(total_effect)[abs(total_effect[, f]) > 0]
      total <- sum(sigma[items, items])
      share <- if (identified(f)) sum(total_effect[items, f])^2 / total else NA_real_
      common <- sum(sigma[items, items] - theta[items, items])
      return(data.frame(factor = f, alpha = alpha_of(items), omega_h = share,
                        omega_t = common / total, ave = NA_real_, from_higher = NA_real_))
    }
    items  <- indicators[[f]]
    l      <- lambda[items, f]
    common <- sum(l)^2
    simple <- all(vapply(items, function(i) sum(load_rows$rhs == i) == 1, logical(1)))
    above  <- higher[vapply(higher, function(h) f %in% indicators[[h]], logical(1))]
    data.frame(factor = f, alpha = alpha_of(items),
               omega_h = common / sum(sigma[items, items]),
               omega_t = common / sum(obs[items, items]),
               ave = if (simple) sum(l^2) / (sum(l^2) + sum(diag(theta)[items])) else NA_real_,
               from_higher = if (length(above) == 1 && identified(above))
                 sum(total_effect[items, above])^2 / sum(sigma[items, items]) else NA_real_)
  })
  values <- do.call(rbind, rows)

  round3 <- function(x) { x[!is.finite(x)] <- NA_real_; round(x, 3) }
  rel_df <- data.frame(Factor = values$factor, check.names = FALSE, stringsAsFactors = FALSE)
  rel_df[["α (Cronbach)"]]       <- round3(values$alpha)
  rel_df[["ω_h (hierarchical)"]] <- round3(values$omega_h)
  rel_df[["ω_t (total)"]]        <- round3(values$omega_t)
  rel_df[["AVE"]]                <- round3(values$ave)
  if (length(higher)) rel_df[["ω from higher-order factor"]] <- round3(values$from_higher)

  used    <- intersect(rownames(lambda), load_rows$rhs)
  ordered <- intersect(lavaan::lavInspect(cfa_fit, "ordered"), used)
  rel_df[["Scale"]] <- if (length(ordered) == 0) "Standardized items"
    else if (length(ordered) == length(used)) "Latent response (ordinal items)"
    else "Mixed (latent response for ordinal items)"

  note <- c(
    if (length(ordered) > 0)
      paste("Ordinal items: α and ω refer to the latent response variables underlying the items,",
            "not to sum scores of the observed categories."),
    "ω_h uses the model-implied total variance, ω_t the sample correlation matrix.",
    if (length(higher))
      paste0("Higher-order factor (", paste(higher, collapse = ", "), "): its row gives ω_h = the ",
             "share of total-score variance due to that factor, and ω_t = the share due to all ",
             "factors. In the other rows, ω_h and ω_t are each subscale's own reliability; the ",
             "last column is the part of it that comes from the higher-order factor."),
    if (length(higher) && !all(vapply(higher, identified, logical(1))))
      "A higher-order factor with too few indicators is not identified; its share is left blank.",
    if (anyNA(rel_df[["AVE"]][!rel_df$Factor %in% higher]))
      "AVE is not defined for factors whose items also load on another factor.",
    if (!isTRUE(lavaan::lavInspect(cfa_fit, "converged")))
      "WARNING: the model did not converge; do not interpret these values.",
    if (any(diag(theta) < 0, na.rm = TRUE))
      "WARNING: negative residual variance (Heywood case); interpret these values with caution."
  )
  attr(rel_df, "note") <- paste(note, collapse = " ")
  rel_df
}

get_model_implied_reliability <- function(cfa_fit) {
  if (!requireNamespace("semTools", quietly = TRUE))
    return(list(error = "semTools not installed. Run: install.packages('semTools')"))
  tryCatch({
    pt        <- lavaan::parTable(cfa_fit)
    load_rows <- pt[pt$op == "=~", ]
    if (nrow(load_rows) == 0) return(list(error = "No measurement (=~) paths found in this model."))

    bf <- bifactor_structure(cfa_fit)
    if (!is.null(bf)) return(bifactor_reliability(cfa_fit, bf))

    if (any(load_rows$rhs %in% load_rows$lhs) ||
        length(intersect(lavaan::lavInspect(cfa_fit, "ordered"), load_rows$rhs)) > 0) {
      if (lavaan::lavInspect(cfa_fit, "ngroups") != 1L)
        return(list(error = "Reliability is not available for multi-group models."))
      rel <- reliability_from_std(cfa_fit)
      higher <- unique(load_rows$lhs[load_rows$rhs %in% load_rows$lhs])
      return(if (length(higher)) rel else relabel_simple_omegas(rel, cfa_fit))
    }

    item_map     <- split(load_rows$rhs, load_rows$lhs)
    all_items    <- unique(unlist(item_map))
    factor_names <- names(item_map)

    general_candidates <- factor_names[vapply(factor_names, function(f)
      length(factor_names) >= 2 && setequal(item_map[[f]], all_items), logical(1))]
    true_override <- if (length(general_candidates) > 0)
      stats::setNames(as.list(general_candidates), general_candidates) else list()

    errs <- character(0)
    attempt <- function(expr) suppressWarnings(tryCatch(expr, error = function(e) {
      errs <<- c(errs, sub("\n.*", "", conditionMessage(e)))
      NULL
    }))
    alpha_vec   <- attempt(semTools::compRelSEM(cfa_fit, tau.eq = TRUE, simplify = TRUE))
    omega_t_vec <- attempt(semTools::compRelSEM(cfa_fit, obs.var = TRUE, simplify = TRUE))
    omega_h_vec <- attempt(semTools::compRelSEM(cfa_fit, obs.var = FALSE, true = true_override,
                                                simplify = TRUE))
    ave_vec     <- attempt(semTools::AVE(cfa_fit))

    # compRelSEM(..., simplify = TRUE) returns a NAMED vector when the model
    # has 2+ factors, but silently collapses to a bare UNNAMED scalar for a
    # single-factor model (standard R simplify-to-length-1 behavior) — the
    # name-based lookup below would then always miss and return NA, even
    # though the value is right there. This broke reliability display for
    # every single-factor model, including "Per-Factor CFA" (fit one factor
    # at a time), likely the single most common real-world case.
    get_val <- function(vec, f) {
      if (is.null(vec)) return(NA_real_)
      if (length(factor_names) == 1 && is.null(names(vec)) && length(vec) == 1) return(unname(vec[[1]]))
      if (f %in% names(vec)) return(unname(vec[[f]]))
      NA_real_
    }

    rel_df <- data.frame(
      Factor = factor_names,
      check.names = FALSE, stringsAsFactors = FALSE
    )
    rel_df[["α (Cronbach)"]]       <- vapply(factor_names, function(f) get_val(alpha_vec, f), numeric(1))
    rel_df[["ω_h (hierarchical)"]] <- vapply(factor_names, function(f) get_val(omega_h_vec, f), numeric(1))
    rel_df[["ω_t (total)"]]        <- vapply(factor_names, function(f) get_val(omega_t_vec, f), numeric(1))
    rel_df[["AVE"]]                <- vapply(factor_names, function(f) get_val(ave_vec, f), numeric(1))

    for (nm in setdiff(names(rel_df), "Factor"))
      rel_df[[nm]] <- round(suppressWarnings(as.numeric(rel_df[[nm]])), 3)

    blank_rel <- rel_df$Factor[is.na(rel_df[["α (Cronbach)"]]) |
                               is.na(rel_df[["ω_h (hierarchical)"]]) |
                               is.na(rel_df[["ω_t (total)"]])]
    blank_ave <- rel_df$Factor[is.na(rel_df[["AVE"]])]
    note <- c(
      if (length(blank_rel) > 0)
        paste0("α and/or ω could not be computed for: ", paste(blank_rel, collapse = ", "), ". ",
               if (length(errs) > 0)
                 paste0("semTools ", utils::packageVersion("semTools"), " stopped with: ",
                        paste(unique(errs), collapse = " | "), ".")
               else "semTools returns no composite reliability for these factors.",
               " Blank cells are not zero."),
      if (length(blank_ave) > 0)
        paste0("AVE is not available for: ", paste(blank_ave, collapse = ", "),
               " (for example higher-order factors, or items loading on more than one factor).")
    )
    if (length(note) > 0) attr(rel_df, "note") <- paste(note, collapse = " ")
    if (length(general_candidates) == 0) rel_df <- relabel_simple_omegas(rel_df, cfa_fit)
    rel_df
  }, error = function(e) list(error = e$message))
}

# ── Scale totals ──────────────────────────────────────────────────────────────

compute_scale_totals <- function(df, latent_vars, type = "mean") {
  added <- character(0)
  skipped <- character(0)
  labels <- character(0)
  notes <- character(0)
  for (nm in names(latent_vars)) {
    items <- latent_vars[[nm]]
    avail <- intersect(items, names(df))
    numeric_items <- avail[vapply(df[avail], is.numeric, logical(1))]
    if (length(numeric_items) < 2L) {
      skipped <- c(skipped, nm)
      next
    }
    item_df <- as.matrix(df[, numeric_items, drop = FALSE])
    answered <- rowSums(!is.na(item_df))
    partial <- sum(answered > 0 & answered < ncol(item_df))
    empty <- sum(answered == 0)
    add_score <- function(suffix, score) {
      requested <- lavaan_safe_name(paste0(nm, "_", suffix))
      col_name <- make.unique(c(names(df), added, requested), sep = "_")
      col_name <- tail(col_name, 1)
      score[!is.finite(score)] <- NA_real_
      df[[col_name]] <<- score
      added <<- c(added, col_name)
      labels <<- c(labels, stats::setNames(paste(nm, suffix), col_name))
      note <- if (suffix == "sum" && partial + empty > 0) {
        sprintf("%s: blank for %d of %d rows that are missing at least one of its %d items.",
                col_name, partial + empty, nrow(item_df), ncol(item_df))
      } else if (suffix == "mean" && partial + empty > 0) {
        sprintf("%s: %d of %d rows are averaged over fewer than %d items; %d rows with no answers are blank.",
                col_name, partial, nrow(item_df), ncol(item_df), empty)
      }
      notes <<- c(notes, note)
    }
    if (type %in% c("mean", "both")) {
      add_score("mean", rowMeans(item_df, na.rm = TRUE))
    }
    if (type %in% c("sum", "both")) {
      # A sum over fewer items is not on the same scale as a full sum (and an all-missing
      # row would score 0), so any missing item makes the sum missing.
      add_score("sum", rowSums(item_df))
    }
  }
  list(df = df, added = added, skipped = skipped, labels = labels, notes = notes)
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
  # Cases actually available for each pair; using nrow() here overstates significance
  # whenever there are missing values.
  n_mat <- crossprod(!is.na(mat))
  # p-values via t-distribution: t = r * sqrt(n-2) / sqrt(1 - r^2), df = n-2
  p_mat <- matrix(NA_real_, nrow = nrow(r_mat), ncol = ncol(r_mat),
                  dimnames = dimnames(r_mat))
  for (i in seq_len(nrow(r_mat))) {
    for (j in seq_len(ncol(r_mat))) {
      if (i == j) { p_mat[i, j] <- NA_real_; next }
      r_val <- r_mat[i, j]
      n <- n_mat[i, j]
      if (is.na(r_val) || abs(r_val) >= 1 || n < 3) { p_mat[i, j] <- NA_real_; next }
      t_val <- r_val * sqrt(n - 2) / sqrt(1 - r_val^2)
      p_mat[i, j] <- 2 * pt(-abs(t_val), df = n - 2)
    }
  }
  list(r = r_mat, p = p_mat, method = method)
}

# ── Normality tests ───────────────────────────────────────────────────────────

# Standard errors of skewness and excess kurtosis under normality (used for the
# z-test approach below). Standard formulas (e.g. SPSS); see also
# Kim (2013), doi:10.5395/rde.2013.38.1.52.
se_skewness <- function(n) {
  if (n <= 3) return(NA_real_)
  sqrt((6 * n * (n - 1)) / ((n - 2) * (n + 1) * (n + 3)))
}
se_kurtosis <- function(n) {
  if (n <= 3) return(NA_real_)
  sqrt((24 * n * (n - 1)^2) / ((n - 3) * (n - 2) * (n + 3) * (n + 5)))
}

# z-critical value for the skew/SE and kurtosis/SE test, tiered by N following
# Kim (2013): small samples use the usual alpha = .05 critical value; the
# critical value is tightened for moderate samples because SE shrinks as N
# grows and trivial deviations become "significant"; above n = 300 the z-test
# is not recommended at all (parallel to why this app already discourages
# Shapiro-Wilk p-values for n > 200 — same underlying issue).
z_normality_tier <- function(n) {
  if (is.na(n) || n < 10)  return(list(crit = NA_real_, usable = FALSE))
  if (n < 50)              return(list(crit = 1.96, usable = TRUE))
  if (n < 300)             return(list(crit = 3.29, usable = TRUE))
  list(crit = NA_real_, usable = FALSE)
}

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
        # Likert items always have ties; ks.test warns about them on every call.
        ks <- suppressWarnings(ks.test(x_c, "pnorm", mean(x_c), sd(x_c)))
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

    # ── Skew/kurtosis magnitude flag (same thresholds as the Descriptives table:
    #    |skew| > 2 flagged; excess kurtosis > 7 severe) ─────────────────────────
    sk_normal <- if (is.na(skew) || is.na(kurt)) "—"
                 else if (abs(skew) > 2 || abs(kurt) > 7) "No" else "Yes"

    # ── Skew/kurtosis z-test (skew/SE, kurtosis/SE), Kim (2013) ─────────────────
    ses <- se_skewness(n); sek <- se_kurtosis(n)
    z_skew <- if (!is.na(skew) && !is.na(ses) && ses > 0) skew / ses else NA_real_
    z_kurt <- if (!is.na(kurt) && !is.na(sek) && sek > 0) kurt / sek else NA_real_
    tier   <- z_normality_tier(n)
    z_sig  <- if (!tier$usable || is.na(z_skew) || is.na(z_kurt)) "—"
              else if (abs(z_skew) > tier$crit || abs(z_kurt) > tier$crit) "No" else "Yes"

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
      SES       = if (is.na(ses)) "—" else sprintf("%.4f", ses),
      SEK       = if (is.na(sek)) "—" else sprintf("%.4f", sek),
      Z_skew    = if (is.na(z_skew)) "—" else sprintf("%.3f", z_skew),
      Z_kurt    = if (is.na(z_kurt)) "—" else sprintf("%.3f", z_kurt),
      Z_sig     = z_sig,
      SK_Normal = sk_normal,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# ── Model string ──────────────────────────────────────────────────────────────

# Scales repeated over waves bring the residual covariances of each item across waves with them
# (longitudinal_residual_covs()).
build_model_string <- function(latent_vars, extra_params = character(0)) {
  lines <- mapply(function(name, items) {
    paste0(lavaan_safe_name(name), " =~ ", paste(lavaan_safe_name(items), collapse = " + "))
  }, names(latent_vars), latent_vars, SIMPLIFY = TRUE)
  long <- setdiff(longitudinal_residual_covs(latent_vars), extra_params)
  paste(c(lines, long, extra_params), collapse = "\n")
}

# ── Factor correlation constraints (blanket + pairwise) ───────────────────────
# Combines two independent controls into one de-duplicated set of factor pairs
# that should be constrained orthogonal (~~ 0*) in the CFA model:
#   factor_corr_settings : named list, factor -> "correlated" | "orthogonal"
#                           ("orthogonal" = orthogonal to ALL other factors)
#   factor_pair_settings : named list, factor -> character vector of OTHER
#                           factor names it should NOT correlate with
#                           (fine-grained override; unchecking on EITHER side
#                           of a pair is enough to decorrelate that pair)
get_orthogonal_pairs <- function(factor_names, factor_corr_settings = list(),
                                  factor_pair_settings = list()) {
  pairs <- character(0)
  add_pair <- function(a, b) {
    if (identical(a, b)) return(invisible(NULL))
    key <- paste(sort(c(a, b)), collapse = "__")
    pairs <<- unique(c(pairs, key))
  }

  orth_factors <- names(factor_corr_settings)[
    vapply(factor_corr_settings, function(v) identical(v, "orthogonal"), logical(1))
  ]
  orth_factors <- intersect(orth_factors, factor_names)
  if (length(orth_factors) >= 1) {
    other_factors <- setdiff(factor_names, orth_factors)
    if (length(orth_factors) >= 2) {
      cmb <- utils::combn(orth_factors, 2, simplify = FALSE)
      for (pr in cmb) add_pair(pr[1], pr[2])
    }
    for (of in orth_factors) for (cf in other_factors) add_pair(of, cf)
  }

  for (fac in names(factor_pair_settings)) {
    if (!fac %in% factor_names) next
    excl <- intersect(factor_pair_settings[[fac]], factor_names)
    for (other in excl) add_pair(fac, other)
  }

  pairs
}

build_orthogonal_lines <- function(orth_pair_keys) {
  if (length(orth_pair_keys) == 0) return(character(0))
  parts <- strsplit(orth_pair_keys, "__", fixed = TRUE)
  vapply(parts, function(pr) paste0(pr[1], " ~~ 0*", pr[2]), character(1))
}

# ── Fit evaluation ────────────────────────────────────────────────────────────

get_fit_indices <- function(fit_obj) {
  # lavaan::fitMeasures() stops for a model that did not converge. Uncaught inside a button
  # handler, that ends the whole Shiny session, so it becomes "no indices" here.
  converged <- isTRUE(tryCatch(lavaan::lavInspect(fit_obj, "converged"), error = function(e) FALSE))
  all_fm <- if (converged) tryCatch(lavaan::fitMeasures(fit_obj), error = function(e) numeric(0))
            else numeric(0)
  pick   <- function(...) {
    for (nm in c(...)) if (nm %in% names(all_fm) && !is.na(all_fm[[nm]])) return(unname(all_fm[[nm]]))
    NA_real_
  }
  # With a robust estimator (MLR, WLSMV ...) the "robust" RMSEA, CFI and TLI (lavaan's corrected
  # formulas) come first: the "scaled" versions plug the robust chi-square into the normal-theory
  # formula, which has no theoretical justification and drifts with non-normality (Gao, Shi &
  # Maydeu-Olivares, 2019; Xia & Yang, 2019). Plain ML has neither, so the ordinary indices are used.
  list(
    cfi         = pick("cfi.robust",            "cfi.scaled",            "cfi"),
    tli         = pick("tli.robust",            "tli.scaled",            "tli"),
    rmsea       = pick("rmsea.robust",          "rmsea.scaled",          "rmsea"),
    rmsea_lower = pick("rmsea.ci.lower.robust", "rmsea.ci.lower.scaled", "rmsea.ci.lower"),
    rmsea_upper = pick("rmsea.ci.upper.robust", "rmsea.ci.upper.scaled", "rmsea.ci.upper"),
    srmr        = if ("srmr" %in% names(all_fm)) unname(all_fm["srmr"])
                  else if ("wrmr" %in% names(all_fm)) unname(all_fm["wrmr"])
                  else NA_real_,
    srmr_label  = if ("srmr" %in% names(all_fm)) "SRMR" else "WRMR",
    chisq       = pick("chisq.scaled", "chisq"),
    df          = pick("df.scaled",    "df"),
    pvalue      = pick("pvalue.scaled","pvalue"),
    cfi_scaled  = pick("cfi.scaled"),
    aic         = pick("aic"),
    bic         = pick("bic"),
    robust      = !is.na(pick("cfi.robust")),
    estimator   = tryCatch(toupper(lavaan::lavInspect(fit_obj, "options")$estimator), error = function(e) NA_character_),
    categorical = tryCatch(length(lavaan::lavNames(fit_obj, "ov.ord")) > 0, error = function(e) FALSE),
    npar        = tryCatch(as.integer(lavaan::lavInspect(fit_obj, "npar")), error = function(e) NA_integer_),
    nobs        = tryCatch(as.integer(sum(lavaan::lavInspect(fit_obj, "nobs"))), error = function(e) NA_integer_),
    converged   = converged
  )
}

evaluate_fit <- function(fi) {
  if (isFALSE(fi$converged)) return("NOT CONVERGED")
  # No degrees of freedom: perfect fit by construction, so calling it good would mislead.
  if (isTRUE(fi$df == 0)) return("SATURATED")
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
  if (isFALSE(fi$converged))
    return(paste("The model did not converge, so no fit indices or estimates should be interpreted.",
                 "Check for too few cases, items that barely correlate, or too complex a model."))
  if (isTRUE(fi$df == 0))
    return("Fit cannot be tested: the model has 0 degrees of freedom, so it fits perfectly by construction.")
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
    "Poor fit — find the source of the misfit before interpreting the estimates:")
  paste0(lead, " ", paste(parts, collapse = "; "), ".")
}

# ── Factor loadings ───────────────────────────────────────────────────────────

# parameterEstimates() that always has se and pvalue columns (lavaan omits them when the
# standard errors could not be computed).
safe_estimates <- function(fit_obj) {
  p <- tryCatch(lavaan::parameterEstimates(fit_obj, standardized = TRUE),
                error = function(e) lavaan::parameterEstimates(fit_obj))
  for (col in c("se", "pvalue", "std.all")) if (is.null(p[[col]])) p[[col]] <- rep(NA_real_, nrow(p))
  p
}

# NULL for a usable fit, otherwise why its estimates should not be interpreted. lavaan
# returns an object either way, so without this the app reports "fitted".
fit_problem <- function(fit_obj) {
  if (!isTRUE(tryCatch(lavaan::lavInspect(fit_obj, "converged"), error = function(e) FALSE)))
    return("The model did not converge: do not interpret its estimates.")
  p <- lavaan::parameterEstimates(fit_obj, ci = FALSE)   # ci = FALSE: no bootstrap intervals again
  if (is.null(p$se) || any(is.na(p$se[p$op %in% c("=~", "~")])))
    return(paste("Standard errors could not be computed, usually because the model is not",
                 "identified: do not interpret its estimates."))
  NULL
}

get_factor_loadings <- function(fit_obj) {
  p    <- safe_estimates(fit_obj)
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

# lavaan's messages for unsupported estimator / missing-data combinations do not tell a
# user what to change, so put that first.
friendly_fit_error <- function(msg, estimator, missing_method) {
  flat <- gsub("\\s+", " ", msg)
  hint <- if (grepl("ordered data is not supported", flat)) {
    "ML and MLR cannot fit ordinal items. Choose WLSMV or ULSMV under CFA > Configure."
  } else if (grepl("missing ?= ?\"ml\" (is )?not", flat)) {
    "FIML needs ML or MLR with continuous items. Choose pairwise or listwise deletion, or another estimator."
  } else if (grepl("infinite or missing values", flat) && identical(missing_method, "pairwise") &&
             identical(toupper(estimator), "MLR")) {
    "MLR cannot use pairwise deletion when data are missing. Choose listwise deletion or FIML."
  }
  if (is.null(hint)) msg else paste0(hint, " (lavaan: ", flat, ")")
}

fit_cfa <- function(model_string, df, ordinal_cols, estimator,
                     missing_method = "pairwise", orthogonal = FALSE) {
  tryCatch(
    lavaan::cfa(model_string, data = df, estimator = estimator,
                ordered = if (length(ordinal_cols) > 0) ordinal_cols else NULL,
                missing = missing_method, orthogonal = orthogonal),
    error = function(e) list(error = friendly_fit_error(e$message, estimator, missing_method))
  )
}

fit_sem_model <- function(model_string, df, ordinal_cols, estimator,
                           missing_method = "pairwise") {
  tryCatch(
    lavaan::sem(model_string, data = df, estimator = estimator,
                ordered = if (length(ordinal_cols) > 0) ordinal_cols else NULL,
                missing = missing_method),
    error = function(e) list(error = friendly_fit_error(e$message, estimator, missing_method))
  )
}

# ── SEM path extraction ───────────────────────────────────────────────────────

get_sem_paths <- function(fit_obj, latent_names) {
  p  <- safe_estimates(fit_obj)
  # Every regression in the model: filtering to latent_names dropped paths whose outcome
  # is a higher-order factor or an observed variable.
  st <- p[p$op == "~", ]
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
             EPC = round(mi_f$epc, 3), SEPC = round(mi_f$sepc.all %||% NA_real_, 3), Factor = var_to_factor[mi_f$lhs],
             stringsAsFactors = FALSE, row.names = NULL) |> head(15)
}

get_structural_mi <- function(fit_obj, latent_names, already_added = character(0)) {
  mi_df <- tryCatch(lavaan::modindices(fit_obj, sort. = TRUE, maximum.number = 50),
                    error = function(e) NULL)
  if (is.null(mi_df) || nrow(mi_df) == 0) return(NULL)
  latent_names <- union(latent_names, lavaan::lavNames(fit_obj, "lv"))  # includes higher-order factors
  mi_f <- mi_df[!is.na(mi_df$mi) & mi_df$mi > MI_THRESHOLD &
    ((mi_df$op == "~~" & mi_df$lhs %in% latent_names & mi_df$rhs %in% latent_names &
        mi_df$lhs != mi_df$rhs) |
     (mi_df$op == "~"  & mi_df$lhs %in% latent_names & mi_df$rhs %in% latent_names)), ]
  if (nrow(mi_f) == 0) return(NULL)
  pstr <- paste(mi_f$lhs, mi_f$op, mi_f$rhs); rstr <- paste(mi_f$rhs, mi_f$op, mi_f$lhs)
  if (length(already_added) > 0) mi_f <- mi_f[!(pstr %in% already_added | rstr %in% already_added), ]
  if (nrow(mi_f) == 0) return(NULL)
  data.frame(Parameter = paste(mi_f$lhs, mi_f$op, mi_f$rhs), MI = round(mi_f$mi, 2),
             EPC = round(mi_f$epc, 3), SEPC = round(mi_f$sepc.all %||% NA_real_, 3), stringsAsFactors = FALSE, row.names = NULL) |> head(15)
}

# ── modsem ────────────────────────────────────────────────────────────────────

inject_interaction <- function(model_string, outcome, x_var, z_var) {
  term  <- paste0(x_var, ":", z_var)
  lines <- strsplit(model_string, "\n")[[1]]
  idx   <- grep(paste0("^\\s*", outcome, "\\s*~(?!~)"), lines, perl = TRUE)  # not a "~~" line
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

# Parses structural ("~", not "=~") lines into a directed lhs<-rhs graph and
# checks for cycles via DFS. modsem (getSortedEtas()) requires a non-recursive
# (acyclic) structural model and fails with a cryptic internal error otherwise
# — this lets callers detect the problem beforehand and explain it in terms
# the user can act on.
model_has_cycle <- function(model_string) {
  lines <- strsplit(model_string, "\n")[[1]]
  # "~~" lines are covariances, not directed paths.
  struct <- lines[grepl("~", lines) & !grepl("=~|~~", lines) & nchar(trimws(lines)) > 0]
  if (length(struct) == 0) return(FALSE)
  lhs_vars <- trimws(sub("~.*", "", struct))
  rhs_raw  <- sub(".*~", "", struct)
  rhs_list <- Map(function(rhs_txt) {
    rhs_terms <- trimws(unlist(strsplit(gsub("[*:]", " ", rhs_txt), "\\+")))
    rhs_vars  <- unique(trimws(unlist(strsplit(rhs_terms, "\\s+"))))
    rhs_vars[nzchar(rhs_vars)]
  }, rhs_raw)
  # Aggregate multiple lines with the same lhs (e.g. two separate "A ~ B" /
  # "A ~ C" lines) into one edge list per lhs, rather than only keeping the
  # first line's predictors.
  edges <- tapply(seq_along(lhs_vars), lhs_vars, function(idx) unique(unlist(rhs_list[idx])))

  visiting <- character(0); visited <- character(0)
  has_cycle_from <- function(node) {
    if (node %in% visiting) return(TRUE)
    if (node %in% visited) return(FALSE)
    visiting <<- c(visiting, node)
    for (nbr in edges[[node]] %||% character(0)) {
      if (nbr %in% names(edges) && has_cycle_from(nbr)) return(TRUE)
    }
    visiting <<- setdiff(visiting, node)
    visited  <<- c(visited, node)
    FALSE
  }
  any(vapply(unique(lhs_vars), has_cycle_from, logical(1)))
}

# Defaults follow modsem's own (24 nodes, adaptive quadrature), so the replication script's plain
# modsem() call reproduces the app. With adaptive quadrature off, LMS on modsem's oneInt data gave
# X:Z = .713 and D = 675.64 instead of the documented .718 and 676.56.
run_modsem <- function(model_string, df, method, nodes = 24,
                        robust_se = FALSE, adaptive_quad = TRUE) {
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

# LMS/QML: likelihood-ratio test against the same model without the interaction, with the R-squared
# of the outcome in both, as modsem's authors report it (Slupphaug, Mehmetoglu & Mittner, 2024).
# NULL for the product-indicator methods or when the comparison model fails.
modsem_h0_test <- function(fit, y) {
  if (!inherits(fit, "modsem_da")) return(NULL)
  tryCatch({
    h0 <- NULL
    suppressMessages(suppressWarnings(invisible(capture.output(h0 <- modsem::estimate_h0(fit), type = "output"))))
    cmp <- modsem::compare_fit(est_h1 = fit, est_h0 = h0)
    r2 <- function(m) { v <- modsem::modsem_inspect(m, "r2.lv"); if (y %in% names(v)) unname(v[[y]]) else NA_real_ }
    if (!is.finite(cmp$D)) return(NULL)
    list(D = cmp$D, df = cmp$df, p = cmp$p, r2_h1 = r2(fit), r2_h0 = r2(h0))
  }, error = function(e) NULL)
}

# Skew and excess kurtosis of the predictor's and moderator's items. With strongly non-normal items
# LMS (and QML, which approximates it) overestimate the interaction and inflate Type I error, while
# unconstrained product indicators stay unbiased from N = 500 (Cham, West, Ma & Aiken, 2012).
moderation_nonnormality <- function(df, items, skew_cut = 1, kurt_cut = 2) {
  items <- intersect(items, names(df))
  if (!length(items)) return(NULL)
  st <- do.call(rbind, lapply(items, function(v) {
    x <- suppressWarnings(as.numeric(df[[v]])); x <- x[is.finite(x)]
    if (length(x) < 3 || stats::sd(x) == 0) return(NULL)
    z <- (x - mean(x)) / stats::sd(x)
    data.frame(item = v, skew = mean(z^3), kurtosis = mean(z^4) - 3)
  }))
  if (is.null(st)) return(NULL)
  st$flag <- abs(st$skew) >= skew_cut | st$kurtosis >= kurt_cut
  st
}

# modsem drops every row with a missing value on any observed variable in the model,
# whatever missing-data method was chosen for CFA/SEM. This is how many it kept.
modsem_rows_used <- function(fit_obj) {
  n <- tryCatch(as.numeric(sum(stats::nobs(fit_obj))), error = function(e) NA_real_)
  if (length(n) == 1L && is.finite(n) && n > 0) n else NA_real_
}

describe_rows_used <- function(used, total) {
  if (length(used) != 1L || is.na(used))
    return(sprintf("Rows used: not reported (%d in the data). Moderation uses complete rows only.", total))
  if (used >= total) return(sprintf("Rows used: all %d.", total))
  sprintf("Rows used: %d of %d. %d rows with a missing value on any item in the model were left out (moderation needs complete data).",
          used, total, total - used)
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

# modsem's QML/LMS tables name the columns std.error / z.value / p.value.
normalise_param_names <- function(r) {
  old <- c("std.error", "z.value", "p.value"); new <- c("se", "z", "pvalue")
  hit <- match(names(r), old)
  names(r)[!is.na(hit)] <- new[hit[!is.na(hit)]]
  r
}

# The product term is "X:Z" for QML/LMS but "XZ" for the product-indicator methods.
interaction_terms <- function(x_var, z_var) {
  c(paste0(x_var, ":", z_var), paste0(z_var, ":", x_var), paste0(x_var, z_var), paste0(z_var, x_var))
}

# SD of a variable in a fitted (moderation) model, so that "+/- 1 SD" means what it says.
# An endogenous variable's total variance is its residual variance plus what its
# (linear) predictors explain. Returns 1 when the parameters carry no variance for it.
model_variable_sd <- function(params, v) {
  total_cov <- function(a, b, seen = character(0)) {
    preds <- function(y) params[params$op == "~" & params$lhs == y & !grepl(":", params$rhs), ]
    if (nrow(preds(a)) && !a %in% seen)
      return(sum(vapply(seq_len(nrow(preds(a))), function(i)
        preds(a)$est[i] * total_cov(preds(a)$rhs[i], b, c(seen, a)), numeric(1))) +
          (if (a == b) residual(a, a) else 0))
    if (nrow(preds(b)) && !b %in% seen) return(total_cov(b, a, seen))
    residual(a, b)
  }
  residual <- function(a, b) {
    hit <- params$est[params$op == "~~" & ((params$lhs == a & params$rhs == b) |
                                             (params$lhs == b & params$rhs == a))]
    if (length(hit)) hit[1] else 0
  }
  if (is.null(params) || !all(c("lhs", "op", "rhs", "est") %in% names(params))) return(1)
  variance <- total_cov(v, v)
  if (length(variance) == 1 && is.finite(variance) && variance > 0) sqrt(variance) else 1
}

extract_modsem_params <- function(fit_obj) {
  r <- tryCatch(lavaan::parameterEstimates(fit_obj, standardized = TRUE), error = function(e) NULL)
  if (!is.null(r) && is.data.frame(r) && "est" %in% names(r) && nrow(r) > 0) return(normalise_param_names(r))

  r <- tryCatch(lavaan::parameterEstimates(fit_obj@lavaan, standardized = TRUE), error = function(e) NULL)
  if (!is.null(r) && is.data.frame(r) && nrow(r) > 0) return(normalise_param_names(r))

  r <- tryCatch({
    fn <- utils::getFromNamespace("parameter_estimates", "modsem")
    fn(fit_obj)
  }, error = function(e) NULL)
  if (!is.null(r) && is.data.frame(r) && "est" %in% names(r)) return(normalise_param_names(r))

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

# Simple slopes at -1 SD, mean (0), and +1 SD of the moderator. b_xz (and its variance and
# covariance) are rescaled to "per 1 SD of the moderator", so that the slopes, difference
# test, Johnson-Neyman points and plots downstream are all on that scale.
run_simple_slopes <- function(fit_obj, x_var, z_var, y_var) {
  term <- paste0(x_var, ":", z_var)
  terms <- interaction_terms(x_var, z_var)

  params <- extract_modsem_params(fit_obj)
  b_x    <- numeric(0)
  b_xz   <- numeric(0)
  x_row  <- xz_row <- NULL

  if (!is.null(params) && is.data.frame(params) && "est" %in% names(params)) {
    if (all(c("lhs", "op", "rhs") %in% names(params))) {
      x_row  <- params[params$lhs == y_var & params$op == "~" & params$rhs == x_var, ]
      xz_row <- params[params$lhs == y_var & params$op == "~" & params$rhs %in% terms, ]
      b_x    <- x_row$est
      b_xz   <- xz_row$est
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

  sd_z <- model_variable_sd(params, z_var)
  sd_x <- model_variable_sd(params, x_var)
  b_x <- b_x[1]; b_xz_raw <- b_xz[1]; b_xz <- b_xz_raw * sd_z
  slope_low  <- b_x + b_xz * (-1)
  slope_mean <- b_x                    # effect at mean of Z (z = 0)
  slope_high <- b_x + b_xz * (+1)

  vcov_mat <- tryCatch(vcov(fit_obj), error = function(e) NULL)
  se_low <- NA; se_mean <- NA; se_high <- NA
  t_low  <- NA; t_mean  <- NA; t_high  <- NA
  p_low  <- NA; p_mean  <- NA; p_high  <- NA

  if (!is.null(vcov_mat) && !is.null(rownames(vcov_mat))) {
    rn <- rownames(vcov_mat)
    # Rows are named "Y~X", or by parameter label (e.g. "Gamma_X_Y" for CA/UCA).
    find_row <- function(rhs, row) which(rn %in% c(
      paste0(y_var, "~", rhs), paste0(y_var, " ~ ", rhs),
      if (!is.null(row) && "label" %in% names(row)) row$label[nzchar(row$label)]))
    xi  <- find_row(x_var, x_row)
    xzi <- find_row(terms, xz_row)
    if (length(xi) > 0 && length(xzi) > 0) {
      vx   <- vcov_mat[xi[1], xi[1]]
      vxz  <- vcov_mat[xzi[1], xzi[1]] * sd_z^2
      cxxz <- vcov_mat[xi[1], xzi[1]] * sd_z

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
    b_x = b_x, b_xz = b_xz, b_xz_raw = b_xz_raw, sd_x = sd_x, sd_z = sd_z,
    x_var = x_var, z_var = z_var, y_var = y_var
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

# Where the slope is significant. It is significant where A z^2 + B z + C > 0, so with
# A < 0 that is BETWEEN the two boundaries, not outside them.
jn_region_text <- function(jn, digits = 3) {
  significant_at <- function(z) jn$A * z^2 + jn$B * z + jn$C > 0
  pts <- jn$jn_points
  if (!length(pts))
    return(paste(if (significant_at(0)) "significant at every" else "not significant at any",
                 "value of the moderator"))
  shown <- sprintf(paste0("%.", digits, "f"), pts)
  if (length(pts) == 1)
    return(paste("significant", if (significant_at(pts + 1)) "above" else "below", shown))
  if (significant_at(mean(pts))) sprintf("significant between %s and %s", shown[1], shown[2])
  else sprintf("significant below %s and above %s", shown[1], shown[2])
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
      x        = sprintf("%s (SD units)", z_var),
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
  xr <- seq(-2.5, 2.5, 0.1)          # SD units of X
  sd_x <- slopes$sd_x %||% 1          # slopes are per raw unit of X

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
      Y     = ld$slope * sd_x * xr,
      Level = ld$label,
      Y_lo  = if (ci_ok) (ld$slope - 1.96 * ld$se) * sd_x * xr else NA_real_,
      Y_hi  = if (ci_ok) (ld$slope + 1.96 * ld$se) * sd_x * xr else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  df_p        <- do.call(rbind, rows)
  df_p$Level  <- factor(df_p$Level, levels = label_order)

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    yr <- range(df_p$Y, na.rm = TRUE)
    plot(xr, slopes$slope_low * sd_x * xr, type = "l", lwd = 2,
         col = SLOPE_COLORS["low"], ylim = yr,
         xlab = paste(x_var, "(SD units)"),
         ylab = paste(y_var, "(model units)"),
         main = sprintf("Simple Slopes: %s -> %s by levels of %s", x_var, y_var, z_var))
    if (show_mean) lines(xr, slopes$slope_mean * sd_x * xr, lwd = 2, col = SLOPE_COLORS["mean_z"])
    lines(xr, slopes$slope_high * sd_x * xr, lwd = 2, col = SLOPE_COLORS["high"])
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
      x     = sprintf("%s (SD units)", x_var),
      y     = sprintf("%s (model units)", y_var),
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

# ── Parallel workers ─────────────────────────────────────────────────────────
# Cores for resampling: all but one, at most 6 (each worker on Windows is a separate R process
# that loads lavaan, so memory grows with the count). Below `min_jobs` resamples the start-up
# cost of the workers outweighs the gain, so the work stays on one core.
boot_workers <- function(jobs = Inf, min_jobs = 50L) {
  cores <- tryCatch(parallel::detectCores(logical = TRUE), error = function(e) NA_integer_)
  if (is.na(cores) || jobs < min_jobs) return(1L)
  as.integer(max(1L, min(cores - 1L, 6L)))
}
# lavaan's `parallel` value for that many workers: forked processes where the OS has them.
lavaan_parallel <- function(workers) {
  if (workers <= 1L) "no" else if (.Platform$OS.type == "windows") "snow" else "multicore"
}

# ── Mediation (indirect effects) — supports simple, parallel, serial ──────────

# med_paths: list of lists, each with:
#   type = "simple": list(type="simple", x, m, y)
#   type = "parallel": list(type="parallel", x, ms=c("M1","M2",...), y)
#   type = "serial": list(type="serial", x, m1, m2, y)
#
# For backward compatibility: old-style list(x, m, y) treated as simple.
# The measurement model of `factors` only. A factor left in the model without any path is an
# exogenous variable that may relate to the outcome only through the predictors, which
# distorts the paths being tested (a total effect of .60 came out as .76 in one check).
# Returns the model unchanged if it cannot be reduced safely.
keep_factors <- function(cfa_model, factors) {
  lines <- trimws(unlist(strsplit(gsub("[#!][^\n]*", "", cfa_model), "[\n;]")))
  lines <- lines[nzchar(lines)]
  # Join statements that run over several lines ("F =~ a +" / "b").
  joined <- character(0)
  for (line in lines) {
    if (length(joined) && (grepl("[+~*]$", joined[length(joined)]) || grepl("^\\+", line)))
      joined[length(joined)] <- paste(joined[length(joined)], line)
    else joined <- c(joined, line)
  }
  lhs <- trimws(sub("(=~|~~|~|:=|==|<|>).*", "", joined))
  measures <- grepl("=~", joined)
  terms <- function(x) {
    right <- trimws(unlist(strsplit(sub("^[^~]*~~?", "", x), "+", fixed = TRUE)))
    trimws(sub(".*\\*", "", right))
  }
  # A higher-order factor needs the factors below it.
  repeat {
    below <- unlist(lapply(joined[measures & lhs %in% factors], terms))
    more <- setdiff(intersect(below, lhs[measures]), factors)
    if (!length(more)) break
    factors <- c(factors, more)
  }
  if (!any(measures) || all(lhs[measures] %in% factors)) return(cfa_model)
  known <- c(factors, unlist(lapply(joined[measures & lhs %in% factors], terms)))
  keep <- ifelse(measures, lhs %in% factors,
    vapply(seq_along(joined), function(i) lhs[i] %in% known && all(terms(joined[i]) %in% known), logical(1)))
  reduced <- paste(joined[keep], collapse = "\n")
  valid <- tryCatch(setequal(lavaan::lavNames(lavaan::lavaanify(reduced), "lv"), intersect(factors, lhs[measures])),
                    error = function(e) FALSE)
  if (valid) reduced else cfa_model
}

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
      estimator, ") was switched to ML for this step."
    )
    if (length(ordinal_cols) > 0) {
      estimator_note <- paste(estimator_note,
        "Indicators are treated as continuous — interpret indirect effects accordingly.")
    }
  }
  # ML never supports lavaan's ordered= argument, regardless of why ML ended up
  # being the estimator in use (bootstrap override above, or the user's own
  # choice) — passing both together is exactly what throws lavaan's
  # "estimator ML for ordered data is not supported yet" error.
  med_ordered <- if (length(ordinal_cols) > 0 && !grepl("^ML", toupper(med_estimator))) ordinal_cols else NULL

  # Build labeled structural syntax for all path types
  a_lines   <- character(0)
  b_lines   <- character(0)
  def_lines <- character(0)
  def_counter <- 0L
  # Readable name of each defined effect, for reports: "Support \u2192 Efficacy \u2192 Wellbeing".
  effect_labels <- character(0)
  chain <- function(...) paste(c(...), collapse = " \u2192 ")
  # One label per regression. Chains that share a path must share its label: lavaan keeps
  # only one label per parameter, and the others became "unknown label(s)" errors.
  labels <- character(0)
  regression <- function(y, x, proposed) {
    key <- paste(y, x, sep = " ~ ")
    if (is.na(labels[key])) labels[key] <<- proposed
    unname(labels[key])
  }

  for (i in seq_along(med_paths)) {
    p <- med_paths[[i]]

    # Backward compat: old-style list(x, m, y) = simple
    ptype <- if (!is.null(p$type)) p$type else "simple"

    if (ptype == "simple") {
      def_counter <- def_counter + 1L
      idx         <- def_counter
      a_lb <- regression(p$m, p$x, sprintf("a%d", idx))
      b_lb <- regression(p$y, p$m, sprintf("b%d", idx))
      c_lb <- regression(p$y, p$x, sprintf("cp%d", idx))
      a_lines   <- c(a_lines,   sprintf("%s ~ %s * %s", p$m, a_lb, p$x))
      b_lines   <- c(b_lines,   sprintf("%s ~ %s * %s", p$y, b_lb, p$m))
      b_lines   <- c(b_lines,   sprintf("%s ~ %s * %s", p$y, c_lb, p$x))
      def_lines <- c(def_lines,
        sprintf("ind%d := %s * %s", idx, a_lb, b_lb),
        sprintf("tot%d := %s * %s + %s", idx, a_lb, b_lb, c_lb)
      )
      effect_labels[sprintf("ind%d", idx)] <- paste(chain(p$x, p$m, p$y), "(indirect)")
      effect_labels[sprintf("tot%d", idx)] <- paste(chain(p$x, p$y), "(total)")

    } else if (ptype == "parallel") {
      ms <- p$ms
      if (is.null(ms) || length(ms) < 2) next
      # Direct effect
      def_counter <- def_counter + 1L
      idx         <- def_counter
      c_lb        <- regression(p$y, p$x, sprintf("cp%d", idx))
      b_lines     <- c(b_lines, sprintf("%s ~ %s * %s", p$y, c_lb, p$x))
      ind_terms   <- character(0)
      for (j in seq_along(ms)) {
        a_lb <- regression(ms[j], p$x, sprintf("a%d_%d", idx, j))
        b_lb <- regression(p$y, ms[j], sprintf("b%d_%d", idx, j))
        a_lines   <- c(a_lines, sprintf("%s ~ %s * %s", ms[j], a_lb, p$x))
        b_lines   <- c(b_lines, sprintf("%s ~ %s * %s", p$y,   b_lb, ms[j]))
        def_lines <- c(def_lines,
          sprintf("ind%d_%d := %s * %s", idx, j, a_lb, b_lb))
        effect_labels[sprintf("ind%d_%d", idx, j)] <- paste(chain(p$x, ms[j], p$y), "(indirect)")
        ind_terms <- c(ind_terms, sprintf("%s * %s", a_lb, b_lb))
      }
      def_lines <- c(def_lines,
        sprintf("total_ind%d := %s", idx, paste(ind_terms, collapse = " + ")),
        sprintf("tot%d := %s + %s", idx, paste(ind_terms, collapse = " + "), c_lb)
      )
      effect_labels[sprintf("total_ind%d", idx)] <- paste(chain(p$x, p$y), "(total indirect)")
      effect_labels[sprintf("tot%d", idx)] <- paste(chain(p$x, p$y), "(total)")

    } else if (ptype == "serial") {
      def_counter <- def_counter + 1L
      idx         <- def_counter
      a_lb  <- regression(p$m1, p$x,  sprintf("a%d",  idx))
      d_lb  <- regression(p$m2, p$m1, sprintf("d%d",  idx))
      b_lb  <- regression(p$y,  p$m2, sprintf("b%d",  idx))
      c_lb  <- regression(p$y,  p$x,  sprintf("cp%d", idx))
      a_lines   <- c(a_lines,   sprintf("%s ~ %s * %s",  p$m1, a_lb, p$x))
      a_lines   <- c(a_lines,   sprintf("%s ~ %s * %s",  p$m2, d_lb, p$m1))
      b_lines   <- c(b_lines,   sprintf("%s ~ %s * %s",  p$y,  b_lb, p$m2))
      b_lines   <- c(b_lines,   sprintf("%s ~ %s * %s",  p$y,  c_lb, p$x))
      def_lines <- c(def_lines,
        sprintf("ind_serial%d := %s * %s * %s", idx, a_lb, d_lb, b_lb),
        sprintf("tot%d := %s * %s * %s + %s",  idx, a_lb, d_lb, b_lb, c_lb)
      )
      effect_labels[sprintf("ind_serial%d", idx)] <- paste(chain(p$x, p$m1, p$m2, p$y), "(indirect)")
      effect_labels[sprintf("tot%d", idx)] <- paste(chain(p$x, p$y), "(total)")
    }
  }

  struct <- paste(unique(c(a_lines, b_lines, def_lines)), collapse = "\n")
  used    <- unique(unlist(lapply(med_paths, function(p) c(p$x, p$m, p$ms, p$m1, p$m2, p$y))))
  reduced <- keep_factors(cfa_model, used)
  latents <- function(model) lavaan::lavNames(lavaan::lavaanify(model), "lv")
  left_out <- tryCatch(setdiff(latents(cfa_model), latents(reduced)), error = function(e) character(0))
  full   <- paste(c(reduced, struct), collapse = "\n")

  workers <- if (use_bootstrap) boot_workers(n_bootstrap) else 1L
  tryCatch({
    if (use_bootstrap) {
      fit <- lavaan::sem(full, data = df, estimator = med_estimator,
                         ordered  = med_ordered,
                         missing  = missing_method,
                         se       = "bootstrap", bootstrap = n_bootstrap,
                         parallel = lavaan_parallel(workers), ncpus = workers, iseed = 2026)
      # Percentile intervals: the bias-corrected bootstrap inflates Type I error at N < 500 when one
      # path is zero and the other medium or large (Fritz, Taylor & MacKinnon, 2012).
      params <- lavaan::parameterEstimates(fit, boot.ci.type = "perc", level = 0.95)
    } else {
      fit <- lavaan::sem(full, data = df, estimator = estimator,
                         ordered  = med_ordered,
                         missing  = missing_method,
                         se       = "standard")
      params <- lavaan::parameterEstimates(fit, level = 0.95)
      estimator_note <- if (!is.null(estimator_note)) estimator_note else NULL
    }

    estimator_note <- paste(c(estimator_note, fit_problem(fit)), collapse = " ")
    if (!nzchar(estimator_note)) estimator_note <- NULL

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
    list(fit = fit, table = tbl, model_string = full, left_out = left_out,
         estimator_note = estimator_note, use_bootstrap = use_bootstrap, workers = workers,
         effect_labels = effect_labels, n_bootstrap = if (use_bootstrap) n_bootstrap, estimator = med_estimator,
         switched_from = if (!identical(med_estimator, estimator)) estimator)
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
  model_string <- paste(c(keep_factors(cfa_model, c(y_var, x_var, w_var)), struct_line), collapse = "\n")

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
                        params$rhs %in% interaction_terms(x_var, w_var), ]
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
    n_used = modsem_rows_used(result),
    fit = result  # full modsem fit object for downstream simple slopes / JN analysis
  )
}

# ── Shared semPlot helper ─────────────────────────────────────────────────────

draw_sem_diagram <- function(fit_obj, settings = list(), variable_labels = NULL) {
  if (!requireNamespace("semPlot", quietly = TRUE)) {
    plot.new()
    text(0.5, 0.5,
         "Path diagram unavailable.\nsemPlot requires XML and OpenMx\nwhich are not supported in the browser.",
         cex = 0.9, col = "#555555", adj = 0.5)
    return(invisible(NULL))
  }
  defaults <- list(layout = "tree2", style = "lisrel", labels = "std", edge_size = 0.72, label_length = 40,
                   node_size = 6, item_names = "id", latent_size = 9, show_residuals = FALSE,
                   show_intercepts = FALSE, fade = FALSE, edge_label_position = 0.5,
                   edge_width = 1, arrow_size = 2, curve = 1.5,
                   shape_man = "square", shape_lat = "circle")
  settings <- utils::modifyList(defaults, settings %||% list())
  old_par <- par(mar = c(1, 1, 1, 1))
  on.exit(par(old_par))
  # Short names by default: a whole question does not fit in an item's box. With full labels
  # the boxes become wide rectangles instead. (Without nodeLabels semPlot prints numbers.)
  full <- identical(settings$item_names, "label") && length(variable_labels) > 0
  node_labels <- tryCatch({
    node_names <- semPlot::semPlotModel(fit_obj)@Vars$name
    if (full) unname(display_variable_labels(node_names, variable_labels)) else node_names
  }, error = function(e) NULL)
  semPlot::semPaths(
    fit_obj,
    what         = "std",
    whatLabels   = settings$labels,
    layout       = settings$layout,
    style        = settings$style,
    edge.label.cex = settings$edge_size,
    # Wide boxes cover the far end of an arrow, so its number moves towards the factor.
    edge.label.position = if (full) min(settings$edge_label_position, 0.3) else settings$edge_label_position,
    edge.width   = settings$edge_width * 0.5,
    asize        = settings$arrow_size,
    nCharNodes   = settings$label_length,
    title        = FALSE,
    fade         = settings$fade,
    residuals    = settings$show_residuals,
    intercepts   = settings$show_intercepts,
    nodeLabels   = node_labels,
    # Colour shows the sign only. lavaan fixes one loading per factor; drawing it dashed
    # (the default) makes a technical detail look like a finding.
    posCol       = "#33526B",
    negCol       = "#A65A34",
    thresholds   = FALSE,
    fixedStyle   = 1,
    freeStyle    = 1,
    cut          = 0,
    border.color = "#5B6472",
    color        = list(lat = "#EFECF6", man = "#FFFFFF"),
    label.scale.equal = !full,
    sizeMan      = settings$node_size * if (full) 3 else 1.15,
    sizeMan2     = settings$node_size * if (full) 0.8 else 0.75,
    sizeLat      = settings$latent_size,
    shapeMan     = if (full || identical(settings$shape_man, "square")) "rectangle" else settings$shape_man,
    shapeLat     = settings$shape_lat,
    curve        = settings$curve,
    rotation     = 2
  )
}

diagram_settings_from_input <- function(input, prefix) {
  read <- function(suffix, default) input[[paste0(prefix, "_diagram_", suffix)]] %||% default
  list(
    layout = read("layout", "tree2"),
    style = read("style", "lisrel"),
    labels = read("labels", "std"),
    edge_size = as.numeric(read("edge_size", 0.72)),
    edge_label_position = as.numeric(read("edge_label_position", 0.5)),
    edge_width = as.numeric(read("edge_width", 1)),
    arrow_size = as.numeric(read("arrow_size", 2)),
    curve = as.numeric(read("curve", 1.5)),
    node_size = as.numeric(read("node_size", 6)),
    latent_size = as.numeric(read("latent_size", 9)),
    shape_man = read("shape_man", "square"),
    shape_lat = read("shape_lat", "circle"),
    label_length = as.numeric(read("label_length", 40)),
    item_names = read("item_names", "id"),
    show_residuals = isTRUE(read("residuals", FALSE)),
    show_intercepts = isTRUE(read("intercepts", FALSE)),
    fade = isTRUE(read("fade", FALSE))
  )
}

# ── CFA-only export ───────────────────────────────────────────────────────────

# With ordinal items, the polychoric correlations and thresholds the model was fitted to, so that
# others can reproduce the analysis (Xia & Yang, 2019, found that published studies rarely report them).
# For continuous items, the sample covariance matrix and means, which Jackson, Gillaspy and
# Purc-Stephenson (2009) ask to be made available.
write_polychoric_files <- function(fit, dir, prefix) {
  if (!inherits(fit, "lavaan") || lavaan::lavInspect(fit, "ngroups") != 1L) return(invisible(NULL))
  ss <- tryCatch(lavaan::lavInspect(fit, "sampstat"), error = function(e) NULL)
  if (is.null(ss)) return(invisible(NULL))
  if (!length(lavaan::lavNames(fit, "ov.ord"))) {
    if (!is.null(ss$cov)) utils::write.csv(round(unclass(ss$cov), 4), file.path(dir, paste0(prefix, "_sample_covariances.csv")))
    if (!is.null(ss$mean)) utils::write.csv(data.frame(variable = names(ss$mean), mean = round(unclass(ss$mean), 4)),
                                             file.path(dir, paste0(prefix, "_sample_means.csv")), row.names = FALSE)
    return(invisible(NULL))
  }
  if (!is.null(ss$cov)) utils::write.csv(round(unclass(ss$cov), 4), file.path(dir, paste0(prefix, "_polychoric_correlations.csv")))
  if (!is.null(ss$th)) utils::write.csv(data.frame(threshold = names(ss$th), value = round(unclass(ss$th), 4)),
                                         file.path(dir, paste0(prefix, "_thresholds.csv")), row.names = FALSE)
  invisible(NULL)
}

generate_cfa_output_dir <- function(cfa_fit, latent_vars, cfa_extra,
                                     estimator = "WLSMV", missing_method = "pairwise",
                                     diagram_settings = list(), variable_labels = NULL) {
  # tempfile() (not a hand-rolled Sys.time() name) so two exports firing within
  # the same wall-clock second - e.g. two concurrent user sessions on a hosted
  # deployment sharing one R process - never collide on the same directory and
  # silently interleave/overwrite each other's output files.
  tmp <- tempfile("cfa_")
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
  write_polychoric_files(cfa_fit, tmp, "cfa")

  ld <- get_factor_loadings(cfa_fit)
  if (!is.null(ld)) write.csv(ld, file.path(tmp, "cfa_loadings.csv"), row.names = FALSE)

  writeLines(
    tryCatch(capture.output(lavaan::summary(cfa_fit, fit.measures = TRUE, standardized = TRUE)),
             error = function(e) paste("lavaan summary unavailable:", conditionMessage(e))),
    file.path(tmp, "cfa_lavaan_summary.txt")
  )

  if (length(cfa_extra) > 0)
    writeLines(c("# Residual covariances added during CFA phase:", cfa_extra),
               file.path(tmp, "modification_history.txt"))

  tryCatch({
    grDevices::png(file.path(tmp, "cfa_path_diagram.png"), width = 1600, height = 1100, res = 130)
    draw_sem_diagram(cfa_fit, diagram_settings, variable_labels)
    grDevices::dev.off()
  }, error = function(e) try(grDevices::dev.off(), silent = TRUE))

  tmp
}

# ── APA formatting helper ─────────────────────────────────────────────────────

apa_p <- function(p) {
  if (is.na(p)) return("—")
  apaw_p(p)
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
                                 invariance_result = NULL, diagram_settings = list(),
                                 variable_labels = NULL) {
  # tempfile() (not a hand-rolled Sys.time() name) so two exports firing within
  # the same wall-clock second never collide on the same directory - see the
  # identical comment in generate_cfa_output_dir().
  tmp <- tempfile("sempathy_")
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
    draw_sem_diagram(sem_result$fit, diagram_settings, variable_labels)
    grDevices::dev.off()
  }, error = function(e) try(grDevices::dev.off(), silent = TRUE))

  # ── Single-path moderation ───────────────────────────────────────────────────
  if (!is.null(modsem_result) && is.null(modsem_result[["error"]])) {
    writeLines(c(if (!is.null(modsem_result$n_total))
                   c(describe_rows_used(modsem_result$n_used, modsem_result$n_total), ""),
                 summarise_modsem(modsem_result$fit, modsem_result$method)),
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
      jn_txt <- c(
        if (length(pts))
          sprintf("JN transition point(s): W = %s (alpha = %.2f)",
                  paste(round(pts, 3), collapse = " and "), jn_result$alpha %||% 0.05),
        sprintf("The slope is %s (moderator in SD units).", jn_region_text(jn_result)))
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
  is_categorical <- length(ord) > 0

  base_args <- list(model = model, data = df, group = group_var,
                    estimator = estimator, ordered = ord, missing = missing_method)

  # Categorical (ordered) indicators: constraining "intercepts" alone is a silent no-op
  # (they are fixed at 0), so Scalar constrains thresholds AND the latent-response
  # intercepts, and 'theta' parameterization is used so that residual variances are free
  # parameters that the Strict step can constrain (Wu & Estabrook, 2016,
  # doi:10.1007/s11336-016-9506-0; Svetina, Rutkowski, & Rutkowski, 2020).
  if (is_categorical) {
    base_args$parameterization <- "theta"
    metric_eq <- "loadings"
    # Both are needed: with thresholds alone lavaan leaves the item intercepts free in
    # the other groups, so a shifted (biased) item cannot make the step fail.
    scalar_eq <- c("loadings", "thresholds", "intercepts")
    strict_eq <- c("loadings", "thresholds", "intercepts", "residuals")
  } else {
    metric_eq <- "loadings"
    scalar_eq <- c("loadings", "intercepts")
    strict_eq <- c("loadings", "intercepts", "residuals")
  }

  # The four models do not depend on each other, so they are fitted side by side. The worker
  # function only needs lavaan; errors come back as messages and are worded here.
  steps <- list(config = NULL, metric = metric_eq, scalar = scalar_eq, strict = strict_eq)
  fit_step <- function(eq, args, fitter) tryCatch(
    do.call(fitter, if (is.null(eq)) args else c(args, list(group.equal = eq))),
    error = function(e) structure(list(message = conditionMessage(e)), class = "step_error"))
  environment(fit_step) <- globalenv()
  workers <- min(length(steps), boot_workers())
  fits <- if (workers > 1L) {
    cl <- parallel::makePSOCKcluster(workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::parLapply(cl, steps, fit_step, args = base_args, fitter = fitter)
  } else lapply(steps, fit_step, args = base_args, fitter = fitter)
  fits <- lapply(fits, function(f) if (inherits(f, "step_error"))
    list(error = friendly_fit_error(f$message, estimator, missing_method)) else f)
  fit_config <- fits$config; fit_metric <- fits$metric; fit_scalar <- fits$scalar; fit_strict <- fits$strict

  list(config = fit_config, metric = fit_metric, scalar = fit_scalar, strict = fit_strict,
       group_var = group_var, model = model, type = type, categorical = is_categorical)
}

# Invariance tables as shown on screen: fit indices without a leading zero, chi-square to two decimals
# (APA 7). The stored tables stay numeric for the exports.
inv_display_table <- function(tbl) {
  for (col in intersect(c("CFI", "TLI", "RMSEA", "SRMR", "\u0394CFI", "\u0394RMSEA"), names(tbl)))
    if (is.numeric(tbl[[col]])) tbl[[col]] <- num0(tbl[[col]], 3)
  for (col in intersect(c("ChiSq", "\u0394\u03c7\u00b2"), names(tbl)))
    if (is.numeric(tbl[[col]])) tbl[[col]] <- num(tbl[[col]], 2)
  names(tbl)[names(tbl) == "ChiSq"] <- "\u03c7\u00b2"
  for (col in intersect(c("AIC", "BIC"), names(tbl)))
    if (all(is.na(tbl[[col]]))) tbl[[col]] <- NULL else if (is.numeric(tbl[[col]])) tbl[[col]] <- num(tbl[[col]], 1)
  if ("Error" %in% names(tbl) && all(!nzchar(tbl$Error %||% ""))) tbl$Error <- NULL
  tbl
}

# Cut-offs for a change in fit between invariance steps. Cheung & Rensvold (2002): CFI may drop by .01;
# Chen (2007): RMSEA may rise by .015, SRMR by .030 for loadings and .015 for intercepts and residuals.
# With 10 or more groups Rutkowski & Svetina (2014) find -.02 and .03 suit the metric step (as
# summarised by Putnick & Bornstein, 2016); the usual values stay for the later steps.
inv_cuts <- function(n_groups, step = c("metric", "scalar")) {
  step <- match.arg(step)
  if (isTRUE(n_groups >= 10) && step == "metric") return(list(cfi = -.02, rmsea = .03, srmr = .030))
  list(cfi = -.01, rmsea = .015, srmr = if (step == "metric") .030 else .015)
}

# Configural check group by group: the CFA fitted in each group on its own (van de Schoot, Lugtig &
# Hox, 2012), with the loadings that are not significant there (the same loadings should be salient
# in every group; Hirschfeld & von Brachel, 2014, PARE, not in REFS: no Crossref record). One row per group.
configural_by_group <- function(model, df, group_var, ordinal_cols, estimator, missing_method,
                                alpha = .05) {
  groups <- sort(unique(stats::na.omit(df[[group_var]])))
  if (length(groups) < 2) return(NULL)
  rows <- lapply(groups, function(g) {
    sub <- df[!is.na(df[[group_var]]) & df[[group_var]] == g, , drop = FALSE]
    ord <- intersect(ordinal_cols %||% character(0), names(sub))
    fit <- tryCatch(suppressWarnings(lavaan::cfa(model, data = sub, estimator = estimator,
                      ordered = if (length(ord)) ord else NULL,
                      missing = if (length(ord) && missing_method %in% c("ml", "fiml")) "pairwise" else missing_method)),
                    error = function(e) NULL)
    if (!is_lav(fit) || !isTRUE(lavaan::lavInspect(fit, "converged")))
      return(data.frame(Group = as.character(g), n = nrow(sub), CFI = NA_real_, RMSEA = NA_real_,
                        SRMR = NA_real_, `Non-significant loadings` = "Model did not converge",
                        check.names = FALSE, stringsAsFactors = FALSE))
    fi <- get_fit_indices(fit)
    pe <- lavaan::parameterEstimates(fit)
    ld <- pe[pe$op == "=~" & !is.na(pe$pvalue), ]
    weak <- ld[ld$pvalue >= alpha, ]
    data.frame(Group = as.character(g), n = lavaan::lavInspect(fit, "nobs"),
               CFI = round(fi$cfi, 3), RMSEA = round(fi$rmsea, 3), SRMR = round(fi$srmr, 3),
               `Non-significant loadings` = if (nrow(weak)) paste(sprintf("%s on %s", weak$rhs, weak$lhs), collapse = ", ") else "None",
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

explain_configural_by_group <- function(tbl) {
  if (is.null(tbl) || !nrow(tbl)) return(list())
  failed <- tbl$Group[is.na(tbl$CFI)]
  weak   <- tbl$Group[!is.na(tbl$CFI) & tbl$`Non-significant loadings` != "None"]
  poor   <- tbl$Group[!is.na(tbl$CFI) & (tbl$CFI < .90 | tbl$RMSEA > .10)]
  fits <- paste(sprintf("%s: CFI = %s, RMSEA = %s", tbl$Group[!is.na(tbl$CFI)],
                        num0(tbl$CFI[!is.na(tbl$CFI)], 3), num0(tbl$RMSEA[!is.na(tbl$CFI)], 3)), collapse = "; ")
  if (!length(c(failed, weak, poor)))
    return(list(finding("good", "The model holds in each group on its own",
      paste0(fits, ". Every loading is significant in every group."), refs = "vandeschoot_2012")))
  list(finding("attention", "The model does not hold equally well in every group",
    paste0(fits, ".",
           if (length(failed)) sprintf(" Did not converge in %s.", paste(failed, collapse = ", ")) else "",
           if (length(poor)) sprintf(" Poor fit (CFI below .90 or RMSEA above .10) in %s.", paste(poor, collapse = ", ")) else "",
           if (length(weak)) sprintf(" Loadings that are not significant in %s (see the table).", paste(weak, collapse = ", ")) else ""),
    "Configural invariance assumes the same items mark the same factors in every group. Look at the groups named before reading the later steps.",
    refs = "vandeschoot_2012"))
}

# The decision rule shown above the invariance results.
inv_criteria_note <- function(inv) {
  g <- tryCatch(lavaan::lavInspect(inv$fits$Configural %||% inv$fits[[1]], "ngroups"), error = function(e) 2)
  m <- inv_cuts(g, "metric")
  finding_list(list(finding("info",
    sprintf("A step is rejected when CFI drops by more than %s or RMSEA rises by more than %s%s",
            num0(abs(m$cfi), 2), num0(m$rmsea, 3), if (g >= 10) " at the metric step (ten or more groups); .01 and .015 after it" else ""),
    paste0("The change in SRMR (.030 for loadings, .015 for intercepts) is shown alongside. The \u0394\u03c7\u00b2 test is reported but not used for the decision: it rejects small differences in large samples.",
           if (isTRUE(inv$categorical)) " These cut-offs come from simulations with maximum likelihood; how they behave with WLSMV is less well studied." else ""),
    refs = c("cheung", "chen", if (g >= 10) "rutkowski_svetina", "putnick_bornstein"))))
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
      return(data.frame(Model = nm, CFI = NA_real_, TLI = NA_real_, RMSEA = NA_real_, `RMSEA 90% CI` = "\u2014",
                        SRMR = NA_real_, ChiSq = NA_real_, df = NA_real_, p = "—",
                        AIC = NA_real_, BIC = NA_real_, Status = "FAILED", Error = substr(err_msg, 1, 80),
                        stringsAsFactors = FALSE, check.names = FALSE))
    }
    fi <- get_fit_indices(f)
    data.frame(
      Model  = nm, CFI = round(fi$cfi, 3), TLI = round(fi$tli, 3),
      RMSEA  = round(fi$rmsea, 3), `RMSEA 90% CI` = if (!is.na(fi$rmsea_lower %||% NA)) ci(fi$rmsea_lower, fi$rmsea_upper, 3, TRUE) else "\u2014",
      SRMR = round(fi$srmr, 3),
      ChiSq  = round(fi$chisq, 3), df   = as.integer(fi$df),
      p      = apa_p(fi$pvalue),
      # AIC and BIC (van de Schoot et al., 2012, Table 1); lavaan gives none for WLSMV or ULSMV.
      AIC    = round(fi$aic %||% NA_real_, 1), BIC = round(fi$bic %||% NA_real_, 1),
      Status = evaluate_fit(fi), Error = "",
      stringsAsFactors = FALSE, check.names = FALSE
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
        "ΔSRMR" = NA_real_, "SRMR" = "—",
        "Overall" = "Cannot compute", check.names = FALSE,
        stringsAsFactors = FALSE
      ))
    }

    lrt    <- tryCatch(lavaan::lavTestLRT(f1, f2), error = function(e) NULL)
    fi1    <- get_fit_indices(f1); fi2 <- get_fit_indices(f2)
    if (!fi1$converged || !fi2$converged) {
      reason <- paste(if (!fi1$converged) pr[1] else pr[2], "model did not converge")
      return(data.frame(
        Comparison = label,
        "Δχ²" = NA_real_, "Δdf" = NA_integer_,
        "p(Δχ²)" = reason, "χ² verdict" = "—",
        "ΔCFI" = NA_real_,   "CFI verdict" = "—",
        "ΔRMSEA" = NA_real_, "RMSEA verdict" = "—",
        "ΔSRMR" = NA_real_, "SRMR" = "—",
        "Overall" = "Cannot compute", check.names = FALSE,
        stringsAsFactors = FALSE
      ))
    }
    dcfi   <- round(fi2$cfi   - fi1$cfi,   3)
    drmsea <- round(fi2$rmsea - fi1$rmsea, 3)
    dsrmr  <- if (!is.null(fi1$srmr) && !is.null(fi2$srmr)) round(fi2$srmr - fi1$srmr, 3) else NA_real_
    cuts   <- inv_cuts(tryCatch(lavaan::lavInspect(f2, "ngroups"), error = function(e) 2), if (pr[2] == "Metric") "metric" else "scalar")

    if (!is.null(lrt) && nrow(lrt) >= 2) {
      dchisq <- round(lrt[["Chisq diff"]][2], 3)
      ddf    <- as.integer(lrt[["Df diff"]][2])
      p_val  <- lrt[["Pr(>Chisq)"]][2]
    } else { dchisq <- NA_real_; ddf <- NA_integer_; p_val <- NA_real_ }

    chi_verdict  <- if (is.na(p_val))  "—"
                    else if (p_val < .05) sprintf("FAIL p = %s (N-sensitive)", apa_p(p_val))
                    else sprintf("PASS p = %s", apa_p(p_val))
    # ΔCFI: reject if CFI drops by more than .01 (Cheung & Rensvold 2002). A rise is
    # not evidence against invariance.
    cfi_verdict  <- if (is.na(dcfi))   "—"
                    else if (dcfi < cuts$cfi) sprintf("FAIL ΔCFI = %s (below %s)", num0(dcfi, 3), num0(cuts$cfi, 2))
                    else sprintf("PASS ΔCFI = %s (not below %s)", num0(dcfi, 3), num0(cuts$cfi, 2))
    # ΔRMSEA: reject if ΔRMSEA > .015 (Chen 2007)
    rmsea_verdict <- if (is.na(drmsea)) "—"
                     else if (drmsea > cuts$rmsea) sprintf("FAIL ΔRMSEA = %s (>%s)", num0(drmsea, 3), num0(cuts$rmsea, 3))
                     else sprintf("PASS ΔRMSEA = %s (≤%s)", num0(drmsea, 3), num0(cuts$rmsea, 3))
    # ΔSRMR (Chen, 2007): reported alongside; the decision rests on CFI and RMSEA as before.
    srmr_verdict <- if (is.na(dsrmr)) "—"
                    else if (dsrmr > cuts$srmr) sprintf("Above %s", num0(cuts$srmr, 3)) else sprintf("Within %s", num0(cuts$srmr, 3))

    cfi_fail   <- !is.na(dcfi)   && dcfi        < cuts$cfi
    rmsea_fail <- !is.na(drmsea) && drmsea      > cuts$rmsea
    overall    <- if (cfi_fail || rmsea_fail) "Constraints NOT supported" else "Constraints supported"

    data.frame(
      Comparison = label,
      "Δχ²" = dchisq, "Δdf" = ddf,
      "p(Δχ²)" = apa_p(p_val), "χ² verdict" = chi_verdict,
      "ΔCFI" = dcfi,     "CFI verdict" = cfi_verdict,
      "ΔRMSEA" = drmsea, "RMSEA verdict" = rmsea_verdict,
      "ΔSRMR" = dsrmr, "SRMR" = srmr_verdict,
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

    # Primary criterion: ΔCFI < -.01 (Cheung & Rensvold, 2002)
    # Secondary criterion: ΔRMSEA > .015 (Chen, 2007)
    # Verdict is NOT based on Δχ² p-value — shown informational only
    # The verdict columns carry the cut-offs used (which depend on the number of groups and the step).
    cfi_v <- if ("CFI verdict" %in% names(row)) row[["CFI verdict"]] else ""
    rmsea_v <- if ("RMSEA verdict" %in% names(row)) row[["RMSEA verdict"]] else ""
    cfi_fail   <- grepl("^FAIL", cfi_v %||% "") || (!nzchar(cfi_v %||% "") && !is.na(dcfi) && dcfi < -.01)
    rmsea_fail <- grepl("^FAIL", rmsea_v %||% "") || (!nzchar(rmsea_v %||% "") && !is.na(drmsea) && drmsea > .015)
    cut_of <- function(v, default) { m <- regmatches(v, regexpr("(below|>|≤|not below) [−-]?\\.[0-9]+", v)); if (length(m)) sub("^(not below|below|>|≤) ", "", m) else default }

    reason_parts <- character(0)
    if (!is.na(dcfi))
      reason_parts <- c(reason_parts,
        sprintf("ΔCFI = %s (%s threshold) → %s", num0(dcfi, 3), cut_of(cfi_v, "−.01"), if (cfi_fail) "REJECT" else "PASS"))
    if (!is.na(drmsea))
      reason_parts <- c(reason_parts,
        sprintf("ΔRMSEA = %s (%s threshold) → %s", num0(drmsea, 3), cut_of(rmsea_v, ".015"), if (rmsea_fail) "REJECT" else "PASS"))

    p_col <- if ("p(Δχ²)" %in% names(row)) row[["p(Δχ²)"]] else row[["p_dChiSq"]]
    p_text <- trimws(p_col %||% "")
    chi_note <- if (grepl("^[<>]?\\s*[0-9]*\\.?[0-9]+$", p_text))
      sprintf("[Δχ²: p %s — informational only, N-sensitive, not used for verdict]",
              if (grepl("^[<>]", p_text)) p_text else paste("=", p_text))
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
    "\n\nDecision criteria: a CFI drop of more than .01 (ΔCFI < −.01) or ΔRMSEA > .015 indicates the more constrained model ",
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

  per_path <- tryCatch(compare_paths_across_groups(fit_free, sem_model, df, group_var, ord, estimator, missing_method),
                       error = function(e) NULL)
  list(fit_free = fit_free, fit_constrained = fit_constrained,
       lrt = lrt, params = params, group_var = group_var, per_path = per_path)
}

# Each structural path tested for equality across groups on its own: the model with only that path
# constrained equal (every other path free, loadings equal) against the model with all paths free.
# A likelihood-ratio test with G - 1 df; Holm-adjusted across paths.
compare_paths_across_groups <- function(fit_free, sem_model, df, group_var, ord, estimator, missing_method) {
  pt <- lavaan::parTable(fit_free)
  paths <- unique(paste0(pt$lhs[pt$op == "~"], "~", pt$rhs[pt$op == "~"]))
  if (!length(paths)) return(NULL)
  groups <- lavaan::lavInspect(fit_free, "group.label")
  std <- lavaan::standardizedSolution(fit_free)
  rows <- lapply(paths, function(path) {
    fit_p <- tryCatch(suppressWarnings(lavaan::sem(sem_model, data = df, group = group_var, estimator = estimator, ordered = ord,
                                                    missing = missing_method, group.equal = c("loadings", "regressions"),
                                                    group.partial = setdiff(paths, path))), error = function(e) NULL)
    lrt <- if (!is.null(fit_p)) tryCatch(lavaan::lavTestLRT(fit_free, fit_p), error = function(e) NULL) else NULL
    parts <- strsplit(path, "~", fixed = TRUE)[[1]]
    b <- std[std$op == "~" & std$lhs == parts[1] & std$rhs == parts[2], ]
    row <- data.frame(Path = sprintf("%s \u2192 %s", parts[2], parts[1]), stringsAsFactors = FALSE, check.names = FALSE)
    for (g in seq_along(groups)) row[[paste0("\u03b2 (", groups[g], ")")]] <- b$est.std[b$group == g][1]
    row$ChiSq <- if (!is.null(lrt)) utils::tail(lrt[["Chisq diff"]], 1) else NA_real_
    row$df <- if (!is.null(lrt)) utils::tail(lrt[["Df diff"]], 1) else NA_real_
    row$p <- if (!is.null(lrt)) utils::tail(lrt[["Pr(>Chisq)"]], 1) else NA_real_
    row
  })
  out <- do.call(rbind, rows)
  out$p_holm <- stats::p.adjust(out$p, "holm")
  out
}

explain_path_comparison <- function(pp) {
  differ <- pp[!is.na(pp$p_holm) & pp$p_holm < .05, ]
  list(finding(if (nrow(differ)) "ok" else "info",
    if (nrow(differ)) paste0("Differs across groups: ", paste(sprintf("%s, \u0394\u03c7\u00b2(%d) = %s, Holm-adjusted %s", differ$Path, as.integer(differ$df), num(differ$ChiSq), vapply(differ$p_holm, pval, "")), collapse = "; "))
    else sprintf("No path differs clearly across groups (all %d Holm-adjusted p \u2265 .05)", nrow(pp)),
    "Each path is tested with the others free, so the tests do not depend on each other's constraints.",
    plain = if (nrow(differ)) "These relations are stronger or weaker in some groups." else "The relations look the same in every group."))
}

explain_latent_means <- function(lm) {
  clear <- lm[!is.na(lm$p) & lm$p < .05, ]
  list(finding(if (nrow(clear)) "ok" else "info",
    if (nrow(clear)) paste0("Latent mean differences: ", paste(sprintf("%s, %s: d = %s, %s", clear$Factor, clear$Comparison, num(clear$d, 2), vapply(clear$p, pval, "")), collapse = "; "))
    else "No latent mean differs clearly between groups",
    "From the scalar-invariant model; d is the difference in units of the first group's latent SD.",
    plain = "Whether groups differ on the constructs themselves, free of measurement differences."))
}

# Latent means of every group against the first (fixed at 0), from the scalar-invariant model:
# the comparison is meaningful only if (partial) scalar invariance holds. The standardised
# difference divides by the latent SD in the first group. In a structural model only exogenous
# factors have means; the others have intercepts and are left out.
compare_latent_means <- function(scalar_fit) {
  if (!inherits(scalar_fit, "lavaan")) return(NULL)
  pe <- lavaan::parameterEstimates(scalar_fit)
  lvs <- lavaan::lavNames(scalar_fit, "lv.x")
  if (!length(lvs)) lvs <- lavaan::lavNames(scalar_fit, "lv")
  groups <- lavaan::lavInspect(scalar_fit, "group.label")
  if (length(groups) < 2) return(NULL)
  rows <- list()
  for (f in lvs) {
    ref_var <- pe$est[pe$op == "~~" & pe$lhs == f & pe$rhs == f & pe$group == 1][1]
    for (g in 2:length(groups)) {
      m <- pe[pe$op == "~1" & pe$lhs == f & pe$group == g, ][1, ]
      rows[[length(rows) + 1]] <- data.frame(Factor = f, Comparison = sprintf("%s vs %s", groups[g], groups[1]),
        Difference = m$est, SE = m$se, z = m$z, p = m$pvalue, d = m$est / sqrt(ref_var), stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, rows)
}

# ── Dimensionality / model comparison ─────────────────────────────────────────
# Compares 4 competing structures for one construct's items:
#   Unidimensional  — one general factor, all items
#   Correlated      — oblique multidimensional (sub-factors allowed to covary freely)
#   SecondOrder     — sub-factors load onto a single higher-order factor
#   Bifactor        — general factor + orthogonal group factors, every item loads on both
#
# subfactor_items: named list, e.g. list(SF1 = c("i1","i2"), SF2 = c("i3","i4"))

build_dimensionality_models <- function(subfactor_items, general_name = "General",
                                         higher_name = "Higher") {
  general_name <- lavaan_safe_name(general_name)
  higher_name <- lavaan_safe_name(higher_name)
  safe_sf_names <- lavaan_safe_name(names(subfactor_items))
  names(subfactor_items) <- safe_sf_names
  sf_names  <- names(subfactor_items)
  all_items <- lavaan_safe_name(unique(unlist(subfactor_items, use.names = FALSE)))

  uni <- paste0(general_name, " =~ ", paste(all_items, collapse = " + "))

  multi_lines <- mapply(function(nm, items) paste0(nm, " =~ ", paste(items, collapse = " + ")),
                         sf_names, subfactor_items, SIMPLIFY = TRUE)
  multi <- paste(multi_lines, collapse = "\n")

  second_order <- paste(c(multi_lines,
                          paste0(higher_name, " =~ ", paste(sf_names, collapse = " + "))),
                        collapse = "\n")

  bifactor_lines <- c(paste0(general_name, " =~ ", paste(all_items, collapse = " + ")),
                      multi_lines)
  orth_pairs <- utils::combn(c(general_name, sf_names), 2, simplify = FALSE)
  orth_lines <- sapply(orth_pairs, function(pr) paste0(pr[1], " ~~ 0*", pr[2]))
  bifactor <- paste(c(bifactor_lines, orth_lines), collapse = "\n")

  list(Unidimensional = uni, Correlated = multi,
       SecondOrder = second_order, Bifactor = bifactor)
}

# Check the 'independent cluster basis' assumption required for bifactor/second-order
# comparisons: no item may belong to more than one selected sub-factor.
check_dimensionality_item_overlap <- function(subfactor_items) {
  tab <- table(unlist(subfactor_items, use.names = FALSE))
  names(tab)[tab > 1]
}

get_dimensionality_fit_table <- function(fits) {
  rows <- lapply(names(fits), function(nm) {
    f    <- fits[[nm]]
    # lavaan still returns fit indices for an unidentified second-order factor; they are
    # not interpretable, so they are not shown.
    if (nm == "SecondOrder" && second_order_unidentified(f))
      return(data.frame(Model = nm, CFI = NA_real_, TLI = NA_real_, RMSEA = NA_real_, SRMR = NA_real_,
                        ChiSq = NA_real_, df = NA_integer_, p = "—", AIC = "—", BIC = "—",
                        npar = NA_real_, Status = "NOT IDENTIFIED", stringsAsFactors = FALSE))
    fi   <- get_fit_indices(f)
    npar <- tryCatch(unname(lavaan::fitMeasures(f, "npar")), error = function(e) NA_real_)
    aic  <- tryCatch(unname(lavaan::fitMeasures(f, "aic")),  error = function(e) NA_real_)
    bic  <- tryCatch(unname(lavaan::fitMeasures(f, "bic")),  error = function(e) NA_real_)
    data.frame(
      Model = nm,
      CFI = round(fi$cfi, 3), TLI = round(fi$tli, 3),
      RMSEA = round(fi$rmsea, 3), SRMR = round(fi$srmr, 3),
      ChiSq = round(fi$chisq, 2), df = as.integer(fi$df), p = apa_p(fi$pvalue),
      AIC = if (is.na(aic)) "—" else round(aic, 1),
      BIC = if (is.na(bic)) "—" else round(bic, 1),
      npar = npar, Status = evaluate_fit(fi),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Only the pairs below are validly nested (see build_dimensionality_models):
#  - Unidimensional is Correlated with all inter-factor correlations fixed to 1
#  - Unidimensional is Bifactor  with all group-factor loadings fixed to 0
#  - SecondOrder    is Correlated with inter-factor covariances constrained
#    proportional through a single higher-order factor
#  - SecondOrder    is Bifactor with each group factor's general and specific loadings
#    constrained proportional (Schmid-Leiman; Yung, Thissen, & McLeod, 1999,
#    doi:10.1007/BF02294531; Chen, West, & Sousa, 2006)
# Bifactor vs Correlated is NOT nested (orthogonality vs free covariance), so no
# chi-square difference test is reported for that pair — compare via AIC/BIC/CFI/RMSEA.
#
# Two cases produce a row that says "not testable" instead of a statistic:
#  - With exactly three sub-factors, SecondOrder and Correlated are equivalent models
#    (0 df difference).
#  - With only two sub-factors the second-order factor is not identified, so lavaan's df
#    for that model, and any difference test built on it, cannot be trusted.

# TRUE when a higher-order factor in this fit has fewer than three first-order indicators.
second_order_unidentified <- function(fit) {
  pt <- lavaan::parTable(fit)
  load_rows <- pt[pt$op == "=~", ]
  by_factor <- split(load_rows$rhs, load_rows$lhs)
  any(vapply(by_factor, function(rhs) all(rhs %in% names(by_factor)) && length(rhs) < 3, logical(1)))
}

run_dimensionality_lrt <- function(fits) {
  label_pairs <- list(
    "Unidimensional vs. Correlated (oblique)" = c("Unidimensional", "Correlated"),
    "Unidimensional vs. Second-order"         = c("Unidimensional", "SecondOrder"),
    "Second-order vs. Correlated (oblique)"   = c("SecondOrder",    "Correlated"),
    "Unidimensional vs. Bifactor"             = c("Unidimensional", "Bifactor"),
    "Second-order vs. Bifactor"               = c("SecondOrder",    "Bifactor")
  )
  lrt_row <- function(lbl, verdict, dchisq = NA_real_, ddf = NA_integer_, p = "—") {
    data.frame(Comparison = lbl, "Δχ²" = dchisq, "Δdf" = ddf, p = p, Verdict = verdict,
               check.names = FALSE, stringsAsFactors = FALSE)
  }
  so_unidentified <- "SecondOrder" %in% names(fits) && second_order_unidentified(fits[["SecondOrder"]])
  fm <- function(f, name) tryCatch(unname(lavaan::fitMeasures(f, name)), error = function(e) NA_real_)

  rows <- lapply(names(label_pairs), function(lbl) {
    pr <- label_pairs[[lbl]]
    if (!all(pr %in% names(fits))) return(NULL)
    stuck <- pr[!vapply(fits[pr], lavaan::lavInspect, logical(1), "converged")]
    if (length(stuck))
      return(lrt_row(lbl, paste("Not testable:", paste(stuck, collapse = " and "), "did not converge")))
    if (so_unidentified && "SecondOrder" %in% pr)
      return(lrt_row(lbl, "Not testable: a second-order factor with only two sub-factors is not identified"))
    f1 <- fits[[pr[1]]]; f2 <- fits[[pr[2]]]
    if (isTRUE(fm(f1, "df") == fm(f2, "df"))) {
      same_fit <- isTRUE(abs(fm(f1, "chisq") - fm(f2, "chisq")) < 0.01)
      return(lrt_row(lbl, ddf = 0L, verdict =
        if (same_fit) "Equivalent models (0 df difference, identical fit): not testable"
        else "Same df but different fit: not testable (check convergence and negative variances)"))
    }
    lrt <- tryCatch(lavaan::lavTestLRT(f1, f2), error = function(e) NULL)
    if (is.null(lrt) || nrow(lrt) < 2)
      return(lrt_row(lbl, "Could not compute (check model convergence)"))
    dchisq <- round(lrt[["Chisq diff"]][2], 2)
    ddf    <- as.integer(lrt[["Df diff"]][2])
    pval   <- lrt[["Pr(>Chisq)"]][2]
    verdict <- if (is.na(pval)) "—"
               else if (pval < .05) sprintf("More complex model fits significantly better (p %s)",
                                            if (pval < .001) "< .001" else paste("=", apa_p(pval)))
               else "No significant improvement — simpler model preferred (parsimony)"
    lrt_row(lbl, verdict, dchisq, ddf, apa_p(pval))
  })
  do.call(rbind, Filter(Negate(is.null), rows))
}

# ECV (Explained Common Variance): proportion of common variance attributable to the
# general factor, overall and per subscale (Rodriguez, Reise, & Haviland, 2016).
compute_ecv <- function(bifactor_fit, general_name, subfactor_items) {
  if (inherits(bifactor_fit, "lavaan") && !lavaan::lavInspect(bifactor_fit, "converged"))
    return(list(error = "The bifactor model did not converge, so ECV is not reported."))
  ld <- get_factor_loadings(bifactor_fit)
  if (is.null(ld)) return(list(error = "No loadings available."))

  gen <- ld[ld$Factor == general_name, ]
  spec_total <- 0
  per_sub <- lapply(names(subfactor_items), function(sf) {
    items <- subfactor_items[[sf]]
    g_s   <- gen[gen$Item %in% items, ]
    s_s   <- ld[ld$Factor == sf & ld$Item %in% items, ]
    num_s <- sum(g_s$Beta^2, na.rm = TRUE)
    spc_s <- sum(s_s$Beta^2, na.rm = TRUE)
    spec_total <<- spec_total + spc_s
    den_s <- num_s + spc_s
    data.frame(Factor = sf, ECV = if (den_s > 0) round(num_s / den_s, 3) else NA_real_,
               General_Var = round(num_s, 3), Specific_Var = round(spc_s, 3),
               stringsAsFactors = FALSE)
  })
  per_sub_df  <- do.call(rbind, per_sub)
  overall_num <- sum(gen$Beta^2, na.rm = TRUE)
  overall_den <- overall_num + spec_total
  list(overall = if (overall_den > 0) round(overall_num / overall_den, 3) else NA_real_,
       by_subscale = per_sub_df)
}

# PUC (Percentage of Uncontaminated Correlations): proportion of item-pair correlations
# reflecting only one common factor. High PUC (>~.70-.80) means ECV can be trusted as an
# indicator of (essential) unidimensionality (Rodriguez, Reise, & Haviland, 2016).
compute_puc <- function(subfactor_items) {
  sizes <- sapply(subfactor_items, length)
  p     <- sum(sizes)
  total_pairs  <- choose(p, 2)
  within_pairs <- sum(choose(sizes, 2))
  if (total_pairs == 0) return(NA_real_)
  round(1 - within_pairs / total_pairs, 3)
}

# Structured verdict (not prose) — app.R renders the narrative + citations from this.
interpret_dimensionality <- function(fit_table, lrt_table, ecv_overall, puc, omega_h) {
  get_row <- function(nm) fit_table[fit_table$Model == nm, ]
  uni <- get_row("Unidimensional"); cor <- get_row("Correlated")

  dcfi_multi <- if (nrow(uni) == 1 && nrow(cor) == 1) round(cor$CFI - uni$CFI, 3) else NA_real_

  lrt_sig <- {
    row <- lrt_table[grepl("^Unidimensional vs\\. Correlated", lrt_table$Comparison), ]
    if (nrow(row) == 1) {
      p_num <- suppressWarnings(as.numeric(gsub("[<]", "", row$p)))
      if (is.na(p_num)) NA else p_num < .05
    } else NA
  }

  # A CFI gain of .01 or less settles it; otherwise the difference test is needed, and
  # without one the answer is "inconclusive", not "unidimensional".
  multi_meaningfully_better <- if (!is.na(dcfi_multi) && dcfi_multi <= .01) FALSE
    else if (is.na(dcfi_multi)) NA
    else lrt_sig
  essentially_unidim <- !is.na(ecv_overall) && ecv_overall >= .70 && !is.na(puc) && puc >= .70

  verdict <- if (!isTRUE(multi_meaningfully_better) && !is.na(multi_meaningfully_better)) "unidimensional"
             else if (is.na(multi_meaningfully_better)) "inconclusive"
             else if (essentially_unidim) "essentially_unidimensional"
             else "multidimensional"

  list(verdict = verdict, dcfi_multi = dcfi_multi,
       multi_meaningfully_better = multi_meaningfully_better,
       essentially_unidim = essentially_unidim)
}

# ── Dimensionality comparison export ──────────────────────────────────────────

generate_dimensionality_output_dir <- function(dim_compare, diagram_settings = list(),
                                                variable_labels = NULL) {
  # tempfile() (not a hand-rolled Sys.time() name) so two exports firing within
  # the same wall-clock second never collide on the same directory - see the
  # identical comment in generate_cfa_output_dir().
  tmp <- tempfile("dimcompare_")
  dir.create(tmp, showWarnings = FALSE)

  write.csv(dim_compare$fit_table, file.path(tmp, "01_fit_comparison.csv"), row.names = FALSE)
  if (!is.null(dim_compare$lrt_table))
    write.csv(dim_compare$lrt_table, file.path(tmp, "02_nested_chisq_tests.csv"), row.names = FALSE)
  if (!is.null(dim_compare$ecv_result) && is.null(dim_compare$ecv_result$error)) {
    overall_row <- data.frame(Factor = "OVERALL", ECV = dim_compare$ecv_result$overall,
                              General_Var = NA, Specific_Var = NA, stringsAsFactors = FALSE)
    write.csv(rbind(overall_row, dim_compare$ecv_result$by_subscale),
              file.path(tmp, "03_ecv_bifactor_indices.csv"), row.names = FALSE)
  }
  if (!is.null(dim_compare$puc) && !is.na(dim_compare$puc))
    writeLines(sprintf("PUC (Percentage of Uncontaminated Correlations) = %.3f", dim_compare$puc),
               file.path(tmp, "04_puc.txt"))
  if (!is.null(dim_compare$omega_tbl) && is.data.frame(dim_compare$omega_tbl))
    write.csv(dim_compare$omega_tbl, file.path(tmp, "05_omega_reliability.csv"), row.names = FALSE)
  # A CSV cannot carry the table's explanatory note (scale of the estimates, what each row
  # means, why anything is blank), and a failed computation must not just vanish.
  omega_note <- if (is.data.frame(dim_compare$omega_tbl)) attr(dim_compare$omega_tbl, "note")
                else if (!is.null(dim_compare$omega_tbl$error))
                  paste("Reliability could not be computed:", dim_compare$omega_tbl$error)
  if (!is.null(omega_note))
    writeLines(omega_note, file.path(tmp, "05_omega_reliability_notes.txt"))

  for (nm in names(dim_compare$models))
    writeLines(dim_compare$models[[nm]], file.path(tmp, sprintf("model_syntax_%s.txt", nm)))

  for (nm in names(dim_compare$fits)) {
    f <- dim_compare$fits[[nm]]
    tryCatch({
      grDevices::png(file.path(tmp, sprintf("diagram_%s.png", nm)), width = 1600, height = 1100, res = 130)
      draw_sem_diagram(f, diagram_settings, variable_labels)
      grDevices::dev.off()
    }, error = function(e) try(grDevices::dev.off(), silent = TRUE))
    tryCatch(
      writeLines(capture.output(lavaan::summary(f, fit.measures = TRUE, standardized = TRUE)),
                 file.path(tmp, sprintf("lavaan_summary_%s.txt", nm))),
      error = function(e) NULL
    )
  }

  readme <- c(
    "SEMpathy — Dimensionality / Model Comparison Export",
    paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    "",
    "Models compared: Unidimensional, Correlated (oblique multidimensional), Second-order, Bifactor.",
    "01_fit_comparison.csv        — CFI/TLI/RMSEA/SRMR/chi-square/AIC/BIC per model.",
    "                                AIC/BIC only available for ML/MLR estimation.",
    "02_nested_chisq_tests.csv    — Valid nested chi-square difference tests only:",
    "                                Uni vs Correlated, Uni vs Second-order,",
    "                                Second-order vs Correlated, Uni vs Bifactor,",
    "                                Second-order vs Bifactor (the second-order model is a",
    "                                proportionality-constrained bifactor model).",
    "                                Bifactor vs Correlated is NOT nested —",
    "                                compare via AIC/BIC/fit indices instead.",
    "                                With 3 sub-factors, Second-order and Correlated are",
    "                                equivalent (0 df difference) and cannot be tested.",
    "                                With 2 sub-factors, the second-order factor is not",
    "                                identified, so no test involving it is reported.",
    "03_ecv_bifactor_indices.csv  — Explained Common Variance, overall and per subscale.",
    "04_puc.txt                   — Percentage of Uncontaminated Correlations.",
    "05_omega_reliability.csv     — Alpha/omega for the bifactor model. General row: omega_H",
    "                                (omega_h column) and total omega (omega_t). Subscale rows:",
    "                                omega_HS (omega_h) and subscale omega_s (omega_t), from",
    "                                standardized loadings. Ordinal items: latent-response scale.",
    "05_omega_reliability_notes.txt — Notes on the table above, including why any value is blank.",
    "model_syntax_*.txt           — lavaan syntax for each fitted model.",
    "diagram_*.png / lavaan_summary_*.txt — path diagram and full lavaan output per model.",
    "",
    "Key references: Rodriguez, Reise, & Haviland (2016) doi:10.1037/met0000045;",
    "Chen, West, & Sousa (2006) doi:10.1207/s15327906mbr4102_5;",
    "Yung, Thissen, & McLeod (1999) doi:10.1007/BF02294531;",
    "Reise, Bonifay, & Haviland (2013) doi:10.1080/00223891.2012.725437;",
    "Bonifay, Lane, & Reise (2017) doi:10.1177/2167702616657069."
  )
  writeLines(readme, file.path(tmp, "README.txt"))

  tmp
}

# ── R replication script ───────────────────────────────────────────────────────
# Builds a runnable, standalone .R script that reproduces whichever analyses were
# actually performed in this session, in the order they'd naturally be run.
# Sections are included only when the corresponding rv$ field is populated.
# `rv` may be either the live reactiveValues object (read inside a reactive
# context, e.g. a downloadHandler) or a plain list snapshot — both support `$`.

generate_replication_script <- function(rv) {
  L <- character(0)
  add <- function(...) L <<- c(L, ...)
  blank <- function() add("")

  r_vec <- function(x) {
    if (length(x) == 0) return("character(0)")
    paste(deparse(x, width.cutoff = 500L), collapse = " ")
  }
  r_quote_syntax <- function(s) {
    s <- gsub("'", "\\\\'", s %||% "")
    paste0("'\n", s, "\n'")
  }

  add(
    "# ══════════════════════════════════════════════════════════════════════",
    "# SEMpathy — Replication Script",
    paste0("# Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    paste0("# Cite SEMpathy as: ", sempathy_citation()),
    "#",
    "# Reproduces the analyses run in this SEMpathy session, in order. Some",
    "# transient options that aren't retained between button clicks (e.g. exact",
    "# bootstrap N, LMS quadrature nodes) are shown at their SEMpathy defaults —",
    "# adjust them below if you changed them from the defaults during your session.",
    "# ══════════════════════════════════════════════════════════════════════",
    ""
  )

  add("library(lavaan)")
  if (!is.null(rv$modsem_result) || !is.null(rv$multipath_result)) add("library(modsem)")
  add("library(psych)", "library(semTools)")
  if (!is.null(rv$normality_result)) add('if (requireNamespace("nortest", quietly = TRUE)) library(nortest)')
  blank()

  add(
    "# ── 1. Load data ─────────────────────────────────────────────────────────",
    '# df <- read.csv("your_data.csv", check.names = FALSE)             # if CSV',
    '# df <- read.csv2("your_data.csv", check.names = FALSE)            # if semicolons and decimal commas',
    '#   "invalid UTF-8" in the next step? Add fileEncoding = "windows-1252" (Excel\'s usual CSV on Windows).',
    '# df <- as.data.frame(readxl::read_excel("your_data.xlsx"))        # if Excel',
    "",
    "# Rename the columns to the short IDs SEMpathy used (its own import function).",
    paste("sanitize_sem_data_names <-", paste(deparse(sanitize_sem_data_names), collapse = "\n")),
    "df <- sanitize_sem_data_names(df)$df",
    ""
  )

  ordinal_cols <- rv$ordinal_cols %||% character(0)
  if (length(ordinal_cols) > 0) {
    add(sprintf("ordinal_cols <- %s", r_vec(ordinal_cols)), "")
  } else {
    add("ordinal_cols <- NULL", "")
  }

  if (length(rv$reversed_items %||% character(0)) > 0) {
    ranges <- rv$reverse_ranges[intersect(rv$reversed_items, names(rv$reverse_ranges))]
    unconfirmed <- setdiff(rv$reversed_items, names(ranges))
    add("# ── 2. Reverse-code items ────────────────────────────────────────────────")
    if (length(ranges)) {
      add("# new = lowest answer option + highest answer option - old, on the confirmed response scale",
          sprintf('df[["%s"]] <- %s - df[["%s"]]', names(ranges),
                  vapply(ranges, function(r) format(sum(r)), character(1)), names(ranges)))
    }
    # Sessions saved before response scales were confirmed used the observed range.
    if (length(unconfirmed)) {
      add("reverse_item <- function(x) { mn <- min(x, na.rm = TRUE); mx <- max(x, na.rm = TRUE); mn + mx - x }",
          sprintf("for (col in %s) df[[col]] <- reverse_item(df[[col]])", r_vec(unconfirmed)))
    }
    blank()
  }

  lv <- rv$latent_vars %||% list()
  if (length(lv) > 0) {
    add("# ── 3. Latent variable / scale definitions ──────────────────────────────",
        "latent_vars <- list(")
    lv_lines <- mapply(function(nm, items) sprintf("  `%s` = %s", nm, r_vec(items)),
                       names(lv), lv, SIMPLIFY = TRUE)
    add(paste(lv_lines, collapse = ",\n"), ")", "")
  }

  totals_added <- rv$totals_added %||% character(0)
  if (length(totals_added) > 0 && length(lv) > 0) {
    add("# ── 4. Scale totals ──────────────────────────────────────────────────────",
        "# Means use the items answered; a sum is missing if any item is missing.")
    for (nm in names(lv)) {
      for (suffix in c("mean", "sum")) {
        col <- lavaan_safe_name(paste0(nm, "_", suffix))
        if (col %in% totals_added)
          add(sprintf('df[["%s"]] <- %s(df[, %s]%s)', col, if (suffix == "mean") "rowMeans" else "rowSums",
                      r_vec(lv[[nm]]), if (suffix == "mean") ", na.rm = TRUE" else ""))
      }
    }
    blank()
  }

  if (!is.null(rv$efa_result)) {
    f <- rv$efa_result$fit
    cor_arg <- if (f$cor_type == "poly") ", cor = \"poly\"" else ""
    add(
      "# ── Exploratory factor analysis (psych) ─────────────────────────────────",
      sprintf("efa_items <- %s", r_vec(f$items)),
      if (isTRUE(rv$efa_result$half)) c("set.seed(2026)   # the same random half SEMpathy used",
        "efa_rows <- sort(sample.int(nrow(df), floor(nrow(df) / 2)))") else "efa_rows <- seq_len(nrow(df))",
      if (f$cor_type == "poly") "r_efa <- psych::polychoric(df[efa_rows, efa_items], correct = 0)$rho"
      else "r_efa <- cor(df[efa_rows, efa_items], use = \"pairwise.complete.obs\")",
      "psych::KMO(r_efa)                                         # factorability (Kaiser, 1974)",
      "psych::cortest.bartlett(r_efa, n = length(efa_rows))",
      sprintf("psych::fa.parallel(df[efa_rows, efa_items], fa = \"fa\", n.iter = 100%s)   # number of factors (Horn, 1965)", cor_arg),
      sprintf("psych::VSS(df[efa_rows, efa_items], n = 8%s)$map            # minimum average partial (Velicer, 1976)", cor_arg),
      sprintf("efa <- psych::fa(df[efa_rows, efa_items], nfactors = %d, rotate = \"%s\", fm = \"%s\"%s)",
              f$nfactors, f$rotation, f$fm, cor_arg),
      "print(efa$loadings, cutoff = 0)   # the full pattern matrix (Watkins, 2018)",
      "efa$rms                            # root mean square of the residual correlations")
    blank()
  }

  if (!is.null(rv$reliability_results) && length(lv) > 0) {
    add(
      "# ── 5. Reliability (Cronbach's alpha / McDonald's omega) ────────────────",
      "for (nm in names(latent_vars)) {",
      "  items <- latent_vars[[nm]]",
      "  cat(\"\\n---\", nm, \"---\\n\")",
      "  print(psych::alpha(df[, items], check.keys = FALSE))",
      "  if (length(items) >= 3) print(psych::omega(df[, items], nfactors = 1, flip = FALSE, plot = FALSE))",
      "}", ""
    )
  }

  if (!is.null(rv$desc_result) && is.data.frame(rv$desc_result) && nrow(rv$desc_result) > 0) {
    vars <- rv$desc_result$Variable
    add(
      "# ── 6. Descriptive statistics, correlations, and normality ──────────────",
      sprintf("desc_vars <- %s", r_vec(vars)),
      "print(psych::describe(df[, desc_vars]))",
      'print(cor(df[, desc_vars], method = "pearson",  use = "pairwise.complete.obs"))',
      'print(cor(df[, desc_vars], method = "spearman", use = "pairwise.complete.obs"))',
      "for (v in desc_vars) { cat(\"\\n---\", v, \"---\\n\"); print(shapiro.test(df[[v]])) }",
      ""
    )
  }

  estimator <- rv$estimator %||% "WLSMV"
  missing_m <- rv$missing_choice %||% "pairwise"

  if (!is.null(rv$cfa_model) && nzchar(trimws(rv$cfa_model)) && !is.null(rv$cfa_fit)) {
    add(
      "# ── 7. Confirmatory Factor Analysis (joint measurement model) ───────────",
      sprintf("cfa_model <- %s", r_quote_syntax(rv$cfa_model)),
      sprintf('cfa_fit <- lavaan::cfa(cfa_model, data = df, estimator = "%s",', estimator),
      sprintf('                       ordered = ordinal_cols, missing = "%s")', missing_m),
      "summary(cfa_fit, fit.measures = TRUE, standardized = TRUE)"
    )
    pt <- tryCatch(lavaan::parTable(rv$cfa_fit), error = function(e) NULL)
    load_rows <- if (!is.null(pt)) pt[pt$op == "=~", ]
    needs_own <- !is.null(pt) && (any(load_rows$rhs %in% load_rows$lhs) ||
                                    length(intersect(ordinal_cols, load_rows$rhs)) > 0)
    if (needs_own) {
      add("# semTools 0.5.8 cannot compute these for ordinal items or higher-order models,",
          "# so this is the function SEMpathy used:",
          paste("reliability_from_std <-", paste(deparse(reliability_from_std), collapse = "\n")),
          "print(reliability_from_std(cfa_fit))", "",
          if (length(intersect(ordinal_cols, load_rows$rhs)) > 0 && !any(load_rows$rhs %in% load_rows$lhs))
            c("# Categorical omega (Green & Yang, 2009) for each factor, as in MBESS::ci.reliability(type = \"categorical\"):",
              paste("categorical_omega <-", paste(deparse(categorical_omega), collapse = "\n")),
              "print(sapply(unique(lavaan::parTable(cfa_fit)$lhs[lavaan::parTable(cfa_fit)$op == \"=~\"]), function(f) categorical_omega(cfa_fit, f)))", ""))
    } else {
      add("# semTools::reliability() is deprecated (2022); use compRelSEM() + AVE() instead:",
          'print(semTools::compRelSEM(cfa_fit, tau.eq = TRUE))   # alpha',
          'print(semTools::compRelSEM(cfa_fit, obs.var = FALSE)) # omega (model-implied denominator)',
          'print(semTools::compRelSEM(cfa_fit, obs.var = TRUE))  # omega total (observed denominator)',
          "print(semTools::AVE(cfa_fit))                          # average variance extracted",
          "")
    }
  }

  if (!is.null(rv$dim_compare) && !is.null(rv$dim_compare$models)) {
    add("# ── 8. Dimensionality / model comparison ─────────────────────────────────")
    for (nm in names(rv$dim_compare$models)) {
      add(
        sprintf("dim_model_%s <- %s", nm, r_quote_syntax(rv$dim_compare$models[[nm]])),
        sprintf('dim_fit_%s <- lavaan::cfa(dim_model_%s, data = df, estimator = "%s",', nm, nm, estimator),
        sprintf('                          ordered = ordinal_cols, missing = "%s")', missing_m),
        sprintf("summary(dim_fit_%s, fit.measures = TRUE, standardized = TRUE)", nm)
      )
    }
    blank()
    n_sub <- length(rv$dim_compare$subfactor_items)  # 0 when unknown
    lrt_lines <- function(a, b) c(
      sprintf('if (exists("dim_fit_%s") && exists("dim_fit_%s"))', a, b),
      sprintf("  print(lavaan::lavTestLRT(dim_fit_%s, dim_fit_%s))", a, b))
    add(
      "# Valid nested chi-square difference tests only (see in-app notes for why",
      "# Bifactor vs Correlated is NOT included here):",
      lrt_lines("Unidimensional", "Correlated"),
      lrt_lines("Unidimensional", "Bifactor")
    )
    if (n_sub == 2) {
      add("# With two sub-factors the second-order factor is not identified, so no",
          "# difference test involving that model is valid.")
    } else {
      add(lrt_lines("Unidimensional", "SecondOrder"),
          lrt_lines("SecondOrder", "Bifactor"))
      if (n_sub == 3)
        add("# With three sub-factors, Second-order and Correlated are equivalent models",
            "# (0 df difference), so there is nothing to test between them.")
      else
        add(lrt_lines("SecondOrder", "Correlated"))
    }
    blank()
  }

  if (!is.null(rv$sem_model) && nzchar(trimws(rv$sem_model)) && !is.null(rv$sem_fit)) {
    add(
      "# ── 9. Structural Equation Model ─────────────────────────────────────────",
      sprintf("sem_model <- %s", r_quote_syntax(rv$sem_model)),
      sprintf('sem_fit <- lavaan::sem(sem_model, data = df, estimator = "%s",', estimator),
      sprintf('                       ordered = ordinal_cols, missing = "%s")', missing_m),
      "summary(sem_fit, fit.measures = TRUE, standardized = TRUE)",
      ""
    )
  }

  if (!is.null(rv$med_result) && is.null(rv$med_result$error) && !is.null(rv$med_result$model_string)) {
    use_boot <- isTRUE(rv$med_result$use_bootstrap)
    med_est  <- if (use_boot) "ML" else estimator
    add("# ── 10. Mediation (indirect effects) ─────────────────────────────────────",
        sprintf("med_model <- %s", r_quote_syntax(rv$med_result$model_string)))
    if (use_boot) {
      add(
        sprintf('med_fit <- lavaan::sem(med_model, data = df, estimator = "%s", missing = "%s",', med_est, missing_m),
        sprintf('                       se = "bootstrap", bootstrap = %d, iseed = 2026,', as.integer(rv$med_result$n_bootstrap %||% 200L)),
        sprintf('                       parallel = "%s", ncpus = %dL)  # resamples spread over %d core%s',
                lavaan_parallel(rv$med_result$workers %||% 1L), as.integer(rv$med_result$workers %||% 1L),
                as.integer(rv$med_result$workers %||% 1L), if (isTRUE((rv$med_result$workers %||% 1L) > 1L)) "s" else ""),
        'print(lavaan::parameterEstimates(med_fit, boot.ci.type = "perc", level = 0.95))'
      )
    } else {
      add(
        sprintf('med_fit <- lavaan::sem(med_model, data = df, estimator = "%s",', med_est),
        sprintf('                       ordered = ordinal_cols, missing = "%s", se = "standard")', missing_m),
        "print(lavaan::parameterEstimates(med_fit, level = 0.95))"
      )
    }
    blank()
  }

  if (!is.null(rv$modsem_result) && is.null(rv$modsem_result$error) && !is.null(rv$modsem_result$model_string)) {
    mr <- rv$modsem_result
    add(
      "# ── 11. Latent moderation (single path, modsem) ────────────────────────────",
      sprintf("mod_model <- %s", r_quote_syntax(mr$model_string)),
      sprintf('mod_fit <- modsem::modsem(mod_model, data = df, method = "%s")  # add nodes=, robust.se=TRUE etc. if you changed them',
              mr$method %||% "qml"),
      "summary(mod_fit, standardized = TRUE)",
      if ((mr$method %||% "qml") %in% c("lms", "qml")) c(
        "# Likelihood-ratio test against the model without the interaction, and the change in R-squared",
        "mod_h0 <- modsem::estimate_h0(mod_fit)",
        "modsem::compare_fit(est_h1 = mod_fit, est_h0 = mod_h0)",
        sprintf('modsem::modsem_inspect(mod_fit, "r2.lv")[["%s"]] - modsem::modsem_inspect(mod_h0, "r2.lv")[["%s"]]', mr$y, mr$y)),
      ""
    )
  }

  if (!is.null(rv$multipath_result) && is.data.frame(rv$multipath_result) && nrow(rv$multipath_result) > 0) {
    add(
      "# ── 12. Multi-path moderation ────────────────────────────────────────────",
      "# Paths tested (see multipath_result table in your exported ZIP for full detail):",
      paste0("#   ", rv$multipath_result$Path),
      "# Each path was tested with its own minimal model: Y ~ X + W + X:W, fit via modsem.",
      "# Re-run test_moderated_path()-style code per path if you need to reproduce these exactly.",
      ""
    )
  }

  if (identical(rv$invariance_result$across, "waves")) {
    inv <- rv$invariance_result
    entry <- longitudinal_scale_map(rv$latent_vars %||% list())[[inv$scale]]
    if (!is.null(entry)) {
      steps <- if (isTRUE(inv$categorical)) c(configural = '""', metric = 'c("thresholds", "loadings")', scalar = 'c("thresholds", "loadings", "intercepts")', strict = 'c("thresholds", "loadings", "intercepts", "residuals")')
               else c(configural = '""', metric = '"loadings"', scalar = 'c("loadings", "intercepts")', strict = 'c("loadings", "intercepts", "residuals")')
      add("# ── 13. Longitudinal measurement invariance (semTools::measEq.syntax) ──────",
          "# The same item's residuals covary across waves in every step (auto = \"all\").",
          sprintf("long_model <- %s", r_quote_syntax(inv$model)),
          sprintf("long_factors <- list(scale = %s)", r_vec(entry$factors)),
          sprintf("long_items <- list(%s)", paste(sprintf("%s = %s", names(entry$items), vapply(entry$items, r_vec, "")), collapse = ", ")),
          "fit_step <- function(eq) semTools::measEq.syntax(long_model, data = df, longFacNames = long_factors, longIndNames = long_items,",
          sprintf('  long.equal = eq, auto = "all", ID.fac = "std.lv", ID.cat = "Wu.Estabrook.2016", estimator = "%s", missing = "%s",', estimator, missing_m),
          if (isTRUE(inv$categorical)) '  ordered = intersect(ordinal_cols, unlist(long_items)), parameterization = "theta",',
          "  return.fit = TRUE)",
          sprintf("%s <- fit_step(%s)", names(steps), steps),
          "print(lavaan::lavTestLRT(configural, metric, scalar, strict))",
          "")
    }
  }

  if (!is.null(rv$invariance_result) && !is.null(rv$invariance_result$group_var)) {
    inv <- rv$invariance_result
    fitter     <- inv$type %||% (if (!is.null(rv$sem_fit) && identical(inv$model %||% "", rv$sem_model %||% "")) "sem" else "cfa")
    base_model <- inv$model %||% rv$cfa_model %||% ""
    is_cat     <- isTRUE(inv$categorical)
    add(
      "# ── 13. Measurement invariance ───────────────────────────────────────────",
      sprintf("inv_model <- %s", r_quote_syntax(base_model)),
      sprintf('group_var <- "%s"', inv$group_var)
    )
    if (is_cat) {
      # Ordinal/categorical indicators: Scalar constrains thresholds and intercepts,
      # and Strict needs 'theta' parameterization for residual variances to be
      # meaningfully constrained (Svetina, Rutkowski, & Rutkowski, 2020).
      add(
        sprintf('configural <- lavaan::%s(inv_model, data = df, group = group_var, estimator = "%s",', fitter, estimator),
        sprintf('                        ordered = ordinal_cols, missing = "%s", parameterization = "theta")', missing_m),
        sprintf('metric     <- lavaan::%s(inv_model, data = df, group = group_var, estimator = "%s",', fitter, estimator),
        sprintf('                        ordered = ordinal_cols, missing = "%s", parameterization = "theta",', missing_m),
        '                        group.equal = "loadings")',
        sprintf('scalar     <- lavaan::%s(inv_model, data = df, group = group_var, estimator = "%s",', fitter, estimator),
        sprintf('                        ordered = ordinal_cols, missing = "%s", parameterization = "theta",', missing_m),
        '                        group.equal = c("loadings", "thresholds", "intercepts"))',
        sprintf('strict     <- lavaan::%s(inv_model, data = df, group = group_var, estimator = "%s",', fitter, estimator),
        sprintf('                        ordered = ordinal_cols, missing = "%s", parameterization = "theta",', missing_m),
        '                        group.equal = c("loadings", "thresholds", "intercepts", "residuals"))'
      )
    } else {
      add(
        sprintf('configural <- lavaan::%s(inv_model, data = df, group = group_var, estimator = "%s",', fitter, estimator),
        sprintf('                        ordered = ordinal_cols, missing = "%s")', missing_m),
        sprintf('metric     <- lavaan::%s(inv_model, data = df, group = group_var, estimator = "%s",', fitter, estimator),
        sprintf('                        ordered = ordinal_cols, missing = "%s", group.equal = "loadings")', missing_m),
        sprintf('scalar     <- lavaan::%s(inv_model, data = df, group = group_var, estimator = "%s",', fitter, estimator),
        sprintf('                        ordered = ordinal_cols, missing = "%s",', missing_m),
        '                        group.equal = c("loadings", "intercepts"))',
        sprintf('strict     <- lavaan::%s(inv_model, data = df, group = group_var, estimator = "%s",', fitter, estimator),
        sprintf('                        ordered = ordinal_cols, missing = "%s",', missing_m),
        '                        group.equal = c("loadings", "intercepts", "residuals"))'
      )
    }
    add(
      "print(lavaan::lavTestLRT(configural, metric, scalar, strict))",
      ""
    )
  }

  sc <- rv$invariance_result$structural_comparison
  if (!is.null(sc) && is.null(sc$error) && !is.null(rv$sem_model) && nzchar(trimws(rv$sem_model))) {
    ord_arg <- if (length(ordinal_cols)) "ordinal_cols" else "NULL"
    add(
      "# ── Structural paths across groups ───────────────────────────────────────",
      sprintf("mg_model <- %s", r_quote_syntax(rv$sem_model)),
      sprintf('mg_group <- "%s"', sc$group_var),
      sprintf('paths_free  <- lavaan::sem(mg_model, data = df, group = mg_group, estimator = "%s", ordered = %s, missing = "%s",',
              estimator, ord_arg, missing_m),
      '                          group.equal = "loadings")',
      sprintf('paths_equal <- lavaan::sem(mg_model, data = df, group = mg_group, estimator = "%s", ordered = %s, missing = "%s",',
              estimator, ord_arg, missing_m),
      '                          group.equal = c("loadings", "regressions"))',
      "print(lavaan::lavTestLRT(paths_free, paths_equal))   # all paths at once",
      "",
      "# Each path on its own: only that path equal across groups, the others free.",
      "pt <- lavaan::parTable(paths_free)",
      'paths <- unique(paste0(pt$lhs[pt$op == "~"], "~", pt$rhs[pt$op == "~"]))',
      "per_path <- do.call(rbind, lapply(paths, function(path) {",
      sprintf('  fit_p <- lavaan::sem(mg_model, data = df, group = mg_group, estimator = "%s", ordered = %s, missing = "%s",',
              estimator, ord_arg, missing_m),
      '                       group.equal = c("loadings", "regressions"), group.partial = setdiff(paths, path))',
      "  lrt <- lavaan::lavTestLRT(paths_free, fit_p)",
      '  data.frame(path = path, chisq = lrt[["Chisq diff"]][2], df = lrt[["Df diff"]][2], p = lrt[["Pr(>Chisq)"]][2])',
      "}))",
      'per_path$p_holm <- p.adjust(per_path$p, "holm")',
      "print(per_path)",
      "")
  }
  if (!is.null(rv$invariance_result$group_var) && length(rv$latent_vars %||% list())) {
    add(
      "# Latent means against the first group (fixed at 0), from the scalar model above.",
      "# Meaningful only if (partial) scalar invariance holds.",
      "lm <- lavaan::parameterEstimates(scalar)",
      'print(lm[lm$op == "~1" & lm$lhs %in% lavaan::lavNames(scalar, "lv"), ])',
      "")
  }

  pr <- rv$power_rmsea
  pp <- rv$power_params
  if (!is.null(pr) || !is.null(pp)) {
    add("# ── Power and sample size ────────────────────────────────────────────────")
    if (!is.null(pr)) {
      add(
        "# RMSEA-based power (MacCallum, Browne & Sugawara, 1996); noncentrality = (N - 1) df RMSEA^2.",
        "power_rmsea <- function(n, df, rmsea0, rmsea1, alpha = .05) {",
        "  lam0 <- (n - 1) * df * rmsea0^2; lam1 <- (n - 1) * df * rmsea1^2",
        "  if (rmsea1 > rmsea0) 1 - pchisq(qchisq(1 - alpha, df, ncp = lam0), df, ncp = lam1)",
        "  else pchisq(qchisq(alpha, df, ncp = lam0), df, ncp = lam1)",
        "}",
        sprintf("# %s", RMSEA_TESTS[[pr$test]]$label),
        if (identical(pr$find, "n")) c(
          sprintf("pw <- function(n) power_rmsea(n, df = %d, rmsea0 = %s, rmsea1 = %s, alpha = %s)",
                  as.integer(pr$df), format(pr$rmsea0), format(pr$rmsea1), format(pr$alpha)),
          sprintf("lo <- 2; hi <- 10; while (pw(hi) < %s) hi <- hi * 2", format(pr$power)),
          sprintf("while (hi - lo > 1) { mid <- floor((lo + hi) / 2); if (pw(mid) >= %s) hi <- mid else lo <- mid }", format(pr$power)),
          "hi   # the smallest N with the target power")
        else sprintf("power_rmsea(%d, df = %d, rmsea0 = %s, rmsea1 = %s, alpha = %s)",
                     as.integer(pr$n), as.integer(pr$df), format(pr$rmsea0), format(pr$rmsea1), format(pr$alpha)),
        "")
    }
    if (!is.null(pp) && !is.null(pp$pop)) {
      add(sprintf("population <- %s", r_quote_syntax(paste(pp$pop, collapse = "\n"))))
      if (identical(pp$method, "analytic")) {
        add("library(semPower)",
            "# Each parameter: the population model against the same model with that parameter at 0",
            "# (a 1-df likelihood-ratio test; Satorra & Saris, 1985).",
            sprintf("model_h1 <- %s", r_quote_syntax(paste(.without_definitions(analysis_syntax(pp$pop)), collapse = "\n"))))
        for (id in pp$ids) {
          add(sprintf("# %s", id),
              sprintf("model_h0 <- %s", r_quote_syntax(paste(.without_definitions(analysis_syntax(pp$pop, fix0 = id)), collapse = "\n"))),
              sprintf("summary(semPower.powerLav(%s, modelPop = population, modelH0 = model_h0, modelH1 = model_h1, alpha = %s))",
                      if (is.null(pp$n)) sprintf('type = "a-priori", power = %s', format(pp$target)) else sprintf('type = "post-hoc", N = %d', as.integer(pp$n)),
                      format(pp$alpha)))
        }
        blank()
      } else {
        add(
          "# Monte Carlo power (Muthen & Muthen, 2002): simulate, refit, count significant estimates.",
          sprintf("# Data conditions: %s.", power_conditions_text(pp$cond %||% power_data_conditions())),
          "# Defined effects (:=) are left out of the population model and kept in the analysis model.",
          'pop_data_model <- paste(grep(":=", strsplit(population, "\\n")[[1]], fixed = TRUE, value = TRUE, invert = TRUE), collapse = "\\n")',
          sprintf("analysis <- %s", r_quote_syntax(paste(analysis_syntax(pp$pop), collapse = "\n"))),
          sprintf("targets <- %s", r_vec(pp$ids)),
          sprintf("alpha <- %s", format(pp$alpha)),
          { cd <- pp$cond %||% power_data_conditions()
            c('indicators <- unique(lavaan::lavaanify(pop_data_model)$rhs[lavaan::lavaanify(pop_data_model)$op == "=~"])',
              sprintf("simulate <- function(n, seed) {"),
              if (identical(cd$estimator, "MLR") && (cd$skew != 0 || cd$kurtosis != 0))
                sprintf("  k <- length(lavaan::lavNames(lavaan::lavaanify(pop_data_model), \"ov\")); d <- lavaan::simulateData(pop_data_model, sample.nobs = n, seed = seed, skewness = rep(%s, k), kurtosis = rep(%s, k))", format(cd$skew), format(cd$kurtosis))
              else "  d <- lavaan::simulateData(pop_data_model, sample.nobs = n, seed = seed)",
              if (identical(cd$estimator, "WLSMV")) sprintf("  for (v in indicators) d[[v]] <- as.integer(cut(d[[v]], c(-Inf, %s, Inf)))   # %d answer options",
                                                       paste(format(round(power_thresholds(cd$categories, cd$thresholds), 6)), collapse = ", "), cd$categories),
              if (cd$missing > 0) sprintf("  set.seed(seed + 7L); for (v in names(d)) d[[v]][runif(n) < %s] <- NA   # missing completely at random", format(cd$missing)),
              "  d",
              "}") },
          sprintf("mc <- do.call(rbind, lapply(%s, function(n) {", r_vec(as.integer(pp$ns))),
          sprintf("  sig <- matrix(vapply(seq_len(%d), function(r) {", as.integer(pp$reps)),
          "    d <- simulate(n, 2026 + 1000 * n + r)",
          { cd <- pp$cond %||% power_data_conditions()
            sprintf('    fit <- tryCatch(suppressWarnings(lavaan::sem(analysis, data = d, estimator = "%s"%s%s)), error = function(e) NULL)', cd$estimator,
                    if (cd$missing > 0) sprintf(', missing = "%s"', if (identical(cd$estimator, "WLSMV")) "pairwise" else "fiml") else "",
                    if (identical(cd$estimator, "WLSMV")) ", ordered = indicators" else "") },
          '    if (is.null(fit) || !lavaan::lavInspect(fit, "converged")) return(rep(NA, length(targets)))',
          "    pe <- lavaan::parameterEstimates(fit)",
          "    pe$pvalue[match(targets, paste(pe$lhs, pe$op, pe$rhs))] < alpha",
          "  }, logical(length(targets))), ncol = length(targets), byrow = TRUE)",
          "  data.frame(n = n, parameter = targets, power = colMeans(sig, na.rm = TRUE))",
          "}))",
          "print(mc)",
          "")
      }
    }
  }

  if (!is.null(rv$model_registry) && length(rv$model_registry) > 0) {
    add("# ── 14. Saved model registry (syntax only — refit as needed) ────────────")
    for (nm in names(rv$model_registry)) {
      entry <- rv$model_registry[[nm]]
      add(sprintf("# --- Model: %s ---", nm),
          sprintf("# %s", gsub("\n", "\n# ", entry$model %||% "")))
    }
    blank()
  }

  add(longitudinal_script(rv))

  add(
    "# ══════════════════════════════════════════════════════════════════════",
    "# End of replication script.",
    "# ══════════════════════════════════════════════════════════════════════"
  )

  paste(L, collapse = "\n")
}

# ── APA-style publication-ready report (.docx) ──────────────────────────────────
# Uses officer + flextable directly (no pandoc dependency, so it doesn't rely on
# rmarkdown rendering support being available on the deployment host). Produces a
# Method + Results write-up covering whichever analyses were run, with APA-themed
# tables and auto-drafted interpretive text (reusing interpret_fit()/
# interpret_invariance() so the wording matches what's shown in-app).
# Writes directly to `out_path` and returns it invisibly.

generate_apa_report <- function(rv, out_path) {
  # Visual style: navy section headings + navy/zebra-striped tables, in the vein of a
  # polished results-report template (colored header row, alternating row shading, bold
  # "Table N" + italicized subtitle captions, italicized "Note." lines). All formatting is
  # applied via direct run-level properties (fp_text) rather than relying on a named
  # style's built-in appearance — the officer blank template's "heading N" styles exist
  # (confirmed safe) but their default look is not guaranteed, and "Title"/"Subtitle" don't
  # exist at all (see prior export-crash fix below), so direct formatting is used throughout.
  # officer::fp_text()/fp_border() require the "#" prefix on hex colors (bare
  # "1F4E79" fails is_color() validation) even though flextable's own color
  # helpers (theme_zebra(), color()) accept either form — a real, previously
  # undetected bug: without "#", generate_apa_report() fails on its very
  # first heading (before any rv-dependent branching), so the APA Word-report
  # export has been completely broken (100% of calls) since whichever edit
  # dropped it.
  BODY_FONT <- "Times New Roman"
  DOUBLE    <- officer::fp_par(line_spacing = 2)

  # APA 7 heading levels: all match body text size/font, distinguished only by
  # weight/alignment/italics — Level 1 centered bold, Level 2 flush-left bold,
  # Level 3 flush-left bold italic. No color, no distinct point sizes (the
  # earlier navy/size-scaled headings were a template-style choice, not APA).
  # NOTE: passing style=... as a separate argument to body_add_fpar() silently
  # discards the fp_p formatting on the fpar() itself (verified empirically
  # against officer 0.7.5 — the paragraph ends up with only <w:pStyle>, no
  # <w:ind>/<w:spacing> at all). The named Word style has to go inside fp_par's
  # own word_style= field instead, alongside the rest of the formatting, for
  # both to actually apply together.
  heading <- function(doc, txt, level = 1) {
    officer::body_add_fpar(doc, officer::fpar(
      officer::ftext(txt, officer::fp_text(bold = TRUE, italic = (level >= 3),
                                           font.size = 12, font.family = BODY_FONT)),
      fp_p = officer::fp_par(text.align = if (level == 1) "center" else "left", line_spacing = 2,
                             word_style = paste("heading", level))
    ))
  }
  # APA 7: statistical symbols in Latin letters are italic (N, M, SD, SE, p, t, F, r, b, z, df);
  # Greek letters and abbreviations (CFI, RMSEA, CI) are not.
  stat_runs <- function(txt, size = 12, italic = FALSE) apaw_stat_runs(txt, size = size, font = BODY_FONT, italic = italic)
  # Body paragraphs: double-spaced, first line indented 0.5 in (36 pt).
  body_text <- function(doc, txt) apaw_body_par(doc, txt, size = 12, font = BODY_FONT)
  bold_par <- function(doc, txt)
    officer::body_add_fpar(doc, officer::fpar(
      officer::ftext(txt, officer::fp_text(bold = TRUE, font.size = 12, font.family = BODY_FONT)),
      fp_p = DOUBLE
    ))
  italic_par <- function(doc, txt)
    officer::body_add_fpar(doc, officer::fpar(
      officer::ftext(txt, officer::fp_text(italic = TRUE, font.size = 12, font.family = BODY_FONT)),
      fp_p = DOUBLE
    ))
  # References use a hanging indent (0.5in) instead of the plain flush-left
  # double-spaced paragraph body_text() gives everything else.
  # officer::fp_par()'s hanging/padding.left are in points, not inches (verified
  # against the installed officer 0.7.5: hanging alone leaves w:ind w:left="0",
  # which pushes the first line the wrong way — left and hanging both need to be
  # set to the same value for a real hanging indent). 36pt = 0.5in = 720 twips.
  # APA 7: the journal name and volume (articles) or the book title (books, edited volumes)
  # are italic. Split the formatted reference into runs at those places.
  ref_runs <- function(txt) apaw_text_reference_runs(txt, size = 12, font = BODY_FONT)
  ref_par <- function(doc, txt) apaw_reference_par(doc, ref_runs(txt))

  refs_used <- character(0)
  cite <- function(key) refs_used <<- unique(c(refs_used, key))
  # 3+ author citations spell out every author only on first use; later uses
  # in the same document switch to "First et al., Year" per APA 7.
  cited_once <- character(0)
  cite_text <- function(key, full_text, short_text) {
    out <- if (key %in% cited_once) short_text else full_text
    cited_once <<- union(cited_once, key)
    out
  }
  # Bounded (correlations, p-values, proportions — can't exceed 1 in absolute
  # value): 2 decimals, no leading zero. Unbounded (loadings, B/SE, path
  # coefficients — can exceed 1): 3 decimals, leading zero kept.
  apa_num <- function(x, digits = 2, bounded01 = FALSE) {
    if (is.na(x)) return("—")
    s <- sprintf(paste0("%.", digits, "f"), x)
    if (bounded01) sub("^(-?)0\\.", "\\1.", s) else s
  }
  apa_p <- function(p) if (is.na(p)) "—" else if (p < .001) "< .001" else apa_num(p, 3, bounded01 = TRUE)

  # Numbers in tables as APA 7 asks: statistics bounded by 1 (p, r, beta, CFI, TLI, RMSEA,
  # SRMR, alpha, omega, AVE, ECV) without a leading zero; counts as integers; minus signs, not
  # hyphens; other numbers to `digits` decimals.
  BOUNDED_COLS <- "^(p|r|CFI|TLI|RMSEA|SRMR|AVE|ECV|PUC|.*alpha.*|.*omega.*|\u03b1.*|\u03c9.*|\u0394CFI|\u0394RMSEA|\u0394TLI|\u0394SRMR)$"
  COUNT_COLS <- "^(N|n|df|N items|\u0394df|Items|Parameters)$"
  fmt_cell <- function(x, col, digits) {
    if (is.na(x)) return("\u2014")
    out <- if (grepl("^p$", col)) apa_p(x)
           else if (grepl(COUNT_COLS, col, ignore.case = TRUE) && abs(x - round(x)) < 1e-9) format(round(x), big.mark = ",")
           else if (grepl(BOUNDED_COLS, col, ignore.case = TRUE) && abs(x) <= 1) sub("^(-?)0\\.", "\\1.", sprintf(paste0("%.", digits, "f"), x))
           else sprintf(paste0("%.", digits, "f"), x)
    sub("^-", "\u2212", out)
  }
  apa_cells <- function(df, digits = 3) {
    for (nm in names(df)) {
      if (is.numeric(df[[nm]])) df[[nm]] <- vapply(df[[nm]], fmt_cell, "", col = nm, digits = digits)
      else df[[nm]][is.na(df[[nm]])] <- "\u2014"
    }
    df
  }
  STAT_HEADERS <- c("B", "b", "SE", "p", "N", "n", "M", "SD", "z", "t", "F", "r", "df")

  tbl_n <- 0L
  apa_table <- function(doc, df, title, note = NULL, digits = 3) {
    tbl_n <<- tbl_n + 1L
    doc <- bold_par(doc, sprintf("Table %d", tbl_n))
    doc <- italic_par(doc, title)
    names(df)[names(df) %in% c("Beta", "Std.all")] <- "\u03b2"
    df <- apa_cells(df, digits)
    text_cols <- which(vapply(df, function(col) !is.numeric(col) && any(grepl("[[:alpha:]]{3}", col)), NA))
    df[] <- lapply(df, as.character)
    ft <- flextable::flextable(df)
    # APA table style: plain black header (bold, no fill/shading), no vertical
    # rules, and the standard three-line convention — a rule above the header,
    # a rule under the header, and a rule under the last body row only.
    ft <- flextable::border_remove(ft)
    ft <- flextable::bold(ft, bold = TRUE, part = "header")
    ft <- flextable::font(ft, fontname = BODY_FONT, part = "all")
    ft <- flextable::fontsize(ft, size = 10, part = "all")
    ft <- flextable::align(ft, align = "center", part = "header")
    ft <- flextable::align(ft, align = "center", part = "body")
    if (ncol(df) > 0) ft <- flextable::align(ft, j = 1, align = "left", part = "all")
    if (length(text_cols)) ft <- flextable::align(ft, j = text_cols, align = "left", part = "all")
    stat_cols <- which(names(df) %in% STAT_HEADERS)
    if (length(stat_cols)) ft <- flextable::italic(ft, j = stat_cols, italic = TRUE, part = "header")
    ft <- flextable::padding(ft, padding.top = 3, padding.bottom = 3,
                             padding.left = 6, padding.right = 6, part = "all")
    rule <- officer::fp_border(color = "#000000", width = 1)
    ft <- flextable::hline_top(ft, border = rule, part = "header")
    ft <- flextable::hline_bottom(ft, border = rule, part = "header")
    ft <- flextable::hline_bottom(ft, border = rule, part = "body")
    ft <- flextable::autofit(ft)
    doc <- flextable::body_add_flextable(doc, ft)
    if (!is.null(note)) {
      doc <- officer::body_add_fpar(doc, do.call(officer::fpar, c(
        list(officer::ftext("Note. ", officer::fp_text(italic = TRUE, font.size = 10, font.family = BODY_FONT))),
        stat_runs(note, size = 10), list(fp_p = officer::fp_par(line_spacing = 1)))))
    }
    doc <- officer::body_add_par(doc, "", style = "Normal")
    doc
  }
  # "[0.783, 0.842]" -> "[.78, .84]"; other text ("Not estimated") unchanged.
  bounded_ci <- function(x) vapply(x, function(v) {
    m <- regmatches(v, regexec("^\\[(-?[0-9.]+), (-?[0-9.]+)\\]$", v))[[1]]
    if (length(m) != 3) return(v)
    sprintf("[%s, %s]", apa_num(as.numeric(m[2]), 2, TRUE), apa_num(as.numeric(m[3]), 2, TRUE))
  }, "", USE.NAMES = FALSE)
  # A model's fit as one APA sentence: chi-square test and the indices, with the cutoffs' verdict.
  fit_sentence <- function(fi, what) {
    if (isFALSE(fi$converged)) return(sprintf("The %s did not converge, so its estimates are not reported.", what))
    level <- tryCatch({
      ok <- c(cfi = fi$cfi >= FIT_THRESHOLDS$cfi_good, rmsea = fi$rmsea <= FIT_THRESHOLDS$rmsea_good, srmr = fi$srmr <= FIT_THRESHOLDS$srmr_good)
      acc <- c(fi$cfi >= FIT_THRESHOLDS$cfi_acceptable, fi$rmsea <= FIT_THRESHOLDS$rmsea_acceptable, fi$srmr <= FIT_THRESHOLDS$srmr_acceptable)
      if (all(ok, na.rm = TRUE)) "well" else if (all(acc, na.rm = TRUE)) "acceptably" else "poorly"
    }, error = function(e) NA)
    if (isTRUE(fi$df == 0)) return(sprintf("The %s had zero degrees of freedom, so its fit could not be tested.", what))
    sprintf("The %s fit the data %s, %s (Hu & Bentler, 1999).", what, if (is.na(level)) "as follows" else level, apa_fit(fi))
  }
  fmt_num_cols <- function(df, digits = 3) {
    for (nm in names(df)) if (is.numeric(df[[nm]])) df[[nm]] <- round(df[[nm]], digits)
    df
  }

  doc <- officer::read_docx()
  doc <- officer::body_set_default_section(doc, officer::prop_section(
    # APA 7: page number in the header, flush right, on every page.
    page_margins = officer::page_mar(top = 1, bottom = 1, left = 1, right = 1),
    header_default = apaw_page_number_header()
  ))
  # The paper's title, bold and centred, then the text; the bracketed draft note is meant to be
  # deleted (a title page, abstract and Introduction are the author's to write).
  doc <- officer::body_add_fpar(doc, officer::fpar(
    officer::ftext("Method and Results", officer::fp_text(bold = TRUE, font.size = 12, font.family = BODY_FONT)),
    fp_p = officer::fp_par(text.align = "center", line_spacing = 2)
  ))
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(paste0(
    "[Draft written by SEMpathy on ", format(Sys.Date(), "%B %d, %Y"), " from the analyses that were run. ",
    "Check every number and sentence against your results, put the text in your own words, and delete this paragraph.]"),
    officer::fp_text(italic = TRUE, font.size = 12, font.family = BODY_FONT)), fp_p = officer::fp_par(line_spacing = 2, first_line = 36)))

  n_obs <- if (!is.null(rv$df)) nrow(rv$df) else NA_integer_
  est   <- rv$estimator %||% "WLSMV"
  miss  <- rv$missing_choice %||% "pairwise"
  miss_label <- switch(miss,
    pairwise = "pairwise deletion", listwise = "listwise deletion",
    fiml     = "full information maximum likelihood (FIML)", miss)
  has_ordinal <- length(rv$ordinal_cols %||% character(0)) > 0
  any_lavaan  <- !is.null(rv$cfa_fit) || !is.null(rv$sem_fit) || !is.null(rv$dim_compare)

  # The Method section is the same draft as on the Report page (helpers_methods.R): written
  # from what was run, cited from the Crossref-verified reference records.
  doc <- heading(doc, "Method", 1)
  method_sections <- tryCatch(methods_sections(rv), error = function(e) list())
  for (s in method_sections) {
    doc <- heading(doc, s$heading, 2)
    doc <- body_text(doc, paste(vapply(s$sentences, .resolve_citations, "", link = FALSE), collapse = " "))
  }
  method_refs <- tryCatch(methods_references_text(methods_keys(method_sections)), error = function(e) character(0))

  doc <- heading(doc, "Results", 1)

  # ── Descriptives & reliability ────────────────────────────────────────────
  if (!is.null(rv$reliability_results) || !is.null(rv$desc_result)) {
    doc <- heading(doc, "Descriptive Statistics and Reliability", 2)

    rel <- rv$reliability_results
    if (is.data.frame(rel) && is.null(rel$Error) && nrow(rel) > 0) {
      rel_disp <- data.frame(
        Factor      = rel$Factor,
        Items       = rel$N_Items,
        `Cronbach's alpha` = vapply(rel$Alpha, apa_num, character(1), digits = 2, bounded01 = TRUE),
        `Alpha 95% CI` = bounded_ci(rel$Alpha_95_CI %||% rep("Not available", nrow(rel))),
        `McDonald's omega` = vapply(rel$Omega, apa_num, character(1), digits = 2, bounded01 = TRUE),
        `Omega 95% CI` = bounded_ci(rel$Omega_95_CI %||% rep("Not available", nrow(rel))),
        check.names = FALSE, stringsAsFactors = FALSE
      )
      a_range <- if (any(!is.na(rel$Alpha)))
        sprintf(" Cronbach's alpha ranged from %s to %s across scales.",
                apa_num(min(rel$Alpha, na.rm = TRUE), 2, TRUE), apa_num(max(rel$Alpha, na.rm = TRUE), 2, TRUE))
      else ""
      doc <- body_text(doc, paste0(
        "Internal consistency reliability was estimated for each scale using Cronbach's alpha (Cronbach, 1951) and ",
        "McDonald's omega (see Table ", tbl_n + 1, ").", a_range))
      doc <- apa_table(doc, rel_disp, "Scale Reliability (Cronbach's Alpha and McDonald's Omega)")
    }

    if (is.data.frame(rv$desc_result) && nrow(rv$desc_result) > 0) {
      dvars <- intersect(c("Variable", "N", "Mean", "SD", "Skewness", "Kurtosis"), names(rv$desc_result))
      desc_disp <- fmt_num_cols(rv$desc_result[, dvars, drop = FALSE], 2)
      if ("Variable" %in% names(desc_disp))
        desc_disp$Variable <- display_variable_labels(desc_disp$Variable, rv$variable_labels)
      doc <- body_text(doc, paste0(
        "Descriptive statistics for all study variables are presented in Table ", tbl_n + 1, "."))
      doc <- apa_table(doc, desc_disp, "Descriptive Statistics for Study Variables")
    }

    pear <- rv$pearson_result
    if (!is.null(pear) && !is.null(pear$r)) {
      r <- pear$r; p <- pear$p; nms <- display_variable_labels(rownames(r), rv$variable_labels); n <- nrow(r)
      cor_disp <- as.data.frame(matrix("", n, n + 1), stringsAsFactors = FALSE)
      names(cor_disp) <- c("Variable", nms)
      cor_disp$Variable <- nms
      for (i in seq_len(n)) for (j in seq_len(n)) {
        if (i == j) { cor_disp[i, j + 1] <- "—"; next }
        if (j <= i) next
        rval <- r[i, j]; pval <- if (!is.null(p)) p[i, j] else NA
        sig  <- if (!is.na(pval)) { if (pval < .001) "***" else if (pval < .01) "**" else if (pval < .05) "*" else "" } else ""
        rstr <- sub("^0\\.", ".", sub("^-0\\.", "-.", sprintf("%.2f", rval)))
        cor_disp[i, j + 1] <- paste0(rstr, sig)
      }
      doc <- body_text(doc, paste0(
        "Zero-order Pearson correlations among study variables are presented in Table ", tbl_n + 1, "."))
      doc <- apa_table(doc, cor_disp, "Pearson Correlations Among Study Variables",
                       note = "*p < .05. **p < .01. ***p < .001. Lower triangle omitted for clarity.")
    }

    norm <- rv$normality_result
    if (is.data.frame(norm) && nrow(norm) > 0 && "SK_Normal" %in% names(norm)) {
      cite("kim2013")
      n_flagged_mag <- sum(norm$SK_Normal == "No", na.rm = TRUE)
      z_usable      <- norm$Z_sig != "—"
      n_flagged_z   <- sum(norm$Z_sig == "No", na.rm = TRUE)
      norm_txt <- paste0(
        "Univariate normality was screened using skewness and excess kurtosis (Table ", tbl_n + 1, "). ",
        sprintf("%d of %d variables showed a skewness or kurtosis magnitude exceeding conventional flags ",
                n_flagged_mag, nrow(norm)),
        "(|skewness| > 2 or |excess kurtosis| > 7). ",
        if (any(z_usable))
          sprintf(paste(
            "For variables with a sample size in the range where the skewness/SE and kurtosis/SE z-test",
            "is appropriate, %d of %d showed a significant deviation from normality (Kim, 2013)."),
            n_flagged_z, sum(z_usable))
        else
          "The skewness/kurtosis z-test (Kim, 2013) was not applicable for these sample sizes."
      )
      doc <- body_text(doc, norm_txt)
      norm_cols <- intersect(
        c("Variable", "N", "Skewness", "Kurtosis", "SW_p", "SW_sig", "SK_Normal", "Z_sig"), names(norm))
      norm_disp <- norm[, norm_cols, drop = FALSE]
      if ("Variable" %in% names(norm_disp))
        norm_disp$Variable <- display_variable_labels(norm_disp$Variable, rv$variable_labels)
      doc <- apa_table(doc, norm_disp, "Univariate Normality Screening",
                       note = paste(
                         "SW_sig = Shapiro-Wilk test significant at p < .05. SK_Normal = magnitude-based flag",
                         "(|skewness| ≤ 2 and |excess kurtosis| ≤ 7 = Yes). Z_sig = skewness/SE and",
                         "kurtosis/SE z-test flag (Kim, 2013); — indicates the test was not applicable at",
                         "that sample size."))
    }
  }

  # ── EFA ────────────────────────────────────────────────────────────────────
  if (!is.null(rv$efa_result)) {
    f <- rv$efa_result$fit
    doc <- heading(doc, "Exploratory Factor Analysis", 2)
    doc <- body_text(doc, sprintf("Pattern loadings, communalities and the items' assignment are presented in Table %d.", tbl_n + 1))
    L <- f$loadings; a <- efa_assignment(f)
    efa_disp <- data.frame(Item = display_variable_labels(rownames(L), rv$variable_labels), check.names = FALSE, stringsAsFactors = FALSE)
    for (j in colnames(L)) efa_disp[[sub("^F", "Factor ", j)]] <- vapply(L[, j], function(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x)), "")
    efa_disp[["h\u00b2"]] <- vapply(f$communality[rownames(L)], function(x) sub("^0\\.", ".", sprintf("%.2f", x)), "")
    efa_disp <- apa_cells(efa_disp)
    doc <- apa_table(doc, efa_disp, "Exploratory Factor Analysis: Pattern Loadings",
      note = sprintf("%s extraction, %s rotation, %s correlations. h\u00b2 = communality. Loadings of .40 or more are salient.",
                     c(minres = "Minimum residual", ml = "Maximum likelihood")[[f$fm]] %||% f$fm,
                     if (f$rotation == "none") "no" else sub("Q$", "", f$rotation), if (f$cor_type == "poly") "polychoric" else "Pearson"))
  }

  # ── CFA ────────────────────────────────────────────────────────────────────
  if (!is.null(rv$cfa_fit)) {
    doc <- heading(doc, "Confirmatory Factor Analysis", 2)
    fi <- get_fit_indices(rv$cfa_fit)
    cite("hubentler1999")
    doc <- body_text(doc, fit_sentence(fi, "measurement model"))

    ld <- get_factor_loadings(rv$cfa_fit)
    if (!is.null(ld)) {
      ld_disp <- ld[, intersect(c("Factor","Item","B","SE","p","Beta"), names(ld)), drop = FALSE]
      ld_disp$Item <- display_variable_labels(ld_disp$Item, rv$variable_labels)
      ld_disp <- fmt_num_cols(ld_disp, 3)
      # The marker loading is fixed to 1: no standard error or test.
      fixed <- !is.na(ld_disp$SE) & ld_disp$SE == 0
      ld_disp$SE[fixed] <- NA
      if ("p" %in% names(ld_disp)) ld_disp$p[fixed] <- NA
      doc <- body_text(doc, paste0(
        "Standardized and unstandardized factor loadings are presented in Table ", tbl_n + 1, "."))
      doc <- apa_table(doc, ld_disp, "Standardized and Unstandardized Factor Loadings",
                       note = "B = unstandardized loading; \u03b2 = standardized loading. The first loading of each factor was fixed to 1 to set its scale, so it has no standard error.")
    }

    mrel <- get_model_implied_reliability(rv$cfa_fit)
    if (is.data.frame(mrel)) {
      doc <- body_text(doc, paste0(
        "Model-implied reliability and convergent validity indices are presented in Table ", tbl_n + 1, "."))
      mrel_note <- attr(mrel, "note")
      rename <- c("\u03b1 (Cronbach)" = "\u03b1", "\u03c9_h (hierarchical)" = "\u03c9 (hierarchical)", "\u03c9_t (total)" = "\u03c9 (total)",
                  "\u03c9 (model-implied variance)" = "\u03c9 (model-implied)", "\u03c9 (observed variance)" = "\u03c9 (observed)")
      names(mrel) <- ifelse(names(mrel) %in% names(rename), rename[names(mrel)], names(mrel))
      if (!is.null(mrel_note)) mrel_note <- gsub("\u03c9_h", "Hierarchical \u03c9", gsub("\u03c9_t", "total \u03c9", mrel_note))
      doc <- apa_table(doc, fmt_num_cols(mrel, 3), "Model-Implied Reliability and Convergent Validity",
                       note = paste(c(mrel_note, "AVE = average variance extracted."), collapse = " "), digits = 2)
    }

  }

  # Runs from the scale definitions alone, so it is reported with or without a joint CFA.
  if (!is.null(rv$dim_compare)) {
    doc <- heading(doc, "Dimensionality (Model Comparison)", 2)
    cite("rodriguez2016"); cite("chenwestsousa2006"); cite("reisebonifay2013")
    doc <- body_text(doc, paste0(
      "To evaluate the dimensionality of the scale, four competing measurement structures were ",
      "compared: unidimensional, correlated (oblique) multidimensional, second-order, and bifactor ",
      "(Chen et al., 2006; see Table ", tbl_n + 1, ")."))
    doc <- apa_table(doc, fmt_num_cols(rv$dim_compare$fit_table, 3), "Fit Indices for Competing Dimensionality Models",
                     note = "AIC/BIC available only under ML/MLR estimation.")
    if (!is.null(rv$dim_compare$lrt_table) && nrow(rv$dim_compare$lrt_table) > 0) {
      cite("yung1999")
      doc <- apa_table(doc, rv$dim_compare$lrt_table, "Nested Chi-Square Difference Tests",
                       note = paste(
                         "Only nested pairs are tested. The second-order model is a proportionality-constrained",
                         "bifactor model (Chen et al., 2006; Yung et al., 1999), so the two",
                         "are compared directly; the bifactor and correlated-factor models are not nested.",
                         "Rows marked not testable involve equivalent or unidentified models."))
    }
    v <- rv$dim_compare$verdict
    ecv_o <- rv$dim_compare$ecv_result$overall %||% NA_real_
    puc_o <- rv$dim_compare$puc %||% NA_real_
    verdict_txt <- switch(v$verdict,
      unidimensional = paste(
        "The more parsimonious unidimensional model was preferred: the more complex structures did",
        "not fit meaningfully better (non-significant chi-square difference test and/or ΔCFI ≤ .01)."),
      essentially_unidimensional = sprintf(paste0(
        "Although a more complex structure fit significantly better statistically, the general factor",
        " accounted for the majority of common variance (ECV = %s, PUC = %s; ",
        "Rodriguez et al., 2016",
        "), consistent with essential unidimensionality; a single total score is likely",
        " still defensible (Reise et al., 2013)."),
        if (is.na(ecv_o)) "NA" else apa_num(ecv_o, 2),
        if (is.na(puc_o)) "NA" else apa_num(puc_o, 2)),
      multidimensional = sprintf(paste0(
        "The multidimensional/bifactor structure fit meaningfully better than a single-factor model,",
        " and the general factor explained only a modest share of common variance (ECV = %s, PUC = %s; ",
        "Rodriguez et al., 2016",
        "), suggesting subscale scores should be reported and",
        " interpreted separately rather than a single total score (Reise et al., 2013)."),
        if (is.na(ecv_o)) "NA" else apa_num(ecv_o, 2),
        if (is.na(puc_o)) "NA" else apa_num(puc_o, 2)),
      "Results were inconclusive; see the fit table above for details."
    )
    doc <- body_text(doc, verdict_txt)
  }

  # ── SEM ────────────────────────────────────────────────────────────────────
  if (!is.null(rv$sem_fit)) {
    doc <- heading(doc, "Structural Equation Model", 2)
    fi <- get_fit_indices(rv$sem_fit)
    cite("hubentler1999")
    doc <- body_text(doc, fit_sentence(fi, "structural model"))
    sp <- get_sem_paths(rv$sem_fit, names(rv$latent_vars %||% list()))
    if (!is.null(sp)) {
      sp_disp <- fmt_num_cols(sp[, intersect(c("Path","B","SE","p","Beta"), names(sp)), drop = FALSE], 3)
      # lavaan's "Outcome ~ Predictor" as "Predictor \u2192 Outcome".
      if ("Path" %in% names(sp_disp)) sp_disp$Path <- vapply(sp_disp$Path, function(x) {
        parts <- trimws(strsplit(x, "~", fixed = TRUE)[[1]])
        if (length(parts) == 2) paste(parts[2], "\u2192", parts[1]) else x }, "")
      doc <- body_text(doc, paste0(
        "Standardized and unstandardized structural path coefficients are presented in Table ", tbl_n + 1, "."))
      doc <- apa_table(doc, sp_disp, "Structural Path Coefficients",
                       note = "B = unstandardized coefficient; \u03b2 = standardized coefficient.")
    }
  }

  # ── Mediation ──────────────────────────────────────────────────────────────
  if (!is.null(rv$med_result) && is.null(rv$med_result$error) && !is.null(rv$med_result$table)) {
    doc <- heading(doc, "Mediation Analysis", 2)
    mres <- rv$med_result
    ci_desc <- if (isTRUE(mres$use_bootstrap))
      sprintf("95%% percentile bootstrap confidence intervals (%s resamples)", format(mres$n_bootstrap %||% NA, big.mark = ","))
    else "95% delta-method confidence intervals"
    doc <- body_text(doc, paste0(
      "Indirect and total effects were estimated with ", ci_desc, "; an effect whose interval excludes zero ",
      "is considered statistically significant. The estimates are presented in Table ", tbl_n + 1, "."))
    params <- tryCatch(lavaan::parameterEstimates(mres$fit, boot.ci.type = if (isTRUE(mres$use_bootstrap)) "perc" else "norm", level = .95),
                       error = function(e) NULL)
    rows <- if (!is.null(params)) params[params$op == ":=" & grepl("^(ind|tot|total_ind)", params$lhs), ] else NULL
    if (!is.null(rows) && nrow(rows)) {
      labs <- mres$effect_labels %||% character(0)
      med_disp <- data.frame(Effect = ifelse(rows$lhs %in% names(labs), labs[rows$lhs], rows$lhs),
                             b = rows$est, SE = rows$se,
                             `95% CI` = sprintf("[%s, %s]", num(rows$ci.lower, 3), num(rows$ci.upper, 3)),
                             p = rows$pvalue, check.names = FALSE, stringsAsFactors = FALSE)
    } else {
      med_disp <- mres$table[, setdiff(names(mres$table), "Sig"), drop = FALSE]
      names(med_disp) <- gsub("`", "", names(med_disp))
    }
    est_note <- if (!is.null(mres$switched_from) && isTRUE(mres$use_bootstrap))
      sprintf(" Because bootstrapping requires maximum likelihood estimation, this model was estimated by ML rather than %s%s.",
              mres$switched_from, if (length(rv$ordinal_cols)) ", treating the indicators as continuous" else "") else ""
    doc <- apa_table(doc, med_disp, "Indirect and Total Effects",
                     note = paste0("Unstandardized estimates. CI = confidence interval.", est_note))
  }

  # ── Moderation ─────────────────────────────────────────────────────────────
  if (!is.null(rv$modsem_result) && is.null(rv$modsem_result$error)) {
    doc <- heading(doc, "Latent Moderation Analysis", 2)
    mr <- rv$modsem_result
    if (!is.null(rv$multipath_result) || !is.null(mr)) cite("slupphaug2024")
    term <- tryCatch({
      prm <- extract_modsem_params(mr$fit)
      prm[prm$lhs == mr$y & prm$op == "~" & prm$rhs %in% interaction_terms(mr$x, mr$z), , drop = FALSE][1, ]
    }, error = function(e) NULL)
    est_txt <- if (!is.null(term) && nrow(term) && !is.na(term$est))
      sprintf(", b = %s, SE = %s, %s", num(term$est, 3), num(term$se %||% NA, 3), pval(term$pvalue %||% NA)) else ""
    used_txt <- if (!is.null(mr$n_total) && length(mr$n_used) == 1 && !is.na(mr$n_used) && mr$n_used < mr$n_total)
      sprintf(" Because the estimator requires complete data, the analysis used the %s participants with no missing values on the model's indicators (%s excluded).",
              format(mr$n_used, big.mark = ","), format(mr$n_total - mr$n_used, big.mark = ",")) else ""
    doc <- body_text(doc, sprintf(
      "The latent interaction of %s and %s on %s was estimated with the %s method%s.%s",
      mr$x %||% "X", mr$z %||% "Z", mr$y %||% "Y", toupper(mr$method %||% "qml"), est_txt, used_txt))

    if (!is.null(rv$simple_slopes) && is.null(rv$simple_slopes$error)) {
      ss <- rv$simple_slopes
      bfmt <- function(v) if (is.na(v)) NA_character_ else apa_num(v, 3)
      pfmt <- apa_p
      ss_disp <- data.frame(
        `Level of moderator` = c("Low (\u22121 SD)", "Mean", "High (+1 SD)"),
        b     = c(bfmt(ss$slope_low), bfmt(ss$slope_mean), bfmt(ss$slope_high)),
        SE    = c(bfmt(ss$se_low), bfmt(ss$se_mean), bfmt(ss$se_high)),
        p     = c(pfmt(ss$p_low), pfmt(ss$p_mean), pfmt(ss$p_high)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      doc <- body_text(doc, paste0(
        "Simple slopes at low, mean, and high levels of the moderator are presented in Table ", tbl_n + 1, "."))
      doc <- apa_table(doc, ss_disp, "Simple Slopes of the Focal Predictor at Levels of the Moderator",
                       note = "Unstandardized simple slopes of the focal predictor; the moderator is a latent variable with a mean of 0.")
    }

    if (!is.null(rv$multipath_result) && is.data.frame(rv$multipath_result) && nrow(rv$multipath_result) > 0) {
      mp_disp <- rv$multipath_result
      names(mp_disp) <- gsub("`", "", names(mp_disp))
      doc <- body_text(doc, paste0(
        "Results of the multi-path moderation screen are presented in Table ", tbl_n + 1, "."))
      doc <- apa_table(doc, mp_disp, "Multi-Path Moderation Test Results")
    }
  }

  # ── Invariance ─────────────────────────────────────────────────────────────
  if (!is.null(rv$invariance_result) && !is.null(rv$invariance_result$group_var)) {
    doc <- heading(doc, "Measurement Invariance", 2)
    cite("cheungrensvold2002")
    inv <- rv$invariance_result
    doc <- body_text(doc, paste0(
      "Measurement invariance across ", inv$group_var, " was tested using a sequential model comparison ",
      "approach (configural, metric, scalar, strict; Table ", tbl_n + 1, ")."))
    doc <- apa_table(doc, fmt_num_cols(inv$fit_table, 3), "Fit Indices for Invariance Models")
    if (!is.null(inv$diff_table)) {
      diff_disp <- inv$diff_table
      names(diff_disp) <- gsub("`", "", names(diff_disp))
      doc <- apa_table(doc, diff_disp, "Invariance Difference Tests (Δχ², ΔCFI, ΔRMSEA)",
                       note = paste(
                         "Primary criterion: a CFI drop of more than .01 indicates non-invariance (Cheung & Rensvold, 2002).",
                         "Δχ² shown for completeness only (N-sensitive)."))
    }
    if (!is.null(inv$conclusion)) doc <- body_text(doc, inv$conclusion)
  }

  # ── References ─────────────────────────────────────────────────────────────
  ref_pool <- list(
    rosseel2012 = "Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. Journal of Statistical Software, 48(2), 1–36. https://doi.org/10.18637/jss.v048.i02",
    slupphaug2024 = "Slupphaug, K. S., Mehmetoglu, M., & Mittner, M. (2024). modsem: An R package for estimating latent interactions and quadratic effects. Structural Equation Modeling: A Multidisciplinary Journal. https://doi.org/10.1080/10705511.2024.2417409",
    hubentler1999 = "Hu, L., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure analysis: Conventional criteria versus new alternatives. Structural Equation Modeling, 6(1), 1–55. https://doi.org/10.1080/10705519909540118",
    floracurran2004 = "Flora, D. B., & Curran, P. J. (2004). An empirical evaluation of alternative methods of estimation for confirmatory factor analysis with ordinal data. Psychological Methods, 9(4), 466–491. https://doi.org/10.1037/1082-989X.9.4.466",
    satorrabentler1994 = "Satorra, A., & Bentler, P. M. (1994). Corrections to test statistics and standard errors in covariance structure analysis. In A. von Eye & C. C. Clogg (Eds.), Latent variables analysis (pp. 399–419). Sage.",
    bollen1989 = "Bollen, K. A. (1989). Structural equations with latent variables. Wiley. https://doi.org/10.1002/9781118619179",
    cheungrensvold2002 = "Cheung, G. W., & Rensvold, R. B. (2002). Evaluating goodness-of-fit indexes for testing measurement invariance. Structural Equation Modeling, 9(2), 233–255. https://doi.org/10.1207/S15328007SEM0902_5",
    rodriguez2016 = "Rodriguez, A., Reise, S. P., & Haviland, M. G. (2016). Evaluating bifactor models: Calculating and interpreting statistical indices. Psychological Methods, 21(2), 137–150. https://doi.org/10.1037/met0000045",
    yung1999 = "Yung, Y.-F., Thissen, D., & McLeod, L. D. (1999). On the relationship between the higher-order factor model and the hierarchical factor model. Psychometrika, 64(2), 113–128. https://doi.org/10.1007/BF02294531",
    chenwestsousa2006 = "Chen, F. F., West, S. G., & Sousa, K. H. (2006). A comparison of bifactor and second-order models of quality of life. Multivariate Behavioral Research, 41(2), 189–225. https://doi.org/10.1207/s15327906mbr4102_5",
    reisebonifay2013 = "Reise, S. P., Bonifay, W. E., & Haviland, M. G. (2013). Scoring and modeling psychological measures in the presence of multidimensionality. Journal of Personality Assessment, 95(2), 129–140. https://doi.org/10.1080/00223891.2012.725437",
    kim2013 = "Kim, H. Y. (2013). Statistical notes for clinical researchers: Assessing normal distribution (2) using skewness and kurtosis. Restorative Dentistry & Endodontics, 38(1), 52–54. https://doi.org/10.5395/rde.2013.38.1.52",
    cronbach1951 = "Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. Psychometrika, 16(3), 297–334. https://doi.org/10.1007/BF02310555",
    nunnallybernstein1994 = "Nunnally, J. C., & Bernstein, I. H. (1994). Psychometric theory (3rd ed.). McGraw-Hill."
  )
  if (!is.null(rv$normality_result) && is.data.frame(rv$normality_result) &&
      "Z_sig" %in% names(rv$normality_result)) cite("kim2013")
  if (!is.null(rv$reliability_results) && is.data.frame(rv$reliability_results) &&
      is.null(rv$reliability_results$Error)) {
    cite("cronbach1951")
  }

  # Works cited in the Results (ref_pool) and in the Method (verified records), each once,
  # alphabetical by first author as APA requires.
  all_refs <- c(unlist(ref_pool[refs_used], use.names = FALSE), method_refs)
  doi_of <- tolower(sub(".*https://doi.org/", "", all_refs))
  all_refs <- all_refs[!duplicated(ifelse(grepl("https://doi.org/", all_refs), doi_of, all_refs))]
  if (length(all_refs) > 0) {
    doc <- officer::body_add_break(doc)
    doc <- heading(doc, "References", 1)
    for (txt in all_refs[order(tolower(all_refs))]) doc <- ref_par(doc, txt)
  }

  print(doc, target = out_path)
  docx_unnumber_headings(out_path)
  invisible(out_path)
}

# officer's template gives its Heading 1-3 styles outline numbering (Word shows "1", "1.1" before
# each heading). APA headings are not numbered, so the numbering is taken out of every heading
# style in the saved file; the styles themselves stay, for Word's navigation pane.
docx_unnumber_headings <- function(path) apaw_unnumber_headings(path)
