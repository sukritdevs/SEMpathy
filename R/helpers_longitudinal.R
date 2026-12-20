#' @include helpers_guidance.R
NULL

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
    Kind = if (x$from[1] == x$to[1]) "Carry-over" else "Spill-over",
    Estimate = mean(x$est), Beta = mean(x$std.all, na.rm = TRUE),
    p = if (nrow(x) == 1 || length(unique(round(x$est, 6))) == 1) x$pvalue[1] else NA_real_,
    stringsAsFactors = FALSE))
  out <- do.call(rbind, rows)
  out[order(out$Kind, out$From, out$To), ]
}