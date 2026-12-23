#' @include app_init.R
NULL

# Number and result formatting in the conventions of the field (APA 7): statistics that cannot
# exceed 1 in absolute value (p, r, beta, R2, CFI, RMSEA, SRMR) without a leading zero,
# unbounded ones (estimates, SEs, z, chi-square) with it.

# 0.0456 -> ".046"; -0.5 -> "-.500"
num0 <- function(x, digits = 3) {
  if (length(x) != 1) return(vapply(x, num0, "", digits = digits))
  if (is.null(x) || is.na(x)) return("\u2014")
  s <- formatC(round(x, digits) + 0, format = "f", digits = digits)   # + 0 turns -0 into 0
  s <- sub("^(-?)0\\.", "\\1.", s)
  sub("^-", "\u2212", s)
}
num <- function(x, digits = 2) {
  if (length(x) != 1) return(vapply(x, num, "", digits = digits))
  if (is.null(x) || is.na(x)) return("\u2014")
  sub("^-", "\u2212", formatC(round(x, digits) + 0, format = "f", digits = digits, big.mark = ","))
}
# "p < .001", "p = .042"
pval <- function(p) {
  if (is.null(p) || is.na(p)) return("p not available")
  if (p < .001) "p < .001" else paste("p =", num0(p, 3))
}
ci <- function(lower, upper, digits = 2, bounded = FALSE) {
  f <- if (bounded) num0 else num
  sprintf("[%s, %s]", f(lower, digits), f(upper, digits))
}

# One line of fit indices as reported in a Results section.
apa_fit <- function(fi) {
  if (isFALSE(fi$converged)) return("The model did not converge.")
  parts <- c(
    if (!is.na(fi$chisq %||% NA)) sprintf("\u03c7\u00b2(%s) = %s, %s", format(round(fi$df)), num(fi$chisq), pval(fi$pvalue)),
    if (!is.na(fi$cfi %||% NA)) paste("CFI =", num0(fi$cfi)),
    if (!is.na(fi$tli %||% NA)) paste("TLI =", num0(fi$tli)),
    if (!is.na(fi$rmsea %||% NA)) paste0("RMSEA = ", num0(fi$rmsea),
      if (!is.na(fi$rmsea_lower %||% NA)) paste0(", 90% CI ", ci(fi$rmsea_lower, fi$rmsea_upper, 3, TRUE)) else ""),
    if (!is.na(fi$srmr %||% NA)) paste(fi$srmr_label %||% "SRMR", "=", num0(fi$srmr)))
  paste(parts, collapse = ", ")
}

# Copy-ready text for a manuscript, with a copy button.
apa_line <- function(text, label = "Report") {
  div(class = "sem-apa",
    span(class = "sem-apa-label", label),
    tags$code(text),
    tags$button(type = "button", class = "btn btn-link btn-sm sem-copy", `data-copy` = text,
                onclick = "SEMpathy.copy(this)", "Copy"))
}

# Parameter table in the layout of lavaan's parameterEstimates() / Mplus output:
# Parameter, Estimate, SE, z, p, 95% CI, Std.all. `ops` selects the parameter types.
param_table <- function(fit, ops = c("=~", "~"), labels = NULL) {
  p <- tryCatch(lavaan::parameterEstimates(fit, standardized = TRUE, ci = TRUE), error = function(e) safe_estimates(fit))
  p <- p[p$op %in% ops, , drop = FALSE]
  if (!nrow(p)) return(NULL)
  show <- function(x) display_variable_labels(x, labels)
  col <- function(name) if (is.null(p[[name]])) rep(NA_real_, nrow(p)) else p[[name]]
  # Fixed parameters (marker loadings) have no SE, z, p or interval, as in lavaan's output.
  fixed <- !is.na(col("se")) & col("se") == 0
  for (name in c("se", "z", "pvalue", "ci.lower", "ci.upper")) if (!is.null(p[[name]])) p[[name]][fixed] <- NA
  data.frame(
    Parameter = paste(p$lhs, p$op, show(p$rhs)),
    Estimate = round(col("est"), 3), SE = round(col("se"), 3), z = round(col("z"), 2),
    p = vapply(col("pvalue"), function(v) if (is.na(v)) "\u2014" else if (v < .001) "< .001" else num0(v, 3), ""),
    `95% CI` = ifelse(is.na(col("ci.lower")), "\u2014", sprintf("[%s, %s]", num(col("ci.lower"), 3), num(col("ci.upper"), 3))),
    Std.all = round(col("std.all"), 3),
    check.names = FALSE, stringsAsFactors = FALSE)
}

param_dt <- function(table, page = 50) {
  if (is.null(table)) return(datatable(data.frame(Note = "No parameters of this type."), options = list(dom = "t"), rownames = FALSE))
  datatable(table, rownames = FALSE, class = "display compact sem-param-table",
            options = list(dom = if (nrow(table) > page) "ftip" else "t", pageLength = page, ordering = TRUE,
                           columnDefs = list(list(className = "dt-right", targets = 1:(ncol(table) - 1)))))
}
