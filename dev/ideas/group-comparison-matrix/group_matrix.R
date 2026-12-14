# Interactive two-group comparison matrix: R side.
# Builds a standalone HTML file from widget_template.html. Needs only jsonlite.
#
# Two entry points:
#   group_matrix_data()           raw data + a grouping column -> correlations,
#                                 differences tested with Fisher's z
#   group_matrix_from_matrices()  matrices you already have (e.g. network edge
#                                 weights and NetworkComparisonTest p-values)
# Both return a list that group_matrix_html() turns into a page.

#' One group's correlations, p-values and pairwise n.
cor_parts <- function(x, method = "pearson") {
  k <- ncol(x)
  r <- stats::cor(x, use = "pairwise.complete.obs", method = method)
  n <- crossprod(!is.na(as.matrix(x)))
  p <- matrix(NA_real_, k, k)
  for (i in seq_len(k)) for (j in seq_len(k)) if (i != j)
    p[i, j] <- stats::cor.test(x[[i]], x[[j]], method = method, exact = FALSE)$p.value
  list(r = unname(r), p = unname(p), n = unname(n))
}

#' @param df     data frame
#' @param vars   numeric column names to correlate (2 or more)
#' @param group  name of the grouping column; must have exactly two levels
#' @param labels display names for `vars`
#' @param alpha  threshold for "the groups differ"
group_matrix_data <- function(df, vars, group, labels = vars, alpha = .05) {
  stopifnot(length(vars) >= 2, length(labels) == length(vars), all(c(vars, group) %in% names(df)))
  g <- droplevels(factor(df[[group]]))
  if (nlevels(g) != 2) stop("`group` must have exactly two levels, found ", nlevels(g))
  a <- cor_parts(df[g == levels(g)[1] & !is.na(g), vars])
  b <- cor_parts(df[g == levels(g)[2] & !is.na(g), vars])
  # Fisher's z test for two independent correlations. Diagonal is NaN by design.
  z <- (atanh(a$r) - atanh(b$r)) / sqrt(1 / (a$n - 3) + 1 / (b$n - 3))
  list(labels = labels, groups = levels(g), alpha = alpha,
       test = "Fisher's z test", a = a, b = b, full = cor_parts(df[vars]),
       pdiff = unname(2 * stats::pnorm(-abs(z))))
}

#' For values computed elsewhere. `a` and `b` are square symmetric matrices,
#' `pdiff` the matching matrix of p-values for the difference (NA = not tested).
group_matrix_from_matrices <- function(a, b, pdiff, groups, labels = colnames(a),
                                       alpha = .05, test = "the supplied test") {
  stopifnot(identical(dim(a), dim(b)), identical(dim(a), dim(pdiff)),
            length(groups) == 2, length(labels) == ncol(a))
  list(labels = labels, groups = groups, alpha = alpha, test = test,
       a = list(r = unname(a)), b = list(r = unname(b)), pdiff = unname(pdiff))
}

#' Write the page. `template` defaults to the file beside this script.
group_matrix_html <- function(x, file, title = "Correlations by group",
                              template = "widget_template.html") {
  json <- jsonlite::toJSON(x, auto_unbox = TRUE, digits = 6, na = "null")
  json <- gsub("</", "<\\/", json, fixed = TRUE)   # labels cannot close the <script>
  html <- paste(readLines(template, encoding = "UTF-8"), collapse = "\n")
  title <- gsub("<", "&lt;", gsub("&", "&amp;", title, fixed = TRUE), fixed = TRUE)
  html <- sub("__TITLE__", title, html, fixed = TRUE)
  html <- sub("__DATA__", json, html, fixed = TRUE)
  writeLines(enc2utf8(html), file, useBytes = TRUE)
  invisible(file)
}
