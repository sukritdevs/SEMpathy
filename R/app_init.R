# Runtime constants shared by the SEMpathy app and its page modules.
is_lav <- function(x) inherits(x, "lavaan")
`%||%`  <- function(a, b) if (!is.null(a)) a else b

# Add a row-number column so users can always sort back to original order
add_row_order <- function(df) cbind(`#` = seq_len(nrow(df)), df)

# Standard DT options with original-order column
dt_with_order <- function(df, ...) {
  datatable(add_row_order(df),
    options = list(dom = "lfrtip", pageLength = 25,
                   order = list(list(0, "asc"))),  # sort by # col by default
    rownames = FALSE, ...)
}

style_sig <- function(dt_obj, col_name = "Sig") {
  formatStyle(dt_obj, col_name,
    color      = styleEqual(c("***","**","*","✗","—"),
                             c("#1b5e20","#1b5e20","#1b5e20","#c62828","#aaaaaa")),
    fontWeight = "bold"
  )
}

MODSEM_DESC <- list(
  qml     = "Quasi-Maximum Likelihood: approximates the interaction distribution. Fast and suitable for most models.",
  lms     = "Latent Moderated Structural Equations: exact distribution-analytic estimation via Gauss-Hermite integration. More accurate than QML but notably slower.",
  ca      = "Constrained Approach: uses reliability-based equality constraints on product indicators. Assumes multivariate normality.",
  dblcent = "Double Mean-Centering: mean-centers both item indicators and their products, reducing multicollinearity with main effects.",
  uca     = "Unconstrained Approach: product indicator variances estimated freely; more flexible than CA but potentially less efficient.",
  rca     = "Reliability-Corrected Approach: corrects for measurement error using supplied reliability coefficients.",
  pind    = "Product Indicators (raw): simplest PI method using uncentered cross-products. Sensitive to multicollinearity."
)
