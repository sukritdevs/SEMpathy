#' @include helpers_guidance.R
NULL

# Exploratory factor analysis: how many factors, and which items load on which.
#
# EFA is optional. With an established questionnaire or item sets fixed by theory, go straight to
# the CFA: an EFA followed by a CFA of its structure on the same people capitalises on chance,
# and the CFA then confirms little (Fabrigar et al., 1999). EFA earns its place for a new or
# translated scale, an unknown structure, or CFA misfit that the theory cannot explain; then
# ideally on one random half of the sample, with the CFA on the other half.

EFA_ROTATIONS <- c("Oblimin (oblique)" = "oblimin", "Geomin (oblique)" = "geominQ", "Promax (oblique)" = "promax",
                   "Varimax (orthogonal)" = "varimax")
EFA_EXTRACTIONS <- c("Minimum residual" = "minres", "Maximum likelihood" = "ml")
EFA_RULES <- list(primary = .40, cross = .30)   # salient loading; a second loading this high is a cross-loading

# Items offered for the EFA: the confirmed scales' items if there are any, otherwise every numeric
# column that is not an id or a constant.
efa_default_items <- function(df, latent_vars = list()) {
  items <- intersect(unlist(latent_vars, use.names = FALSE), names(df))
  if (length(items) >= 3) return(items)
  num <- names(df)[vapply(df, is.numeric, logical(1))]
  Filter(function(col) { x <- df[[col]]; k <- length(unique(stats::na.omit(x))); k > 1 && k < nrow(df) * .9 }, num)
}

# The rows the EFA is run on. With `half = TRUE` a random half (fixed seed), the rest held out for the CFA.
efa_split <- function(n, half = FALSE, seed = 2026) {
  if (!half) return(list(efa = seq_len(n), holdout = integer(0)))
  set.seed(seed)
  efa <- sort(sample.int(n, floor(n / 2)))
  list(efa = efa, holdout = setdiff(seq_len(n), efa))
}

.efa_cor_type <- function(df, items, ordinal_cols) if (length(intersect(items, ordinal_cols))) "poly" else "cor"

# Evidence on the number of factors: parallel analysis (Horn, 1965) and the minimum average
# partial test (Velicer, 1976). Eigenvalues above 1 are shown only because people ask for them;
# that rule overestimates the number of factors.
efa_n_factors <- function(df, items, ordinal_cols = character(0), max_k = 8) {
  x <- df[, items, drop = FALSE]
  cor_type <- .efa_cor_type(df, items, ordinal_cols)
  r <- if (cor_type == "poly") suppressWarnings(psych::polychoric(x, correct = 0)$rho) else stats::cor(x, use = "pairwise.complete.obs")
  n <- sum(stats::complete.cases(x))
  pa <- tryCatch({
    res <- NULL
    utils::capture.output(res <- suppressWarnings(suppressMessages(psych::fa.parallel(r, n.obs = n, fa = "fa", plot = FALSE, n.iter = 20, sim = FALSE))))
    res
  }, error = function(e) NULL)
  pa_k <- if (!is.null(pa$nfact)) pa$nfact else NA_integer_
  map <- tryCatch(suppressWarnings(psych::VSS(r, n = min(max_k, length(items) - 1), n.obs = n, plot = FALSE)$map), error = function(e) NULL)
  map_k <- if (length(map)) which.min(map) else NA_integer_
  eig <- eigen(r, only.values = TRUE)$values
  list(parallel = pa_k, map = map_k, kaiser = sum(eig > 1), eigenvalues = eig, n = n, cor_type = cor_type,
       suggested = if (!is.na(pa_k)) pa_k else if (!is.na(map_k)) map_k else 1L)
}

run_efa <- function(df, items, nfactors, ordinal_cols = character(0), rotation = "oblimin", fm = "minres") {
  stopifnot(length(items) >= 3, nfactors >= 1, nfactors < length(items))
  x <- df[, items, drop = FALSE]
  cor_type <- .efa_cor_type(df, items, ordinal_cols)
  rot <- if (nfactors == 1) "none" else rotation
  fit <- suppressWarnings(suppressMessages(psych::fa(x, nfactors = nfactors, rotate = rot, fm = fm, cor = cor_type, missing = FALSE)))
  L <- unclass(fit$loadings)
  colnames(L) <- paste0("F", seq_len(ncol(L)))
  phi <- if (!is.null(fit$Phi)) { p <- fit$Phi; dimnames(p) <- list(colnames(L), colnames(L)); p } else NULL
  list(loadings = L, communality = fit$communality, phi = phi, nfactors = nfactors, rotation = rot, fm = fm,
       cor_type = cor_type, n = fit$n.obs %||% sum(stats::complete.cases(x)), items = items,
       rmsea = unname(fit$RMSEA[1:3]), tli = fit$TLI %||% NA_real_, bic = fit$BIC %||% NA_real_,
       variance = if (!is.null(fit$Vaccounted)) fit$Vaccounted["Proportion Var", ] else NULL)
}

# Which factor each item belongs to, with the items that need a decision flagged.
efa_assignment <- function(res, primary = EFA_RULES$primary, cross = EFA_RULES$cross) {
  L <- res$loadings
  out <- data.frame(Item = rownames(L), stringsAsFactors = FALSE)
  out$Factor <- colnames(L)[apply(abs(L), 1, which.max)]
  out$Loading <- L[cbind(seq_len(nrow(L)), apply(abs(L), 1, which.max))]
  second <- apply(abs(L), 1, function(v) if (length(v) > 1) sort(v, decreasing = TRUE)[2] else 0)
  out$Flag <- ifelse(abs(out$Loading) < primary, "No salient loading",
              ifelse(second >= cross, "Cross-loading", ""))
  out
}

# Factor -> items, for items with a salient loading and no cross-loading; the scales the EFA suggests.
efa_scales <- function(res) {
  a <- efa_assignment(res)
  a <- a[a$Flag == "", ]
  sc <- split(a$Item, a$Factor)
  Filter(function(items) length(items) >= 2, sc)
}

explain_efa <- function(res, k) {
  a <- efa_assignment(res)
  out <- list(finding("info", sprintf("Number of factors: parallel analysis suggests %s, the MAP test %s",
      if (is.na(k$parallel)) "none" else k$parallel, if (is.na(k$map)) "none" else k$map),
    sprintf("%s eigenvalue%s above 1%s. %s factor%s extracted.",
            k$kaiser, if (k$kaiser == 1) " is" else "s are",
            if (isTRUE(k$kaiser > suppressWarnings(max(k$parallel, k$map, na.rm = TRUE)))) " (that rule tends to suggest too many factors)" else "",
            res$nfactors, if (res$nfactors == 1) " was" else "s were"),
    refs = c("horn_1965", "velicer_1976"),
    plain = "Parallel analysis keeps factors that explain more than factors from random data would."))
  if (!is.na(res$rmsea[1])) out$fit <- finding(if (res$rmsea[1] <= .08) "ok" else "info",
    sprintf("RMSEA = %s, 90%% CI %s%s", num0(res$rmsea[1], 3), ci(res$rmsea[2], res$rmsea[3], 3, TRUE),
            if (!is.na(res$tli)) paste0(", TLI = ", num0(min(res$tli, 1), 3)) else ""),
    "Fit of the exploratory model; a guide to whether the number of factors is enough, not a test of a theory.")
  weak <- a$Item[a$Flag == "No salient loading"]; cross <- a$Item[a$Flag == "Cross-loading"]
  if (length(weak)) out$weak <- finding("attention", sprintf("%d item%s without a loading of .40 or more: %s", length(weak),
    if (length(weak) == 1) "" else "s", paste(weak, collapse = ", ")),
    "Such items share little with the others; check their wording before dropping them.")
  if (length(cross)) out$cross <- finding("attention", sprintf("%d item%s load .30 or more on a second factor: %s", length(cross),
    if (length(cross) == 1) "" else "s", paste(cross, collapse = ", ")),
    "A cross-loading item does not belong clearly to one scale. It is left out of the suggested scales.")
  out
}
