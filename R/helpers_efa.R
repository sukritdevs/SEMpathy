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
EFA_RULES <- list(primary = .40, cross = .30,   # salient loading; a second loading this high is a cross-loading
                  min_items = 3,                 # fewer salient items per factor: overfactoring (Watkins, 2018)
                  communality = .40,             # lower: unrelated item or a missing factor (Costello & Osborne, 2005)
                  phi = .80,                     # higher factor correlation: poor discriminant validity (Watkins, 2018)
                  kmo = .50, kmo_good = .70)     # Kaiser (1974): below .50 unacceptable; .70 or more desired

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
    # 100 random data sets at least (Watkins, 2018); sim = FALSE resamples nothing, so this stays quick.
    utils::capture.output(res <- suppressWarnings(suppressMessages(psych::fa.parallel(r, n.obs = n, fa = "fa", plot = FALSE, n.iter = 100, sim = FALSE))))
    res
  }, error = function(e) NULL)
  pa_k <- if (!is.null(pa$nfact)) pa$nfact else NA_integer_
  map <- tryCatch(suppressWarnings(psych::VSS(r, n = min(max_k, length(items) - 1), n.obs = n, plot = FALSE)$map), error = function(e) NULL)
  map_k <- if (length(map)) which.min(map) else NA_integer_
  eig <- eigen(r, only.values = TRUE)$values
  # Empirical Kaiser criterion (Braeken & van Assen, 2017): each eigenvalue against a reference
  # that shrinks with the variance already explained, never below 1; the leading run above it
  # is retained. Recommended with parallel analysis by Goretzko et al. (2021); same formula as
  # EFAtools::efa_ekc().
  p <- length(eig)
  ekc_ref <- pmax((1 + sqrt(p / n))^2 * c(p, (p - cumsum(eig))[-p]) / (p:1), 1)
  ekc_k <- as.integer(sum(cumprod(eig > ekc_ref)))
  # Factorability: Bartlett's test of sphericity and the Kaiser-Meyer-Olkin measure (overall and per item).
  kmo <- tryCatch(psych::KMO(r), error = function(e) NULL)
  bart <- tryCatch(suppressWarnings(psych::cortest.bartlett(r, n = n)), error = function(e) NULL)
  list(parallel = pa_k, map = map_k, ekc = ekc_k, kaiser = sum(eig > 1), eigenvalues = eig, n = n, cor_type = cor_type,
       kmo = if (!is.null(kmo)) kmo$MSA else NA_real_, kmo_items = if (!is.null(kmo)) kmo$MSAi else NULL,
       bartlett = if (!is.null(bart)) c(chisq = bart$chisq, df = bart$df, p = bart$p.value) else NULL,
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
       rmsr = fit$rms %||% NA_real_,   # root mean square of the residual correlations
       variance = if (!is.null(fit$Vaccounted)) fit$Vaccounted["Proportion Var", ] else NULL,
       common_variance = mean(fit$communality),   # share of the items' variance the factors explain together
       r = if (cor_type == "poly") suppressWarnings(psych::polychoric(x, correct = 0)$rho) else stats::cor(x, use = "pairwise.complete.obs"))
}

# Omega for each suggested scale: a one-factor model of its items on the same correlations
# (polychoric for ordinal items, so an ordinal omega), omega = (sum l)^2 / ((sum l)^2 + sum(1 - l^2)).
efa_omega <- function(res) {
  sc <- efa_scales(res, min_items = 2)
  vapply(sc, function(items) {
    if (length(items) < 3) return(NA_real_)
    l <- tryCatch(as.numeric(suppressWarnings(psych::fa(res$r[items, items], nfactors = 1, n.obs = res$n, fm = "minres"))$loadings), error = function(e) NULL)
    if (is.null(l)) return(NA_real_)
    sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
  }, numeric(1))
}

# The solutions with one factor fewer and one more, side by side (Watkins, 2018; Costello &
# Osborne, 2005): the cleanest has salient loadings, few cross-loadings and no factor with
# fewer than three items.
efa_neighbours <- function(df, items, nfactors, ordinal_cols = character(0), rotation = "oblimin", fm = "minres") {
  ks <- unique(pmax(1L, pmin(c(nfactors - 1L, nfactors, nfactors + 1L), length(items) - 2L)))
  do.call(rbind, lapply(ks, function(k) {
    res <- tryCatch(run_efa(df, items, k, ordinal_cols, rotation, fm), error = function(e) NULL)
    if (is.null(res)) return(NULL)
    a <- efa_assignment(res)
    per <- table(factor(a$Factor[a$Flag == ""], levels = colnames(res$loadings)))
    data.frame(Factors = k, `Without a salient loading` = sum(a$Flag == "No salient loading"),
               `Cross-loading` = sum(a$Flag == "Cross-loading"), `Factors with < 3 items` = sum(per < EFA_RULES$min_items),
               RMSEA = res$rmsea[1], RMSR = res$rmsr, check.names = FALSE)
  }))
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
efa_scales <- function(res, min_items = 2) {
  a <- efa_assignment(res)
  a <- a[a$Flag == "", ]
  sc <- split(a$Item, a$Factor)
  Filter(function(items) length(items) >= min_items, sc)
}

explain_efa <- function(res, k) {
  a <- efa_assignment(res)
  out <- list()
  if (!is.na(k$kmo %||% NA)) {
    low_items <- names(k$kmo_items)[k$kmo_items < EFA_RULES$kmo]
    out$factorability <- finding(if (k$kmo < EFA_RULES$kmo) "attention" else if (k$kmo < EFA_RULES$kmo_good) "info" else "ok",
      sprintf("Factorability: KMO = %s%s", num0(k$kmo, 2),
              if (!is.null(k$bartlett)) sprintf(", Bartlett's \u03c7\u00b2(%d) = %s, %s", as.integer(k$bartlett[["df"]]), num(k$bartlett[["chisq"]], 2), pval(k$bartlett[["p"]])) else ""),
      paste0("KMO of .70 or more is desired and below .50 unacceptable.",
             if (length(low_items)) sprintf(" Items with KMO below .50: %s.", paste(low_items, collapse = ", ")) else ""),
      refs = c("kaiser_1974", "watkins_efa"), plain = "Whether the items correlate enough for a factor analysis to make sense.")
  }
  ekc <- k$ekc %||% NA_integer_
  out$k <- finding("info", sprintf("Number of factors: parallel analysis suggests %s, the empirical Kaiser criterion %s, the MAP test %s",
      if (is.na(k$parallel)) "none" else k$parallel, if (is.na(ekc)) "none" else ekc, if (is.na(k$map)) "none" else k$map),
    sprintf("%s eigenvalue%s above 1%s. %s factor%s extracted. The MAP test was developed for principal components, so it is a secondary check here.",
            k$kaiser, if (k$kaiser == 1) " is" else "s are",
            if (isTRUE(k$kaiser > suppressWarnings(max(k$parallel, ekc, k$map, na.rm = TRUE)))) " (that rule tends to suggest too many factors)" else "",
            res$nfactors, if (res$nfactors == 1) " was" else "s were"),
    refs = c("horn_1965", "braeken_vanassen", "velicer_1976", "goretzko"),
    plain = "Parallel analysis keeps factors that explain more than factors from random data would.")
  if (!is.na(res$rmsea[1])) out$fit <- finding(if (res$rmsea[1] <= .08) "ok" else "info",
    sprintf("RMSEA = %s, 90%% CI %s%s%s", num0(res$rmsea[1], 3), ci(res$rmsea[2], res$rmsea[3], 3, TRUE),
            if (!is.na(res$tli)) paste0(", TLI = ", num0(res$tli, 3)) else "",
            if (!is.na(res$rmsr %||% NA)) paste0(", RMSR = ", num0(res$rmsr, 3)) else ""),
    paste(sprintf("The factors explain %.0f%% of the items' variance together. Fit is a guide to whether the number of factors is enough, not a test of a theory; residual correlations (RMSR) near .05 or below suggest none is missing.",
            100 * res$common_variance),
      # Overfactoring: every extra factor improves fit, so fit that is better than expected for a correct
      # model points to factors that describe this sample's chance covariation.
      if (isTRUE(res$tli > 1) || isTRUE(res$rmsea[1] == 0 && res$nfactors > 1))
        "TLI above 1 or an RMSEA of 0 means the model fits better than a correct one would be expected to: there may be more factors than the data support. Try one factor fewer and compare."
      else "Each extra factor improves fit whether or not it is real, so fit cannot show that the number is right: take the smallest number that fits and that parallel analysis supports."),
    refs = "preacher_parsimony")
  weak <- a$Item[a$Flag == "No salient loading"]; cross <- a$Item[a$Flag == "Cross-loading"]
  if (length(weak)) out$weak <- finding("attention", sprintf("%d item%s without a loading of .40 or more: %s", length(weak),
    if (length(weak) == 1) "" else "s", paste(weak, collapse = ", ")),
    "Such items share little with the others; check their wording before dropping them.")
  if (length(cross)) out$cross <- finding("attention", sprintf("%d item%s load .30 or more on a second factor: %s", length(cross),
    if (length(cross) == 1) "" else "s", paste(cross, collapse = ", ")),
    "A cross-loading item does not belong clearly to one scale. It is left out of the suggested scales.")
  # Sample size depends on communalities and items per factor, not on a ratio of people to items
  # (Fabrigar et al., 1999, after MacCallum et al., 1999): about 100 suffice with communalities of
  # .70 or more and four or more items per factor, 200 or more with moderate (.40 to .70), and with
  # lower ones even 400 may not be enough.
  mh <- mean(res$communality); n_obs <- k$n %||% NA
  if (is.finite(mh) && is.finite(n_obs)) {
    need <- if (mh >= .70) 100 else if (mh >= .40) 200 else 400
    if (n_obs < need || mh < .40) out$sample <- finding("attention",
      sprintf("N = %s with a mean communality of %s", format(n_obs, big.mark = ","), num0(mh, 2)),
      if (mh < .40) "With communalities this low, loadings can be distorted even in samples of 400; check the solution in a second sample or the held-out half."
      else sprintf("With communalities between .40 and .70, about %s people or more are advised; treat the loadings as provisional.", need),
      refs = "fabrigar")
  }
  lowh <- names(res$communality)[res$communality < EFA_RULES$communality]
  if (length(lowh)) out$communality <- finding("attention", sprintf("Communality below .40: %s", paste(lowh, collapse = ", ")),
    "The factors explain little of these items: they may be unrelated to the others, or point to a factor that is missing.", refs = "costello_osborne")
  per <- table(factor(a$Factor[a$Flag == ""], levels = colnames(res$loadings)))
  thin <- names(per)[per < EFA_RULES$min_items]
  if (length(thin) && res$nfactors > 1) out$thin <- finding("attention",
    sprintf("%s: fewer than three items load on %s alone", paste(thin, collapse = ", "), if (length(thin) == 1) "it" else "each"),
    "A factor needs at least three salient items; fewer is a sign of too many factors. Compare the solution with one factor fewer.", refs = "watkins_efa")
  if (!is.null(res$phi)) {
    ph <- res$phi; ph[upper.tri(ph, diag = TRUE)] <- 0
    hi <- which(abs(ph) > EFA_RULES$phi, arr.ind = TRUE)
    if (nrow(hi)) out$phi <- finding("attention", sprintf("Factors correlate above .80: %s",
      paste(sprintf("%s and %s (r = %s)", rownames(ph)[hi[, 1]], colnames(ph)[hi[, 2]], num0(ph[hi], 2)), collapse = "; ")),
      "Such factors may not be distinct; a solution with fewer factors could describe the items as well.", refs = "watkins_efa")
  }
  out
}
