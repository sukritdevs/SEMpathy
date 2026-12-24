# SEMpathy's own functions against values printed in the publications of the packages it wraps,
# or in methods papers that analysed data bundled with R packages. Each block names the source,
# page or table, and the published numbers are copied from it (read 2026-12-24/25). Tolerances
# allow for the published rounding (three decimals unless the source prints fewer).

# Absolute difference within half a unit of the last printed decimal (plus a little), so a value
# printed as .071 accepts .0705 to .0715.
pub <- function(x, value, tol = .0006) {
  x <- unname(as.numeric(x)); expect_length(x, length(value))
  expect_true(all(abs(x - value) <= tol), info = sprintf("got %s, published %s", paste(signif(x, 5), collapse = " "), paste(value, collapse = " ")))
}

test_that("Rosseel (2012, JSS 48(2), pp. 14-16): Holzinger-Swineford three-factor CFA", {
  hs <- lavaan::HolzingerSwineford1939
  m <- build_model_string(list(visual = paste0("x", 1:3), textual = paste0("x", 4:6), speed = paste0("x", 7:9)))
  fit <- fit_cfa(m, hs, character(0), "ML", "listwise")
  fi <- get_fit_indices(fit)
  pub(fi$chisq, 85.306); expect_equal(as.integer(fi$df), 24L)
  pub(fi$cfi, .931); pub(fi$tli, .896); pub(fi$rmsea, .092)
  pub(fi$rmsea_lower, .071); pub(fi$rmsea_upper, .114); pub(fi$srmr, .065)
  pub(fi$aic, 7517.490, .01); pub(fi$bic, 7595.339, .01)
  pe <- lavaan::parameterEstimates(fit); ld <- pe[pe$op == "=~", ]
  pub(ld$est, c(1, .553, .729, 1, 1.113, .926, 1, 1.180, 1.082))
  pub(ld$se[c(2, 3, 5, 6, 8, 9)], c(.100, .109, .065, .055, .165, .151))
  cv <- pe[pe$op == "~~" & pe$lhs != pe$rhs, ]
  pub(cv$est, c(.408, .262, .173))
})

test_that("Rosseel (2012, JSS 48(2), pp. 19-20): Political Democracy SEM (Bollen, 1989)", {
  m <- "ind60 =~ x1 + x2 + x3
        dem60 =~ y1 + y2 + y3 + y4
        dem65 =~ y5 + y6 + y7 + y8
        dem60 ~ ind60
        dem65 ~ ind60 + dem60
        y1 ~~ y5
        y2 ~~ y4 + y6
        y3 ~~ y7
        y4 ~~ y8
        y6 ~~ y8"
  fit <- fit_sem_model(m, lavaan::PoliticalDemocracy, character(0), "ML", "listwise")
  fi <- get_fit_indices(fit)
  pub(fi$chisq, 38.125); expect_equal(as.integer(fi$df), 35L); pub(fi$pvalue, .329)
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE); rg <- pe[pe$op == "~", ]
  pub(rg$est, c(1.483, .572, .837)); pub(rg$se, c(.399, .221, .098))
  pub(rg$std.all, c(.447, .182, .885))
  ld <- pe[pe$op == "=~", ]
  pub(ld$est, c(1, 2.180, 1.819, 1, 1.257, 1.058, 1.265, 1, 1.186, 1.280, 1.266))
})

test_that("Hirschfeld & von Brachel (2014, PARE 19(7)): invariance across schools, Holzinger-Swineford", {
  m <- build_model_string(list(visual = paste0("x", 1:3), textual = paste0("x", 4:6), speed = paste0("x", 7:9)))
  inv <- run_invariance_tests(m, lavaan::HolzingerSwineford1939, "school", character(0), "ML", "listwise")
  s <- summarise_invariance(inv)
  ft <- s$fit_table
  pub(ft$ChiSq, c(115.851, 124.044, 164.103, 181.511))
  expect_equal(ft$df, c(48L, 54L, 60L, 69L))
  pub(ft$CFI, c(.923, .921, .882, .873)); pub(ft$RMSEA, c(.097, .093, .107, .104))
  pub(ft$BIC, c(7706.822, 7680.771, 7686.588, 7652.632), .1)
  dt <- s$diff_table
  pub(dt[["Δχ²"]][1:2], c(8.192, 40.059), .002)
  pub(-dt[["ΔCFI"]][1:2], c(.002, .038), .0015)
})

test_that("modsem: oneInt and TPB with LMS and QML, against the package documentation (modsem.org, 'LMS and QML', built with modsem 1.0.25)", {
  # The 2024 paper (modsem 1.0.3) printed standardized Y ~ X, Z, X:Z = .432, .369, .460, R2 = .607 and
  # D(1) = 671.32 for QML on oneInt; the current documentation prints .427, .367, .459, R2 = .599 and
  # D(1) = 676.46, which also follow by hand from the unstandardized estimates and latent (co)variances.
  # The current values are tested.
  m <- "X =~ x1 + x2 + x3\nY =~ y1 + y2 + y3\nZ =~ z1 + z2 + z3\nY ~ X + Z + X:Z"
  yrows <- function(fit, y, rhs) { pe <- modsem::parameter_estimates(fit); r <- pe[pe$op == "~" & pe$lhs == y, ]; r[match(rhs, r$rhs), ] }
  q <- run_modsem(m, modsem::oneInt, "qml")
  pub(yrows(q, "Y", c("X", "Z", "X:Z"))$est, c(.673, .569, .719))
  h0 <- modsem_h0_test(q, "Y")
  pub(h0$D, 676.46, .006); expect_equal(h0$df, 1); pub(h0$r2_h1, .599); pub(h0$r2_h0, .395)
  qr <- run_modsem(m, modsem::oneInt, "qml", robust_se = TRUE)
  pub(yrows(qr, "Y", c("X", "Z", "X:Z"))$std.error, c(.032, .031, .028))
  l <- run_modsem(m, modsem::oneInt, "lms")
  r <- yrows(l, "Y", c("X", "Z", "X:Z"))
  pub(r$est, c(.673, .569, .718)); pub(r$std.error, c(.031, .030, .028))
  st <- modsem::standardized_estimates(l); st <- st[st$op == "~" & st$lhs == "Y", ]
  pub(st$est[match(c("X", "Z", "X:Z"), st$rhs)], c(.427, .367, .459))
  pub(modsem_h0_test(l, "Y")$D, 676.56, .02)    # documentation built with 1.0.25

  tpb <- "ATT =~ att1 + att2 + att3 + att4 + att5\nSN =~ sn1 + sn2\nPBC =~ pbc1 + pbc2 + pbc3
          INT =~ int1 + int2 + int3\nBEH =~ b1 + b2\nINT ~ ATT + SN + PBC\nBEH ~ INT + PBC\nBEH ~ INT:PBC"
  # LMS (32 nodes) and QML agree to the third decimal in the documentation (SN .176 / .177).
  for (fit in list(run_modsem(tpb, modsem::TPB, "qml"), run_modsem(tpb, modsem::TPB, "lms", nodes = 32))) {
    pub(yrows(fit, "INT", c("ATT", "SN", "PBC"))$est, c(.213, .1765, .217), .0011)
    pub(yrows(fit, "BEH", c("PBC", "INT", "INT:PBC"))$est, c(.232, .189, .205), .0011)
    pub(modsem_h0_test(fit, "BEH")$D, if (inherits(fit, "modsem_qml")) 134.34 else 134.41, .1)
  }
})

test_that("McNeish (2018, Psychological Methods 23(3), Table 4): coefficient alpha of the bfi subscales", {
  d <- psych::bfi
  rev6 <- function(x) 7 - x
  for (v in c("A1", "C4", "C5", "E1", "E2", "O2", "O5")) d[[v]] <- rev6(d[[v]])
  sc <- list(Agreeableness = paste0("A", 1:5), Conscientiousness = paste0("C", 1:5),
             Extraversion = paste0("E", 1:5), Neuroticism = paste0("N", 1:5), Openness = paste0("O", 1:5))
  # McNeish's values are psych's standardized alpha (from correlations); SEMpathy reports raw alpha
  # (from covariances), as Cronbach defined it, so both are checked: the app against psych's raw
  # alpha, and the standardized alpha of the same items against the table.
  r <- run_reliability(d, sc, "alpha")
  raw <- vapply(sc, function(i) psych::alpha(d[i], warnings = FALSE)$total$raw_alpha, 0)
  pub(r$Alpha, raw, 1e-6)
  std <- vapply(sc, function(i) psych::alpha(d[i], warnings = FALSE)$total$std.alpha, 0)
  pub(std, c(.71, .73, .76, .81, .61), .006)
})

# Data published alongside a paper but not shipped in an R package: downloaded once into a cache
# outside the repository (no redistribution), and the test is skipped when offline.
published_data <- function(file, url) {
  dir <- file.path(tools::R_user_dir("SEMpathy", "cache"), "published-data"); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, file)
  if (!file.exists(path)) {
    testthat::skip_if_offline()
    ok <- tryCatch(utils::download.file(url, path, quiet = TRUE, mode = "wb") == 0, error = function(e) FALSE)
    if (!isTRUE(ok)) { unlink(path); testthat::skip(paste("could not download", url)) }
  }
  path
}

test_that("lavaan tutorial, 'Growth curves' (lavaan.ugent.be, lavaan 0.7-4): linear growth on Demo.growth", {
  res <- fit_growth(lavaan::Demo.growth, list(t = paste0("t", 1:4)), "linear", estimator = "ML", missing = "listwise")
  fi <- get_fit_indices(res$fit)
  pub(fi$chisq, 8.069); expect_equal(as.integer(fi$df), 5L)
  pe <- lavaan::parameterEstimates(res$fit)
  g <- function(l, op, r) pe[pe$lhs == l & pe$op == op & pe$rhs == r, ]
  pub(c(g("i_t", "~1", "")$est, g("s_t", "~1", "")$est), c(.615, 1.006))
  pub(c(g("i_t", "~~", "i_t")$est, g("s_t", "~~", "s_t")$est, g("i_t", "~~", "s_t")$est), c(1.932, .587, .618))
  pub(c(g("i_t", "~1", "")$se, g("s_t", "~1", "")$se), c(.077, .042))
})

test_that("lavaan tutorial, 'Mediation' (lavaan.ugent.be): the seeded example through SEMpathy's mediation model", {
  set.seed(1234)
  X <- rnorm(100); M <- 0.5 * X + rnorm(100); Y <- 0.7 * M + rnorm(100)
  d <- data.frame(X = X, Y = Y, M = M)
  res <- run_mediation_sem("", d, character(0), "ML", "listwise", list(list(type = "simple", x = "X", m = "M", y = "Y")),
                           use_bootstrap = FALSE)
  pe <- lavaan::parameterEstimates(res$fit)
  reg <- function(y, x) pe[pe$op == "~" & pe$lhs == y & pe$rhs == x, ]
  pub(c(reg("Y", "X")$est, reg("M", "X")$est, reg("Y", "M")$est), c(.036, .474, .788))
  pub(res$table$Estimate[res$table$Effect == "ind1"], .374); pub(res$table$SE[res$table$Effect == "ind1"], .092)
  pub(res$table$Estimate[res$table$Effect == "tot1"], .410); pub(res$table$SE[res$table$Effect == "tot1"], .125)
})

test_that("Mulder & Hamaker (2021, SEM 28(4), p. 642): RI-CLPM on their simulated sleep/anxiety data", {
  f <- published_data("RICLPM.dat", "https://raw.githubusercontent.com/JeroenDMulder/RI-CLPM/master/data/RICLPM.dat")
  d <- utils::read.table(f, col.names = c(paste0("x", 1:5), paste0("y", 1:5)))
  r <- fit_panel_models(d, list(x = paste0("x", 1:5), y = paste0("y", 1:5)), stationary = TRUE, estimator = "ML", missing = "listwise")
  ti <- as.data.frame(r$time_invariance)
  pub(ti$Chisq, c(25.81, 90.97), .006); expect_equal(ti$Df, c(21, 33))   # free, then equal lagged effects
  pub(ti[["Chisq diff"]][2], 65.16, .006); expect_equal(ti[["Df diff"]][2], 12)
})

test_that("psych overview vignette (Revelle): two-factor minres/oblimin EFA of bfi[1:10] and alpha of attitude", {
  res <- run_efa(psych::bfi, names(psych::bfi)[1:10], 2, character(0), "oblimin", "minres")
  L <- unclass(res$loadings)
  agree <- which.max(colSums(abs(L[paste0("A", 1:5), ])))   # psych's MR2
  consc <- 3 - agree
  pub(abs(L[paste0("A", 1:5), agree]), c(.41, .68, .76, .44, .60), .0051)
  pub(abs(L[paste0("C", 1:5), consc]), c(.57, .64, .54, .65, .56), .0051)
  pub(res$communality[paste0("A", 1:5)], c(.15, .46, .56, .25, .37), .0051)
  pub(abs(res$phi[1, 2]), .32, .0051)
  a <- run_reliability(datasets::attitude, list(all = names(datasets::attitude)), "alpha")
  pub(a$Alpha, .84, .0051)
})

test_that("Ghisletta & McArdle (2012, SEM 19(4)): latent curve models on the WISC verbal scores", {
  # The WISC data (Osborne & Suddick, 1972; N = 204, verbal scores in grades 1, 2, 4, 6) as distributed by
  # Penn State's QuantDev group; downloaded at test time, not redistributed. The paper's own copy (the first
  # author's website) is no longer online; this file reproduces the paper's moment matrix exactly (means below).
  d <- utils::read.csv(published_data("wisc3raw.csv", "https://quantdev.ssri.psu.edu/sites/qdev/files/wisc3raw.csv"))
  v <- c("verb1", "verb2", "verb4", "verb6")
  expect_equal(nrow(d), 204L); pub(colMeans(d[v]), c(19.58505, 25.41534, 32.60775, 43.74990), 6e-6)
  s <- list(verbal = v); tm <- c(0, 1, 3, 5)
  # Linear curve, equal residual variances (the paper's lavaan output): chi2(8) = 79.175, with
  # means, variances and SEs. Built with the app's syntax builder.
  eq <- lavaan::growth(build_growth_model(s, "linear", tm, equal_residuals = TRUE), data = d)
  pub(lavaan::fitMeasures(eq, "chisq"), 79.175); expect_equal(unname(lavaan::fitMeasures(eq, "df")), 8)
  pe <- lavaan::parameterEstimates(eq)
  g <- function(l, o, r = "") pe[pe$lhs == l & pe$op == o & pe$rhs == r, c("est", "se")]
  est <- rbind(g("i_verbal", "~1"), g("s_verbal", "~1"), g("i_verbal", "~~", "i_verbal"), g("s_verbal", "~~", "s_verbal"),
               g("i_verbal", "~~", "s_verbal"), g("verb1", "~~", "verb1"))
  pub(est$est, c(19.824, 4.673, 19.853, 1.529, 3.093, 12.828)); pub(est$se, c(.367, .108, 2.771, .245, .590, .898))
  # fit_growth: the equal-residuals test for the linear curve reports the same 79.175 (8)
  lin <- fit_growth(d, s, "linear", times = tm, estimator = "ML", missing = "listwise")
  pub(lin$lrt_residuals$Chisq, 79.175); expect_equal(lin$lrt_residuals$Df, 8)
  # Latent basis (sem output): chi2(6) = 22.504 with equal residuals, chi2(3) = 5.8957 with free ones, LR 16.609 (3).
  fr <- fit_growth(d, s, "free", estimator = "ML", missing = "listwise")
  pub(lavaan::fitMeasures(fr$fit, "chisq"), 5.8957, .0006); expect_equal(unname(lavaan::fitMeasures(fr$fit, "df")), 3)
  pub(fr$lrt_residuals$Chisq, 22.504); pub(fr$lrt_residuals$`Chisq diff`, 16.609)
  # The paper fixes the grade-2 loading to 1 (basis 0, 1, 2.2585, 4.2172); the app fixes the last to 1, so
  # loadings divide by 4.2172 and the slope mean, variance and covariance scale by it. Residual and intercept
  # parameters do not change.
  pe <- lavaan::parameterEstimates(fr$fit)
  pub(pe$est[pe$op == "=~" & pe$lhs == "s_verbal" & pe$rhs %in% c("verb2", "verb4")], c(1, 2.2585) / 4.2172, .0001)
  pub(pe$est[pe$op == "~~" & pe$lhs %in% v], c(9.9738, 9.7037, 9.2191, 25.3379), .0006)
  pub(c(pe$est[pe$op == "~1" & pe$lhs == "i_verbal"], pe$est[pe$op == "~~" & pe$lhs == "i_verbal" & pe$rhs == "i_verbal"]),
      c(19.6342, 21.2545), .0006)
  pub(pe$est[pe$op == "~1" & pe$lhs == "s_verbal"], 5.7337 * 4.2172, .005)
  pub(pe$est[pe$op == "~~" & pe$lhs == "s_verbal" & pe$rhs == "s_verbal"], 1.6916 * 4.2172^2, .02)
  pub(pe$est[pe$op == "~~" & pe$lhs == "i_verbal" & pe$rhs == "s_verbal"], 3.5735 * 4.2172, .005)
})
