# Exploratory factor analysis: the number of factors, the loadings, and the scales it suggests.

campus_items <- function() {
  d <- load_example("campus")$df
  d$WEL4r <- reverse_item(d$WEL4r, 1, 5)
  d
}

test_that("parallel analysis finds the four planted factors, and the EFA puts every item on its own", {
  d <- campus_items()
  items <- efa_default_items(d)
  expect_equal(length(items), 16)                                  # the year-of-study column is not an item
  k <- efa_n_factors(d, items, ordinal_cols = items)
  expect_equal(k$parallel, 4)
  expect_equal(k$cor_type, "poly")
  res <- run_efa(d, items, k$suggested, ordinal_cols = items)
  sc <- efa_scales(res)
  expect_equal(length(sc), 4)
  expect_setequal(lapply(sc, sort), lapply(list(paste0("SUP", 1:4), paste0("EFF", 1:4), paste0("STR", 1:4),
                                                c(paste0("WEL", 1:3), "WEL4r")), sort))
  expect_true(all(efa_assignment(res)$Flag == ""))
  expect_true(is.matrix(res$phi) && all(dim(res$phi) == 4))
  titles <- vapply(explain_efa(res, k), `[[`, "", "title")
  expect_true(any(grepl("parallel analysis suggests 4", titles)))
  # Factorability, residuals, variance explained and reliability (Watkins, 2018).
  expect_gt(k$kmo, .70); expect_lt(k$bartlett[["p"]], .001)
  expect_match(titles[1], "^Factorability: KMO = \\.[0-9]{2}, Bartlett")
  expect_lt(res$rmsr, .05)
  expect_gt(res$common_variance, .3); expect_lt(res$common_variance, 1)
  om <- efa_omega(res)
  expect_length(om, 4); expect_true(all(om > .7 & om < 1))
  nb <- efa_neighbours(d, items, 4, ordinal_cols = items)
  expect_equal(nb$Factors, 3:5)
  expect_equal(nb$`Cross-loading`[nb$Factors == 4], 0)
  expect_gt(nb$`Factors with < 3 items`[nb$Factors == 5] + nb$`Without a salient loading`[nb$Factors == 5], 0)   # one too many
})

test_that("low communalities, thin factors and highly correlated factors are flagged", {
  L <- matrix(c(.70, .05,  .65, .10,  .62, .00,  .30, .10,  .05, .72,  .02, .66), ncol = 2, byrow = TRUE,
              dimnames = list(c("a", "b", "c", "d", "e", "f"), c("F1", "F2")))
  res <- list(loadings = L, nfactors = 2, rmsea = c(NA, NA, NA), tli = NA, rmsr = NA, common_variance = .4,
              communality = stats::setNames(c(.5, .45, .41, .1, .52, .44), rownames(L)),
              phi = matrix(c(1, .86, .86, 1), 2, dimnames = list(c("F1", "F2"), c("F1", "F2"))))
  k <- list(parallel = 2, map = 2, kaiser = 2, kmo = NA)
  f <- explain_efa(res, k)
  titles <- vapply(f, `[[`, "", "title")
  expect_true(any(grepl("Communality below .40: d", titles, fixed = TRUE)))
  expect_true(any(grepl("^F2: fewer than three items", titles)))
  expect_true(any(grepl("Factors correlate above .80: F2 and F1", titles, fixed = TRUE)))
})

test_that("cross-loadings and weak items are flagged and left out of the suggested scales", {
  L <- matrix(c(.70, .05,  .65, .10,  .45, .38,  .20, .15,  .05, .72,  .02, .66), ncol = 2, byrow = TRUE,
              dimnames = list(c("a", "b", "c", "d", "e", "f"), c("F1", "F2")))
  res <- list(loadings = L)
  a <- efa_assignment(res)
  expect_equal(a$Flag[a$Item == "c"], "Cross-loading")
  expect_equal(a$Flag[a$Item == "d"], "No salient loading")
  expect_equal(efa_scales(res), list(F1 = c("a", "b"), F2 = c("e", "f")))
})

test_that("a random half is reproducible and leaves the other half for the CFA", {
  s1 <- efa_split(101, TRUE); s2 <- efa_split(101, TRUE)
  expect_identical(s1, s2)
  expect_equal(length(s1$efa) + length(s1$holdout), 101)
  expect_length(intersect(s1$efa, s1$holdout), 0)
  expect_equal(efa_split(10)$holdout, integer(0))
})

test_that("the EFA runs from the Scales page, and its factors become the scales", {
  d <- campus_items()
  rv <- shiny::reactiveValues(df = d, df_original = d, variable_labels = NULL, ordinal_cols = names(d)[1:16],
    latent_vars = list(), custom_lvs = list(), hidden_vars = character(0), lv_expanded = character(0),
    decision_log = list(), specs = list(), reliability_results = NULL, cfa_fit = NULL, cfa_extra = character(0),
    hof_definitions = list(), factor_corr_settings = list(), factor_pair_settings = list(), estimator = "WLSMV")
  suppressWarnings(shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(efa_items = names(d)[1:16], efa_nfactors = "auto", efa_rotation = "oblimin", efa_fm = "minres",
                      efa_half = TRUE, run_efa_btn = 1)
    expect_equal(rv$efa_result$fit$nfactors, 4)
    expect_equal(length(rv$efa_result$split$efa), 210)
    session$setInputs(efa_use_btn = 1)
    expect_equal(length(rv$latent_vars), 4)
    expect_true(any(grepl("EFA", vapply(rv$decision_log, `[[`, "", "decision"))))
    session$setInputs(efa_holdout_btn = 1)
    expect_equal(nrow(rv$df), 210)                                  # the half the EFA did not see
  }))
})

test_that("the EFA is described in the Method section and tabled in the Word report", {
  d <- campus_items(); items <- names(d)[1:16]
  k <- efa_n_factors(d, items, items)
  rv <- list(df = d, latent_vars = list(), specs = list(), decision_log = list(), ordinal_cols = items,
             efa_result = list(fit = run_efa(d, items, 4, items), k = k, split = efa_split(nrow(d)), half = FALSE, n_total = nrow(d)))
  text <- methods_text(methods_sections(rv))
  expect_match(text, "An exploratory factor analysis of 16 items was run on the full sample (N = 420)", fixed = TRUE)
  expect_match(text, "parallel analysis on 100 random data sets (Horn, 1965)", fixed = TRUE)
  expect_match(text, "Kaiser-Meyer-Olkin measure of sampling adequacy (Kaiser, 1974) was .", fixed = TRUE)
  expect_false(grepl(")\\s*\\(", text))   # no back-to-back parentheses (APA)
  expect_match(text, "four factors were retained", fixed = TRUE)
  skip_if_not_installed("officer")
  path <- withr::local_tempfile(fileext = ".docx")
  generate_apa_report(rv, path)
  doc <- officer::docx_summary(officer::read_docx(path))$text
  expect_true("Exploratory Factor Analysis: Pattern Loadings" %in% doc)
})

test_that("the replication script refits the same EFA", {
  d <- campus_items(); items <- names(d)[1:16]
  rv <- list(df = d, latent_vars = list(), efa_result = list(fit = run_efa(d, items, 4, items), half = TRUE))
  script <- paste(generate_replication_script(rv), collapse = "\n")
  expect_match(script, "efa <- psych::fa(df[efa_rows, efa_items], nfactors = 4, rotate = \"oblimin\", fm = \"minres\", cor = \"poly\")", fixed = TRUE)
  expect_match(script, "set.seed(2026)", fixed = TRUE)
})

test_that("the empirical Kaiser criterion (Braeken & van Assen, 2017) and a communality-based sample-size note are reported", {
  set.seed(42); n <- 500
  f <- matrix(rnorm(n * 3), n)
  d <- as.data.frame(do.call(cbind, lapply(1:3, function(j) sapply(1:4, function(i) .75 * f[, j] + rnorm(n, sd = .66)))))
  names(d) <- paste0("i", 1:12)
  k <- efa_n_factors(d, names(d))
  expect_equal(k$ekc, 3L)
  # hand check of the reference values for the first eigenvalue: (1 + sqrt(p/n))^2 * p / p
  expect_gt(k$eigenvalues[1], (1 + sqrt(12 / k$n))^2)
  res <- run_efa(d, names(d), 3)
  f1 <- explain_efa(res, k)
  expect_match(f1$k$title, "empirical Kaiser criterion 3")
  expect_true("braeken_vanassen" %in% f1$k$refs)
  expect_null(f1$sample)                       # h2 about .56, N = 500: enough
  small <- d[1:120, ]
  ks <- efa_n_factors(small, names(small)); rs <- run_efa(small, names(small), 3)
  expect_match(explain_efa(rs, ks)$sample$title, "N = 120 with a mean communality of")
})
