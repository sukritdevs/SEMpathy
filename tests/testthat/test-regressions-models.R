# One test per defect found in the 2026-12-14 testing pass. Each states what used to
# happen; all use simulated data with a known answer.
# Split over three files (with helper-regressions.R) only so that they can run side by side.

test_that("ordinal invariance still passes when only the latent mean differs", {
  inv <- run_inv(sim_dif(mean_diff = .8))
  summ <- suppressWarnings(summarise_invariance(inv))
  expect_equal(interpret_invariance(summ$diff_table)$supported, "Strict")
  pt <- lavaan::parTable(inv$scalar)
  expect_gt(pt$est[pt$op == "~1" & pt$lhs == "F" & pt$group == 2], .5)
})

test_that("a CFI increase is not treated as non-invariance", {
  dt <- data.frame(Comparison = "Configural → Metric", "ΔCFI" = .02, "ΔRMSEA" = -.01,
                   "p(Δχ²)" = "< .001", check.names = FALSE)
  out <- interpret_invariance(dt)$level_decisions$Metric
  expect_equal(out$status, "supported")
  expect_match(out$reason, "p < .001", fixed = TRUE)   # was printed as "p = .001"
})

test_that("single-factor ordinal reliability stays within 0-1 (omega was 1.37)", {
  sim <- simulate_bifactor_data()
  fit <- fit_cfa(build_model_string(sim$items[1]), sim$df, names(sim$df), "WLSMV", "pairwise")
  out <- get_model_implied_reliability(fit)
  ref <- suppressWarnings(semTools::compRelSEM(fit, obs.var = FALSE, ord.scale = FALSE, simplify = TRUE))
  expect_equal(out[["ω (model-implied variance)"]], round(as.numeric(unlist(ref)), 3), tolerance = .002)
})

test_that("an unidentified second-order model shows no fit indices", {
  sim <- simulate_bifactor_data(sizes = c(4, 4))
  table <- suppressWarnings(get_dimensionality_fit_table(fit_dimensionality_set(sim)))
  row <- table[table$Model == "SecondOrder", ]
  expect_equal(row$Status, "NOT IDENTIFIED")
  expect_true(is.na(row$CFI))
})

test_that("a sum score is missing when any item is missing (was 0 for an empty row)", {
  d <- data.frame(a = c(5, NA, NA), b = c(5, 5, NA), c = c(5, 5, NA))
  out <- compute_scale_totals(d, list(S = names(d)), "both")$df
  expect_equal(out$S_sum, c(15, NA, NA))
  expect_equal(out$S_mean, c(5, 5, NA))
})

test_that("column and factor names that are R reserved words still fit", {
  renamed <- sanitize_sem_data_names(data.frame("if" = 1:3, "NA" = 1:3, "for" = 1:3, check.names = FALSE))
  expect_equal(names(renamed$df), c("if_", "NA_", "for_"))
  expect_equal(lavaan_safe_name("TRUE"), "TRUE_")
})

test_that("unsupported estimator / missing-data combinations say what to change", {
  set.seed(1)
  d <- as.data.frame(replicate(3, rnorm(100))); d$V1 <- d$V1 + d$V2; d$V3 <- d$V3 + d$V2; d[1:5, 1] <- NA
  res <- suppressWarnings(fit_cfa("F =~ V1+V2+V3", d, character(0), "MLR", "pairwise"))
  expect_match(res$error, "listwise deletion or FIML")
})

test_that("simple slopes are at +/- 1 SD of the moderator, for every modsem method", {
  d <- moderation_data()
  model <- paste0(measurement, "\nY ~ X + Z + X:Z")
  for (method in c("qml", "lms", "dblcent", "ca", "uca", "rca", "pind")) {
    fit <- suppressWarnings(run_modsem(model, d, method, nodes = 16))
    slopes <- run_simple_slopes(fit, "X", "Z", "Y")
    expect_null(slopes$error, info = method)
    expect_gt(slopes$sd_z, 3.5)
    expect_equal(slopes$slope_high - slopes$slope_low, 2 * slopes$b_xz_raw * slopes$sd_z, info = method)
    expect_false(anyNA(c(slopes$se_low, slopes$se_high, slopes$p_high)), info = method)
  }
})

test_that("the replication script runs on the raw file, ordinal items and all", {
  sim <- simulate_bifactor_data()
  raw <- sim$df; names(raw) <- paste("Anx item", seq_along(raw), "(1-4)")
  set.seed(2); raw$Gender <- sample(c("m", "f"), nrow(raw), TRUE)
  dir <- tempfile("rep_"); dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  utils::write.csv(raw, file.path(dir, "raw.csv"), row.names = FALSE)

  df <- sanitize_sem_data_names(read_data_file(file.path(dir, "raw.csv")))$df
  lv <- list(Factor_A = names(df)[1:3], B = names(df)[4:7], C = names(df)[8:10])
  ord <- names(df)[1:10]
  model <- paste0(build_model_string(lv), "\nH =~ Factor_A + B + C")
  fit <- fit_cfa(model, df, ord, "WLSMV", "pairwise")
  rv <- list(df = df, ordinal_cols = ord, latent_vars = lv, cfa_model = model, cfa_fit = fit,
             estimator = "WLSMV", missing_choice = "pairwise", totals_added = c("Factor_A_mean", "B_sum"),
             reliability_results = data.frame(Factor = "B"), desc_result = data.frame(Variable = ord[1:3]),
             dim_compare = list(models = build_dimensionality_models(lv), subfactor_items = lv),
             invariance_result = list(group_var = "Gender", categorical = TRUE, model = model, type = "cfa"))
  script <- sub('# df <- read.csv\\("your_data.csv", check.names = FALSE\\)',
                'df <- read.csv("raw.csv", check.names = FALSE)', generate_replication_script(rv))
  writeLines(script, file.path(dir, "rep.R"))
  old <- setwd(dir); on.exit(setwd(old), add = TRUE, after = FALSE)
  status <- system2(file.path(R.home("bin"), "Rscript"), "rep.R", stdout = "rep.log", stderr = "rep.log")
  log <- readLines("rep.log")
  expect_equal(status, 0L, info = paste(utils::tail(log, 15), collapse = "\n"))
})

test_that("Johnson-Neyman text names the region that is actually significant", {
  # strong main effect, weak uncertain interaction: significant BETWEEN the boundaries
  slopes <- list(b_x = .4, b_xz = .03, se_mean = .06, se_low = .08, se_high = .08)
  jn <- run_johnson_neyman(slopes)
  expect_match(jn_region_text(jn), "between")
  # no main effect, strong interaction: significant outside them
  jn <- run_johnson_neyman(list(b_x = 0, b_xz = .5, se_mean = .1, se_low = .12, se_high = .12))
  expect_match(jn_region_text(jn), "below .* and above")
  # neither: never significant (the text used to claim it was significant everywhere)
  jn <- run_johnson_neyman(list(b_x = .01, b_xz = .01, se_mean = .1, se_low = .15, se_high = .15))
  expect_match(jn_region_text(jn), "not significant at any")
})

test_that("an invariance step with no usable fit is 'Cannot compute', not 'supported'", {
  d <- sim_dif()
  inv <- run_inv(d)
  inv$scalar <- suppressWarnings(lavaan::cfa("F =~ x1+x2+x3+x4+x5+x6", d, estimator = "ML", control = list(iter.max = 1)))
  summ <- suppressWarnings(summarise_invariance(inv))
  expect_equal(summ$diff_table$Overall[2], "Cannot compute")
  expect_equal(interpret_invariance(summ$diff_table)$supported, "Metric")
})

test_that("mediation chains that share a path can be fitted together", {
  set.seed(3); n <- 400
  x <- rnorm(n); m <- .5 * x + rnorm(n); w <- .3 * x + .3 * m + rnorm(n); y <- .4 * w + .2 * m + rnorm(n)
  mk <- function(l, p) { d <- as.data.frame(sapply(1:3, function(i) .8 * l + rnorm(n, sd = .6))); names(d) <- paste0(p, 1:3); d }
  d <- cbind(mk(x, "x"), mk(m, "m"), mk(w, "w"), mk(y, "y"))
  model <- "X =~ x1+x2+x3\nM =~ m1+m2+m3\nW =~ w1+w2+w3\nY =~ y1+y2+y3"
  paths <- list(list(type = "parallel", x = "X", ms = c("M", "W"), y = "Y"),
                list(type = "serial", x = "X", m1 = "M", m2 = "W", y = "Y"),
                list(type = "simple", x = "X", m = "M", y = "W"))
  out <- run_mediation_sem(model, d, character(0), "ML", "listwise", paths, use_bootstrap = FALSE)
  expect_null(out$error)
  expect_false(anyNA(out$table$Estimate))
  expect_true(all(c("ind1_1", "ind1_2", "ind_serial2", "ind3") %in% out$table$Effect))
})
