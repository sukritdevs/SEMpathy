# One test per defect found in the 2026-12-14 testing pass. Each states what used to
# happen; all use simulated data with a known answer.

# Ordinal items on one factor; `dif` shifts items 1-2 in group b, `mean_diff` shifts the factor.
sim_dif <- function(dif = 0, mean_diff = 0, n = 800, seed = 5) {
  set.seed(seed)
  g <- rep(c("a", "b"), each = n)
  f <- rnorm(2 * n) + ifelse(g == "b", mean_diff, 0)
  d <- as.data.frame(sapply(c(.8, .75, .7, .65, .7, .75), function(l) l * f + rnorm(2 * n, sd = sqrt(1 - l^2))))
  names(d) <- paste0("x", 1:6)
  d$x1 <- d$x1 + ifelse(g == "b", dif, 0)
  d$x2 <- d$x2 + ifelse(g == "b", dif, 0)
  d[] <- lapply(d, function(v) as.integer(cut(v, c(-Inf, -.8, 0, .8, 1.6, Inf))))
  d$g <- g
  d
}
run_inv <- function(d) suppressWarnings(run_invariance_tests(
  "F =~ x1+x2+x3+x4+x5+x6", d, "g", paste0("x", 1:6), "WLSMV", "listwise"))

test_that("ordinal invariance rejects scalar invariance for biased items (was reported as Strict)", {
  summ <- suppressWarnings(summarise_invariance(run_inv(sim_dif(dif = 1, mean_diff = .3))))
  expect_equal(interpret_invariance(summ$diff_table)$supported, "Metric")
})

test_that("ordinal invariance still passes when only the latent mean differs", {
  inv <- run_inv(sim_dif(mean_diff = .8))
  summ <- suppressWarnings(summarise_invariance(inv))
  expect_equal(interpret_invariance(summ$diff_table)$supported, "Strict")
  pt <- lavaan::parTable(inv$scalar)
  expect_gt(pt$est[pt$op == "~1" & pt$lhs == "F" & pt$group == 2], .5)
})

test_that("ordinal invariance steps fit for binary and three-category items", {
  for (k in 2:3) {
    d <- sim_dif()
    d[paste0("x", 1:6)] <- lapply(d[paste0("x", 1:6)], function(v)
      if (k == 2) as.integer(v > 2) else as.integer(cut(v, c(0, 1, 3, 5))))
    summ <- suppressWarnings(summarise_invariance(run_inv(d)))
    expect_false(any(summ$fit_table$Status == "FAILED"))
  }
})

test_that("a CFI increase is not treated as non-invariance", {
  dt <- data.frame(Comparison = "Configural → Metric", "ΔCFI" = .02, "ΔRMSEA" = -.01,
                   "p(Δχ²)" = "< .001", check.names = FALSE)
  out <- interpret_invariance(dt)$level_decisions$Metric
  expect_equal(out$status, "supported")
  expect_match(out$reason, "p < .001", fixed = TRUE)   # was printed as "p = .001"
})

test_that("ordinal and higher-order reliability is computed, not blank", {
  sim <- simulate_bifactor_data()
  fits <- fit_dimensionality_set(sim)

  corr <- get_model_implied_reliability(fits$Correlated)
  expect_false(anyNA(corr[["ω_t (total)"]]))
  # agrees with semTools on the latent-response scale, where semTools does work
  ref <- suppressWarnings(semTools::compRelSEM(fits$Correlated, obs.var = FALSE, ord.scale = FALSE, simplify = TRUE))
  expect_equal(corr[["ω_h (hierarchical)"]], unname(round(unlist(ref)[corr$Factor], 3)), tolerance = .002)

  so <- get_model_implied_reliability(fits$SecondOrder)
  sub <- so$Factor %in% names(sim$items)
  # a subscale's own reliability, the same as in the correlated model (semTools gave .38-.51)
  expect_equal(so[["ω_h (hierarchical)"]][sub], corr[["ω_h (hierarchical)"]], tolerance = .005)
  expect_true(all(so[["ω from higher-order factor"]][sub] < so[["ω_h (hierarchical)"]][sub]))
  expect_false(is.na(so[["ω_h (hierarchical)"]][so$Factor == "Higher"]))
})

test_that("single-factor ordinal reliability stays within 0-1 (omega was 1.37)", {
  sim <- simulate_bifactor_data()
  fit <- fit_cfa(build_model_string(sim$items[1]), sim$df, names(sim$df), "WLSMV", "pairwise")
  out <- get_model_implied_reliability(fit)
  ref <- suppressWarnings(semTools::compRelSEM(fit, obs.var = FALSE, ord.scale = FALSE, simplify = TRUE))
  expect_equal(out[["ω_h (hierarchical)"]], round(as.numeric(unlist(ref)), 3), tolerance = .002)
})

test_that("the normality table renders (styling used the pre-rename column names)", {
  set.seed(1)
  rv <- shiny::reactiveValues(df = data.frame(a = rnorm(100), b = rnorm(100)), variable_labels = character(0),
                              latent_vars = list(), custom_lvs = list(), hidden_vars = character(0),
                              lv_expanded = character(0), totals_added = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(desc_vars = c("a", "b"), run_desc_btn = 1)
    expect_no_error(output$normality_table)
  })
})

test_that("reliability handles mixed ordinal and continuous items", {
  sim <- simulate_bifactor_data(ordinal = FALSE)
  d <- sim$df
  d$x1 <- as.integer(cut(d$x1, c(-Inf, -.5, .5, Inf)))
  fit <- suppressWarnings(fit_cfa(build_model_string(sim$items), d, "x1", "WLSMV", "listwise"))
  out <- get_model_implied_reliability(fit)
  expect_false(anyNA(out[["ω_t (total)"]]))
  expect_match(out$Scale[1], "Mixed")
})

test_that("an unidentified second-order model shows no fit indices", {
  sim <- simulate_bifactor_data(sizes = c(4, 4))
  table <- suppressWarnings(get_dimensionality_fit_table(fit_dimensionality_set(sim)))
  row <- table[table$Model == "SecondOrder", ]
  expect_equal(row$Status, "NOT IDENTIFIED")
  expect_true(is.na(row$CFI))
})

test_that("correlation p-values use the pairwise N (p was .0003 where the truth is .32)", {
  set.seed(2)
  d <- data.frame(a = rnorm(500)); d$b <- .3 * d$a + rnorm(500); d$a[41:500] <- NA
  out <- get_correlations(d, c("a", "b"))
  expect_equal(out$p[1, 2], stats::cor.test(d$a, d$b)$p.value)
})

test_that("a sum score is missing when any item is missing (was 0 for an empty row)", {
  d <- data.frame(a = c(5, NA, NA), b = c(5, 5, NA), c = c(5, 5, NA))
  out <- compute_scale_totals(d, list(S = names(d)), "both")$df
  expect_equal(out$S_sum, c(15, NA, NA))
  expect_equal(out$S_mean, c(5, 5, NA))
})

test_that("omega does not silently reverse a negatively keyed item", {
  set.seed(4); f <- rnorm(400)
  d <- data.frame(q1 = .8 * f + rnorm(400, sd = .6), q2 = .8 * f + rnorm(400, sd = .6),
                  q3 = .8 * f + rnorm(400, sd = .6), q4 = -.8 * f + rnorm(400, sd = .6))
  expect_silent(out <- run_reliability(d, list(q = names(d))))
  # composite of three positive and one negative item: (3*.8 - .8)^2 / ((3*.8 - .8)^2 + 4*.36) = .64
  expect_equal(out$Omega, .64, tolerance = .05)   # was .87
  expect_match(out$Note, "reverse-code")
})

test_that("column and factor names that are R reserved words still fit", {
  renamed <- sanitize_sem_data_names(data.frame("if" = 1:3, "NA" = 1:3, "for" = 1:3, check.names = FALSE))
  expect_equal(names(renamed$df), c("if_", "NA_", "for_"))
  expect_equal(lavaan_safe_name("TRUE"), "TRUE_")
})

test_that("covariance lines are neither cycles nor regression equations", {
  expect_false(model_has_cycle("A =~ x1+x2\nB ~ A\nA ~~ 0*B"))
  expect_true(model_has_cycle("y ~ a\na ~ y"))
  expect_equal(inject_interaction("A ~~ 0*B\nA ~ X", "A", "X", "Z"), "A ~~ 0*B\nA ~ X + Z + X:Z")
})

test_that("unsupported estimator / missing-data combinations say what to change", {
  set.seed(1)
  d <- as.data.frame(replicate(3, rnorm(100))); d$V1 <- d$V1 + d$V2; d$V3 <- d$V3 + d$V2; d[1:5, 1] <- NA
  res <- suppressWarnings(fit_cfa("F =~ V1+V2+V3", d, character(0), "MLR", "pairwise"))
  expect_match(res$error, "listwise deletion or FIML")
})

test_that("paths into or out of a higher-order factor are listed", {
  sim <- simulate_bifactor_data(sizes = c(3, 3, 3, 3), ordinal = FALSE)
  model <- paste0(build_model_string(sim$items[1:3]), "\nH =~ S1+S2+S3\nS4 =~ x10+x11+x12\nH ~ S4")
  fit <- suppressWarnings(fit_sem_model(model, sim$df, character(0), "ML", "listwise"))
  expect_equal(get_sem_paths(fit, names(sim$items))$Path, "H ~ S4")
})

# A moderator whose latent SD is about 4, so that "1 raw unit" and "1 SD" differ clearly.
moderation_data <- function() {
  set.seed(6); n <- 500
  fx <- rnorm(n); fz <- rnorm(n); fy <- .4 * fx + .2 * fz + .3 * fx * fz + rnorm(n, sd = .7)
  mk <- function(l, p, sc) {
    x <- as.data.frame(sapply(c(1, .9, .8), function(k) sc * (k * l + rnorm(n, sd = .5))))
    names(x) <- paste0(p, 1:3); x
  }
  cbind(mk(fx, "x", 1), mk(fz, "z", 4), mk(fy, "y", 1))
}
measurement <- "X =~ x1+x2+x3\nZ =~ z1+z2+z3\nY =~ y1+y2+y3"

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

test_that("multi-path moderation reports SE and p (blank for QML/LMS before)", {
  d <- moderation_data()
  for (method in c("qml", "dblcent")) {
    out <- suppressWarnings(test_moderated_path(measurement, d, character(0), "Y", "X", "Z", method))
    expect_false(is.na(out$se), info = method)
    expect_false(is.na(out$p), info = method)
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

test_that("a second 'Confirm Scales' keeps reverse-coded items reversed", {
  set.seed(1); f <- rnorm(300)
  item <- function(s = 1) as.integer(cut(s * .8 * f + rnorm(300, sd = .6), c(-Inf, -1, -.3, .3, 1, Inf)))
  d <- data.frame(q1 = item(), q2 = item(), q3 = item(), q4 = item(-1), q5r = item(-1))
  rv <- shiny::reactiveValues(df = d, df_original = d, latent_vars = list(), custom_lvs = list(),
                              hidden_vars = character(0), lv_expanded = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(reverse_q = rv$reverse_flagged$Item, confirm_scales_btn = 1)
    session$setInputs(confirm_reverse_btn = 1)
    expect_gt(stats::cor(rv$df$q1, rv$df$q4), 0)
    session$setInputs(reverse_q = as.character(rv$reverse_flagged$Item), confirm_scales_btn = 2)
    session$setInputs(confirm_reverse_btn = 2)
    expect_gt(stats::cor(rv$df$q1, rv$df$q4), 0)
  })
})

test_that("typed SEM paths are saved, and rebuilt for projects that lack them", {
  set.seed(1); f <- rnorm(200); g <- .5 * f + rnorm(200)
  d <- data.frame(replicate(3, f + rnorm(200)), replicate(3, g + rnorm(200))); names(d) <- paste0("v", 1:6)
  lv <- list(A = names(d)[1:3], B = names(d)[4:6])
  state <- function(...) shiny::reactiveValues(df = d, latent_vars = lv, ordinal_cols = character(0),
    estimator = "ML", missing_choice = "listwise", cfa_model = build_model_string(lv),
    sem_fit = NULL, sem_model = "", gui_paths = character(0), ...)

  rv <- state()
  shiny::testServer(server_sem, args = list(rv = rv), {
    session$setInputs(sem_paths = "B ~ A", fit_sem_btn = 1)
    expect_equal(rv$gui_paths, "B ~ A")   # was empty, so a restored project lost the box
  })

  old <- state()   # what restoring a project saved before this fix sets
  shiny::testServer(server_sem, args = list(rv = old), {
    session$flushReact()
    old$sem_model <- paste(c(old$cfa_model, "B ~ A"), collapse = "\n")
    old$sem_fit <- fit_sem_model(old$sem_model, d, character(0), "ML", "listwise")
    session$flushReact()
    expect_equal(old$gui_paths, "B ~ A")
  })
})

scale_state <- function(...) {
  set.seed(1); f <- rnorm(100)
  d <- as.data.frame(replicate(6, as.integer(cut(f + rnorm(100), 4))))
  names(d) <- c(paste0("q", 1:3), paste0("w", 1:3))
  shiny::reactiveValues(df = d, df_original = d, latent_vars = list(), custom_lvs = list(),
                        hidden_vars = character(0), lv_expanded = character(0), ...)
}

# The HTML of the scale cards, as the browser would receive it.
cards_html <- function(out) as.character(out$lv_accordion_ui$html)

test_that("opening another scale card does not reset the edits in the first", {
  rv <- scale_state()
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(lv_toggle_q = 1)
    session$setInputs(lv_name_1 = "Anxiety", lv_items_1 = c("q1", "q2"))
    session$setInputs(lv_toggle_w = 1)
    html <- cards_html(output)
    expect_match(html, 'value="Anxiety"', fixed = TRUE)                   # was back to "q"
    expect_false(grepl('value="q3" checked', html, fixed = TRUE))        # was ticked again
  })
})

test_that("scale cards still open after a second upload (observers were registered twice)", {
  rv <- scale_state()
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    d <- rv$df; d$total <- 1; rv$df <- d; rv$df_original <- d
    session$flushReact()
    session$setInputs(lv_toggle_q = 1)
    expect_equal(rv$lv_expanded, "q")             # was empty: opened and closed at once
  })
})

test_that("computed scores are not detected as scales, so cards keep their own edits", {
  rv <- scale_state(totals_added = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(confirm_scales_btn = 1)
    session$setInputs(totals_type = "mean", compute_totals_btn = 1)
    session$setInputs(compute_totals_btn = 2)      # adds q_mean_1 beside q_mean
    session$setInputs(lv_name_2 = "Worry", confirm_scales_btn = 2)
    expect_equal(names(rv$latent_vars), c("q", "Worry"))
  })
})

test_that("reverse-coding ticks do not carry over to the next dataset", {
  rv <- scale_state()
  first <- shiny::isolate(rv$df); first$q3 <- 5L - first$q3    # q3 gets flagged
  shiny::isolate({ rv$df <- first; rv$df_original <- first })
  second <- shiny::isolate(rv$df); second$q3 <- 5L - second$q3  # same columns, nothing to flag
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(reverse_q = "q3")
    rv$df <- second; rv$df_original <- second; rv$reverse_flagged <- NULL   # a new upload
    session$flushReact()
    session$setInputs(confirm_scales_btn = 1)
    expect_length(rv$reversed_items, 0)     # q3 was reversed with no checkbox on screen
    expect_equal(rv$df$q3, second$q3)
  })
})

test_that("a second 'Confirm Scales' keeps computed scores that still hold", {
  rv <- scale_state(totals_added = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(confirm_scales_btn = 1)
    session$setInputs(totals_type = "mean", compute_totals_btn = 1)
    session$setInputs(confirm_scales_btn = 2)
    expect_true(all(c("q_mean", "w_mean") %in% names(rv$df)))   # were silently dropped
    session$setInputs(lv_name_1 = "Anxiety", confirm_scales_btn = 3)
    expect_false(any(c("q_mean", "w_mean") %in% names(rv$df)))  # stale: removed, and said so
    expect_length(rv$totals_added, 0)
  })
})

test_that("confirmed scale choices come back with a restored project", {
  rv <- scale_state()
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(lv_name_1 = "Anxiety", lv_items_1 = c("q1", "q2"), lv_include_2 = FALSE,
                      confirm_scales_btn = 1)
  })
  saved <- shiny::isolate(shiny::reactiveValuesToList(rv))
  restored <- do.call(shiny::reactiveValues, saved)   # new session, no card inputs yet
  shiny::testServer(server_scales, args = list(rv = restored), {
    session$setInputs(confirm_scales_btn = 1)
    expect_equal(restored$latent_vars, list(Anxiety = c("q1", "q2")))   # was q and w, all items
  })
})

test_that("a project saved without card choices keeps its factors on 'Confirm Scales'", {
  rv <- scale_state()
  shiny::isolate(rv$latent_vars <- list(Anxiety = c("q1", "q2")))   # w was excluded
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(confirm_scales_btn = 1)
    expect_equal(rv$latent_vars, list(Anxiety = c("q1", "q2")))
  })
})

test_that("Confirm Scales makes factor names valid and unique, and drops stale results", {
  set.seed(1)
  d <- as.data.frame(replicate(6, sample(1:5, 100, TRUE))); names(d) <- c(paste0("q", 1:3), paste0("w", 1:3))
  rv <- shiny::reactiveValues(df = d, df_original = d, latent_vars = list(), custom_lvs = list(),
                              hidden_vars = character(0), lv_expanded = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    rv$sem_fit <- "old"; rv$dim_compare <- list(1)
    session$setInputs(lv_name_1 = "My Anxiety", lv_name_2 = "My_Anxiety", confirm_scales_btn = 1)
    expect_equal(names(rv$latent_vars), c("My_Anxiety", "My_Anxiety_1"))
    expect_null(rv$sem_fit)
    expect_null(rv$dim_compare)
    rv$sem_fit <- "new"
    session$setInputs(confirm_scales_btn = 2)   # nothing changed, so results are kept
    expect_equal(rv$sem_fit, "new")
  })
})

test_that("the estimator chosen on Configure is the one the joint model is fitted with", {
  set.seed(1); f <- rnorm(200); g <- .5 * f + rnorm(200)
  d <- data.frame(replicate(3, f + rnorm(200)), replicate(3, g + rnorm(200))); names(d) <- paste0("v", 1:6)
  rv <- shiny::reactiveValues(df = d, latent_vars = list(A = names(d)[1:3], B = names(d)[4:6]),
                              ordinal_cols = character(0), estimator = "WLSMV", missing_choice = "pairwise",
                              factor_fits = list(), factor_extras = list(), cfa_model = "", cfa_extra = character(0),
                              hof_definitions = list(), factor_corr_settings = list(), factor_pair_settings = list())
  shiny::testServer(server_cfa, args = list(rv = rv), {
    session$setInputs(estimator_choice = "WLSMV", missing_choice = "pairwise", factor_structure = "correlated",
                      carry_to_joint_btn = 1)
    session$setInputs(estimator_choice = "ML")
    session$setInputs(cfa_syntax_edit = rv$cfa_model, fit_joint_btn = 1)
    expect_equal(lavaan::lavInspect(rv$cfa_fit, "options")$estimator, "ML")
  })
})

test_that("the Word report includes dimensionality results without a joint CFA", {
  sim <- simulate_bifactor_data()
  fits <- fit_dimensionality_set(sim)
  table <- get_dimensionality_fit_table(fits)
  lrt <- run_dimensionality_lrt(fits)
  rv <- list(df = sim$df, latent_vars = sim$items, ordinal_cols = names(sim$df),
             dim_compare = list(fit_table = table, lrt_table = lrt, puc = .73,
                                ecv_result = list(overall = .48),
                                verdict = interpret_dimensionality(table, lrt, .48, .73, .6)))
  out <- tempfile(fileext = ".docx"); on.exit(unlink(out))
  generate_apa_report(rv, out)
  text <- officer::docx_summary(officer::read_docx(out))$text
  expect_true(any(grepl("Dimensionality", text)))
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

test_that("a non-converged model gives 'no indices', not an error (it ended the Shiny session)", {
  sim <- simulate_bifactor_data()
  fit <- suppressWarnings(lavaan::cfa(build_model_string(sim$items), sim$df, estimator = "ML",
                                      control = list(iter.max = 2)))
  expect_false(lavaan::lavInspect(fit, "converged"))
  fi <- get_fit_indices(fit)
  expect_true(is.na(fi$cfi))
  expect_equal(evaluate_fit(fi), "NOT CONVERGED")
  expect_match(interpret_fit(fi), "did not converge")
  expect_no_error(suppressWarnings(get_factor_loadings(fit)))
  table <- suppressWarnings(get_dimensionality_fit_table(list(Bifactor = fit)))
  expect_equal(table$Status, "NOT CONVERGED")
  expect_match(compute_ecv(fit, "General", sim$items)$error, "did not converge")
})

test_that("an invariance step with no usable fit is 'Cannot compute', not 'supported'", {
  d <- sim_dif()
  inv <- run_inv(d)
  inv$scalar <- suppressWarnings(lavaan::cfa("F =~ x1+x2+x3+x4+x5+x6", d, estimator = "ML", control = list(iter.max = 1)))
  summ <- suppressWarnings(summarise_invariance(inv))
  expect_equal(summ$diff_table$Overall[2], "Cannot compute")
  expect_equal(interpret_invariance(summ$diff_table)$supported, "Metric")
})

test_that("the Word report survives a dimensionality run whose bifactor model failed", {
  rv <- list(dim_compare = list(
    fit_table = data.frame(Model = "Bifactor", Status = "NOT CONVERGED"),
    lrt_table = NULL, puc = .5, ecv_result = list(error = "did not converge"),
    verdict = list(verdict = "multidimensional")))
  out <- tempfile(fileext = ".docx"); on.exit(unlink(out))
  expect_no_error(generate_apa_report(rv, out))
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

test_that("a fit without usable standard errors is flagged, in mediation too", {
  set.seed(1); n <- 300
  f <- rnorm(n)
  d <- as.data.frame(replicate(9, .8 * f + rnorm(n, sd = .6))); names(d) <- paste0("v", 1:9)
  good <- lavaan::cfa("F =~ v1+v2+v3+v4", d)
  expect_null(fit_problem(good))
  bad <- suppressWarnings(lavaan::cfa("F =~ v1+v2", d))       # two indicators: not identified
  expect_match(fit_problem(bad), "do not interpret")
  # regressions among all three indicators of a higher-order factor are not identified either
  model <- "A =~ v1+v2+v3\nB =~ v4+v5+v6\nC =~ v7+v8+v9\nH =~ A+B+C"
  out <- suppressWarnings(run_mediation_sem(model, d, character(0), "ML", "listwise",
    list(list(type = "serial", x = "A", m1 = "B", m2 = "C", y = "H")), use_bootstrap = FALSE))
  expect_match(paste(out$estimator_note, out$error), "do not interpret|not converge|constraint|identif")
})
