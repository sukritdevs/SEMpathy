# Coverage gap closed: run_mediation_sem(), enumerate_moderation_paths(), and
# test_moderated_path() — the mediation-model-building and moderated-mediation
# workflow, all previously untested.

test_that("enumerate_moderation_paths() lists a/b/direct paths for a simple x->m->y chain", {
  paths <- enumerate_moderation_paths(list(list(type = "simple", x = "X", m = "M", y = "Y")))
  labels <- sapply(paths, `[[`, "label")
  expect_length(paths, 3)
  expect_true(any(grepl("^a-path: X → M$", labels)))
  expect_true(any(grepl("^b-path: M → Y$", labels)))
  expect_true(any(grepl("^direct: X → Y$", labels)))
})

test_that("enumerate_moderation_paths() lists an a/b pair per mediator for a parallel chain, plus one direct path", {
  paths <- enumerate_moderation_paths(list(list(type = "parallel", x = "X", ms = c("M1", "M2"), y = "Y")))
  labels <- sapply(paths, `[[`, "label")
  expect_length(paths, 5)  # a1, b1, a2, b2, direct
  expect_true(any(grepl("^a-path: X → M1$", labels)))
  expect_true(any(grepl("^a-path: X → M2$", labels)))
  expect_true(any(grepl("^b-path: M1 → Y$", labels)))
  expect_true(any(grepl("^b-path: M2 → Y$", labels)))
})

test_that("enumerate_moderation_paths() lists a/d/b/direct paths for a serial chain", {
  paths <- enumerate_moderation_paths(list(list(type = "serial", x = "X", m1 = "M1", m2 = "M2", y = "Y")))
  labels <- sapply(paths, `[[`, "label")
  expect_length(paths, 4)
  expect_true(any(grepl("^a-path: X → M1$", labels)))
  expect_true(any(grepl("^d-path: M1 → M2$", labels)))
  expect_true(any(grepl("^b-path: M2 → Y$", labels)))
  expect_true(any(grepl("^direct: X → Y$", labels)))
})

test_that("enumerate_moderation_paths() de-duplicates identical x->y pairs across multiple mediation chains", {
  # Two "simple" chains sharing the same direct X->Y path should only list it once.
  paths <- enumerate_moderation_paths(list(
    list(type = "simple", x = "X", m = "M1", y = "Y"),
    list(type = "simple", x = "X", m = "M2", y = "Y")
  ))
  direct_hits <- sum(sapply(paths, function(p) p$x == "X" && p$y == "Y"))
  expect_equal(direct_hits, 1)
})

test_that("enumerate_moderation_paths() returns an empty list for no mediation paths", {
  expect_length(enumerate_moderation_paths(list()), 0)
})

test_that("run_mediation_sem() returns an informative error when no mediation paths are supplied", {
  out <- run_mediation_sem("Y ~ X", data.frame(X = 1, Y = 1), character(0), "ML", "listwise", list())
  expect_false(is.null(out$error))
})

make_mediation_df <- function(n = 400, seed = 1) {
  set.seed(seed)
  x <- rnorm(n)
  m <- 0.5 * x + rnorm(n, sd = 0.8)
  y <- 0.4 * m + 0.2 * x + rnorm(n, sd = 0.8)
  data.frame(x = x, m = m, y = y)
}

test_that("run_mediation_sem() fits a simple x->m->y model and recovers the indirect effect ind1 = a1*b1", {
  df  <- make_mediation_df()
  out <- run_mediation_sem("", df, character(0), "ML", "listwise",
                            list(list(type = "simple", x = "x", m = "m", y = "y")),
                            use_bootstrap = FALSE)
  expect_null(out$error)
  expect_true("ind1" %in% out$table$Effect)
  expect_true("tot1" %in% out$table$Effect)

  a1 <- lavaan::parameterEstimates(out$fit)
  a1 <- a1$est[a1$lhs == "m" & a1$op == "~" & a1$rhs == "x"]
  b1 <- lavaan::parameterEstimates(out$fit)
  b1 <- b1$est[b1$lhs == "y" & b1$op == "~" & b1$rhs == "m"]
  expect_equal(out$table$Estimate[out$table$Effect == "ind1"], round(a1 * b1, 4))
})

test_that("run_mediation_sem() builds parallel-mediator syntax with per-mediator indirect effects plus a total_ind term", {
  df <- make_mediation_df()
  df$m2 <- 0.3 * df$x + rnorm(nrow(df), sd = 0.9)
  out <- run_mediation_sem("", df, character(0), "ML", "listwise",
                            list(list(type = "parallel", x = "x", ms = c("m", "m2"), y = "y")),
                            use_bootstrap = FALSE)
  expect_null(out$error)
  expect_true(all(c("ind1_1", "ind1_2", "total_ind1", "tot1") %in% out$table$Effect))
})

test_that("run_mediation_sem() builds serial-mediator syntax (x->m1->m2->y) with the 3-way product indirect effect", {
  df <- make_mediation_df()
  df$m1 <- df$m
  df$m2 <- 0.4 * df$m1 + rnorm(nrow(df), sd = 0.7)
  out <- run_mediation_sem("", df, character(0), "ML", "listwise",
                            list(list(type = "serial", x = "x", m1 = "m1", m2 = "m2", y = "y")),
                            use_bootstrap = FALSE)
  expect_null(out$error)
  expect_true("ind_serial1" %in% out$table$Effect)
  expect_true("tot1" %in% out$table$Effect)
})

test_that("run_mediation_sem() switches a non-ML estimator to ML and returns an estimator_note only when bootstrapping", {
  df  <- make_mediation_df()
  out <- run_mediation_sem("", df, character(0), "MLR", "listwise",
                            list(list(type = "simple", x = "x", m = "m", y = "y")),
                            use_bootstrap = TRUE, n_bootstrap = 20)
  expect_null(out$error)
  expect_match(out$estimator_note, "switched to ML")
  expect_true(out$use_bootstrap)
})

test_that("run_mediation_sem() keeps the user's estimator (no note) when not bootstrapping", {
  df  <- make_mediation_df()
  out <- run_mediation_sem("", df, character(0), "MLR", "listwise",
                            list(list(type = "simple", x = "x", m = "m", y = "y")),
                            use_bootstrap = FALSE)
  expect_null(out$error)
  expect_null(out$estimator_note)
})

test_that("run_mediation_sem() returns a list(error=) instead of raising when the model fails to fit", {
  df  <- make_mediation_df()
  out <- run_mediation_sem("", df, character(0), "ML", "listwise",
                            list(list(type = "simple", x = "nonexistent_var", m = "m", y = "y")),
                            use_bootstrap = FALSE)
  expect_false(is.null(out$error))
})

test_that("test_moderated_path() extracts the x:w interaction term's est/se/p from the modsem result", {
  fake_result <- structure(list(), class = "fake_modsem_result")
  fake_params <- data.frame(
    lhs = c("y", "y", "y", "y"), op = "~", rhs = c("x", "w", "x:w", "x:w"),
    est = c(0.2, 0.3, 0.45, 0.45), se = c(0.05, 0.05, 0.08, 0.08),
    z = c(4, 6, 5.6, 5.6), pvalue = c(0.001, 0.001, 0.0001, 0.0001),
    stringsAsFactors = FALSE
  )
  testthat::local_mocked_bindings(
    run_modsem            = function(...) fake_result,
    extract_modsem_params = function(...) fake_params
  )

  out <- test_moderated_path("F1 =~ x1", data.frame(x1 = 1), character(0), y_var = "y", x_var = "x", w_var = "w",
                              modsem_method = "dblcent")
  expect_null(out$error)
  expect_equal(out$est, 0.45)
  expect_equal(out$se, 0.08)
  expect_equal(out$p, 0.0001)
})

test_that("test_moderated_path() falls back to the w:x ordering when x:w isn't present", {
  fake_result <- structure(list(), class = "fake_modsem_result")
  fake_params <- data.frame(
    lhs = c("y", "y", "y"), op = "~", rhs = c("x", "w", "w:x"),
    est = c(0.2, 0.3, 0.5), se = c(0.05, 0.05, 0.09), z = c(4, 6, 5.5), pvalue = c(0.001, 0.001, 0.0002),
    stringsAsFactors = FALSE
  )
  testthat::local_mocked_bindings(
    run_modsem            = function(...) fake_result,
    extract_modsem_params = function(...) fake_params
  )

  out <- test_moderated_path("F1 =~ x1", data.frame(x1 = 1), character(0), y_var = "y", x_var = "x", w_var = "w",
                              modsem_method = "dblcent")
  expect_null(out$error)
  expect_equal(out$est, 0.5)
})

test_that("test_moderated_path() propagates a run_modsem() error without crashing", {
  testthat::local_mocked_bindings(run_modsem = function(...) list(error = "modsem failed to converge"))
  out <- test_moderated_path("F1 =~ x1", data.frame(x1 = 1), character(0), y_var = "y", x_var = "x", w_var = "w",
                              modsem_method = "dblcent")
  expect_equal(out$error, "modsem failed to converge")
})

test_that("test_moderated_path() gives an informative error when the interaction term can't be located at all", {
  fake_result <- structure(list(), class = "fake_modsem_result")
  fake_params <- data.frame(lhs = c("y", "y"), op = "~", rhs = c("x", "w"), est = c(0.2, 0.3), stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(
    run_modsem            = function(...) fake_result,
    extract_modsem_params = function(...) fake_params
  )
  out <- test_moderated_path("F1 =~ x1", data.frame(x1 = 1), character(0), y_var = "y", x_var = "x", w_var = "w",
                              modsem_method = "dblcent")
  expect_match(out$error, "Interaction term not found")
})

test_that("run_mediation_sem() spreads bootstrap resamples over several cores and is reproducible", {
  df  <- make_mediation_df()
  run <- function() run_mediation_sem("", df, character(0), "ML", "listwise",
                                      list(list(type = "simple", x = "x", m = "m", y = "y")),
                                      use_bootstrap = TRUE, n_bootstrap = 200)
  a <- run(); b <- run()
  expect_null(a$error)
  expect_equal(a$workers, boot_workers(200))
  if (parallel::detectCores() > 2) expect_gt(a$workers, 1L)
  expect_identical(a$table$`95% CI`, b$table$`95% CI`)          # fixed iseed: same interval every run
  expect_equal(boot_workers(20), 1L)                             # too few resamples to be worth it
})
