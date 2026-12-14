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

make_mediation_df <- function(n = 400, seed = 1) {
  set.seed(seed)
  x <- rnorm(n)
  m <- 0.5 * x + rnorm(n, sd = 0.8)
  y <- 0.4 * m + 0.2 * x + rnorm(n, sd = 0.8)
  data.frame(x = x, m = m, y = y)
}

test_that("run_mediation_sem() returns a list(error=) instead of raising when the model fails to fit", {
  df  <- make_mediation_df()
  out <- run_mediation_sem("", df, character(0), "ML", "listwise",
                            list(list(type = "simple", x = "nonexistent_var", m = "m", y = "y")),
                            use_bootstrap = FALSE)
  expect_false(is.null(out$error))
})

test_that("test_moderated_path() propagates a run_modsem() error without crashing", {
  testthat::local_mocked_bindings(run_modsem = function(...) list(error = "modsem failed to converge"))
  out <- test_moderated_path("F1 =~ x1", data.frame(x1 = 1), character(0), y_var = "y", x_var = "x", w_var = "w",
                              modsem_method = "dblcent")
  expect_equal(out$error, "modsem failed to converge")
})