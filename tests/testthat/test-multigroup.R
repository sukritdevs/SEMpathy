# Multigroup SEM beyond invariance: structural paths compared path by path, and latent means.

two_group_data <- function(n = 300, b2 = .4, shift = .5) {
  set.seed(11)
  g <- rep(c("A", "B"), each = n)
  x <- rnorm(2 * n) + ifelse(g == "B", shift, 0)
  y <- ifelse(g == "A", .4, b2) * x + rnorm(2 * n, 0, .9)
  item <- function(f) .7 * f + rnorm(2 * n, 0, .6)
  data.frame(group = g, x1 = item(x), x2 = item(x), x3 = item(x), y1 = item(y), y2 = item(y), y3 = item(y))
}
model <- "X =~ x1 + x2 + x3\nY =~ y1 + y2 + y3\nY ~ X"

test_that("a path planted to differ between groups is found, and an equal one is not", {
  differ <- run_structural_comparison(model, two_group_data(b2 = -.1), "group", character(0), "ML", "listwise")$per_path
  expect_lt(differ$p_holm[differ$Path == "X \u2192 Y"], .001)
  same <- run_structural_comparison(model, two_group_data(b2 = .4), "group", character(0), "ML", "listwise")$per_path
  expect_gt(same$p[same$Path == "X \u2192 Y"], .05)
  expect_true(all(c("\u03b2 (A)", "\u03b2 (B)") %in% names(same)))
  expect_match(explain_path_comparison(differ)[[1]]$title, "^Differs across groups: X \u2192 Y")
})

test_that("a planted latent mean difference is recovered from the scalar model", {
  d <- two_group_data(shift = .5)
  inv <- run_invariance_tests(model, d, "group", character(0), "ML", "listwise", type = "sem")
  lm <- compare_latent_means(inv$scalar)
  expect_equal(lm$Factor, "X")                                    # only the exogenous factor has a mean
  expect_lt(abs(lm$d - .5), .15)
  expect_lt(lm$p, .001)
})

test_that("the replication script runs the path-by-path tests and gives the same results", {
  d <- two_group_data(b2 = -.1)
  sc <- run_structural_comparison(model, d, "group", character(0), "ML", "listwise")
  rv <- list(sem_model = model, sem_fit = sc$fit_free, estimator = "ML", missing_choice = "listwise",
             latent_vars = list(X = c("x1", "x2", "x3"), Y = c("y1", "y2", "y3")),
             invariance_result = list(group_var = "group", type = "sem", model = model, structural_comparison = sc))
  s <- generate_replication_script(rv)
  expect_silent(parse(text = s))
  part <- sub("(?s).*(# ── Structural paths across groups.*?print\\(per_path\\)).*", "\\1", s, perl = TRUE)
  e <- new.env(); e$df <- d; e$ordinal_cols <- NULL
  utils::capture.output(eval(parse(text = part), envir = e))
  expect_equal(e$per_path$p_holm, sc$per_path$p_holm, tolerance = 1e-8)
})
