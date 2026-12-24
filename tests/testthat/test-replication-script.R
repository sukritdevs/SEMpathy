# Coverage gap closed: generate_replication_script() and diagram_settings_from_input()
# — pure text/settings generation from rv/input state, previously untested.
# generate_replication_script() is a good candidate for silent drift bugs: each
# section is gated on a different rv$* field being non-NULL, so it's easy for a
# section to silently stop appearing (or appear with stale syntax) as rv's shape
# evolves elsewhere in the app without anyone noticing in the UI.

test_that("generate_replication_script() on an empty rv still produces a minimal, well-formed script", {
  out <- generate_replication_script(list())
  expect_true(is.character(out))
  expect_match(out, "SEMpathy — Replication Script")
  expect_match(out, "library\\(lavaan\\)")
  expect_match(out, "End of replication script")
  expect_false(grepl("library\\(modsem\\)", out))  # not added unless modsem/multipath results exist
})

test_that("generate_replication_script() emits the ordinal_cols vector when rv$ordinal_cols is set, and NULL otherwise", {
  with_ord <- generate_replication_script(list(ordinal_cols = c("x1", "x2")))
  expect_match(with_ord, 'ordinal_cols <- c\\("x1", "x2"\\)')

  without_ord <- generate_replication_script(list())
  expect_match(without_ord, "ordinal_cols <- NULL")
})

test_that("generate_replication_script() emits a reverse-coding loop only when rv$reversed_items is non-empty", {
  out <- generate_replication_script(list(reversed_items = c("q3", "q7")))
  expect_match(out, "Reverse-code items")
  expect_match(out, 'for \\(col in c\\("q3", "q7"\\)\\) df\\[\\[col\\]\\] <- reverse_item\\(df\\[\\[col\\]\\]\\)')

  out_none <- generate_replication_script(list())
  expect_false(grepl("Reverse-code items", out_none))
})

test_that("generate_replication_script() emits latent_vars as an R list literal with backtick-quoted names", {
  out <- generate_replication_script(list(latent_vars = list(F1 = c("x1", "x2"), F2 = c("y1"))))
  expect_match(out, "latent_vars <- list\\(")
  expect_match(out, "`F1` = c\\(\"x1\", \"x2\"\\)")
  expect_match(out, "`F2` = \"y1\"")
})

test_that("generate_replication_script() only emits the scale-totals block when BOTH totals_added and latent_vars are present", {
  both <- generate_replication_script(list(latent_vars = list(F1 = c("x1", "x2")), totals_added = "F1_mean"))
  expect_match(both, "Scale totals")

  only_totals <- generate_replication_script(list(totals_added = "F1_mean"))
  expect_false(grepl("Scale totals", only_totals))

  only_lv <- generate_replication_script(list(latent_vars = list(F1 = c("x1", "x2"))))
  expect_false(grepl("Scale totals", only_lv))
})

test_that("generate_replication_script() emits the CFA section with the exact model syntax and estimator/missing settings, only when both cfa_model and cfa_fit are present", {
  out <- generate_replication_script(list(
    cfa_model = "F1 =~ x1 + x2 + x3", cfa_fit = "placeholder-fit-object",
    estimator = "MLR", missing_choice = "fiml"
  ))
  expect_match(out, "Confirmatory Factor Analysis")
  expect_match(out, "F1 =~ x1 \\+ x2 \\+ x3", fixed = FALSE)
  expect_match(out, 'estimator = "MLR"')
  expect_match(out, 'missing = "fiml"')

  no_fit <- generate_replication_script(list(cfa_model = "F1 =~ x1 + x2"))  # model set but never actually fit
  expect_false(grepl("Confirmatory Factor Analysis", no_fit))
})

test_that("generate_replication_script() escapes embedded single quotes in model syntax so the emitted script stays valid", {
  out <- generate_replication_script(list(cfa_model = "F1 =~ x1 + x2  # user's comment", cfa_fit = "x"))
  expect_match(out, "user\\\\'s comment")
})

test_that("generate_replication_script() emits the mediation section with bootstrap SE code only when use_bootstrap was TRUE", {
  boot_out <- generate_replication_script(list(
    med_result = list(model_string = "y ~ a*x\nm ~ b*x", use_bootstrap = TRUE)
  ))
  expect_match(boot_out, 'se = "bootstrap"')
  boot_5000 <- generate_replication_script(list(
    med_result = list(model_string = "y ~ a*x\nm ~ b*x", use_bootstrap = TRUE, n_bootstrap = 5000, workers = 4L)
  ))
  expect_match(boot_5000, "bootstrap = 5000", fixed = TRUE)    # the number actually used, not a fixed 200
  expect_match(boot_5000, "ncpus = 4L", fixed = TRUE)

  std_out <- generate_replication_script(list(
    med_result = list(model_string = "y ~ a*x\nm ~ b*x", use_bootstrap = FALSE),
    estimator = "ML", missing_choice = "listwise"
  ))
  expect_match(std_out, 'se = "standard"')
  expect_false(grepl('se = "bootstrap"', std_out))
})

test_that("generate_replication_script() adds library(modsem) and the moderation section when a modsem_result is present, using the actual fitted method", {
  out <- generate_replication_script(list(modsem_result = list(model_string = "y ~ x + w + x:w", method = "lms")))
  expect_match(out, "library\\(modsem\\)")
  expect_match(out, 'method = "lms"')
})

test_that("generate_replication_script() switches between thresholds/intercepts group.equal syntax based on categorical vs continuous invariance", {
  cat_out <- generate_replication_script(list(
    cfa_model = "F1 =~ x1 + x2", invariance_result = list(group_var = "grp", categorical = TRUE)
  ))
  # ordinal Scalar needs both (see test-invariance.R)
  expect_match(cat_out, '"thresholds", "intercepts"')

  cont_out <- generate_replication_script(list(
    cfa_model = "F1 =~ x1 + x2", invariance_result = list(group_var = "grp", categorical = FALSE)
  ))
  expect_match(cont_out, '"intercepts"')
  expect_false(grepl('"thresholds"', cont_out))
})

test_that("generate_replication_script() lists every saved model in the registry section as a comment block", {
  out <- generate_replication_script(list(model_registry = list(
    "My CFA" = list(model = "F1 =~ x1 + x2"),
    "My SEM" = list(model = "F2 ~ F1")
  )))
  expect_match(out, "Saved model registry")
  expect_match(out, "Model: My CFA")
  expect_match(out, "Model: My SEM")
})

test_that("diagram_settings_from_input() applies defaults when no input values are set", {
  out <- diagram_settings_from_input(list(), "cfa")
  expect_equal(out$layout, "tree2")
  expect_equal(out$labels, "std")
  expect_equal(out$edge_size, 0.72)
  expect_equal(out$node_size, 6)
  expect_equal(out$latent_size, 9)
  expect_equal(out$label_length, 40)
  expect_false(out$show_residuals)
  expect_false(out$show_intercepts)
  expect_false(out$fade)
})

test_that("diagram_settings_from_input() reads prefixed keys and coerces numeric/logical fields", {
  input <- list(
    cfa_diagram_layout = "circle", cfa_diagram_labels = "name",
    cfa_diagram_edge_size = "1.5", cfa_diagram_node_size = "8",
    cfa_diagram_residuals = TRUE, cfa_diagram_fade = TRUE
  )
  out <- diagram_settings_from_input(input, "cfa")
  expect_equal(out$layout, "circle")
  expect_equal(out$labels, "name")
  expect_equal(out$edge_size, 1.5)
  expect_equal(out$node_size, 8)
  expect_true(out$show_residuals)
  expect_true(out$fade)
})

test_that("diagram_settings_from_input() correctly namespaces by prefix so 'cfa' and 'sem' settings don't collide", {
  input <- list(cfa_diagram_layout = "circle", sem_diagram_layout = "tree")
  out_cfa <- diagram_settings_from_input(input, "cfa")
  out_sem <- diagram_settings_from_input(input, "sem")
  expect_equal(out_cfa$layout, "circle")
  expect_equal(out_sem$layout, "tree")
})

test_that("the script computes categorical omega for ordinal items with the function SEMpathy used", {
  d <- lavaan::HolzingerSwineford1939[, paste0("x", 1:6)]
  for (v in names(d)) d[[v]] <- cut(d[[v]], 4, labels = FALSE)
  m <- "a =~ x1 + x2 + x3\nb =~ x4 + x5 + x6"
  fit <- lavaan::cfa(m, d, ordered = names(d), estimator = "WLSMV")
  s <- generate_replication_script(list(df = d, ordinal_cols = names(d), cfa_model = m, cfa_fit = fit,
                                        latent_vars = list(a = paste0("x", 1:3), b = paste0("x", 4:6)),
                                        estimator = "WLSMV", missing_choice = "pairwise"))
  expect_match(s, "categorical_omega <- function", fixed = TRUE)
  expect_silent(parse(text = s))
  blk <- regmatches(s, regexpr("categorical_omega <- function[\\s\\S]*?\nprint\\(sapply[^\n]*", s, perl = TRUE))
  env <- new.env(); env$cfa_fit <- fit
  out <- utils::capture.output(eval(parse(text = blk), env))
  expect_equal(unname(sapply(c("a", "b"), function(f) env$categorical_omega(fit, f))),
               unname(sapply(c("a", "b"), function(f) categorical_omega(fit, f))))
})
