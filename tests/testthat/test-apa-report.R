# Ported from the repo-root test_recent_fixes.R (PART 3). Guards a real
# historical bug: officer::body_add_par(doc, "Results", style = "Title")
# crashed because the blank officer template has no "Title" style — fixed by
# switching to direct bold/20pt fpar/ftext formatting instead of a named
# style. Also exercises the full report generator end to end (including the
# navy-header/zebra-striped table theme), so a broken flextable/officer call
# anywhere in that styling layer surfaces here as a crash or an invalid .docx.

test_that("[regression] R/helpers.R has no risky named 'Title'/'Subtitle' officer styles", {
  helpers_src <- readLines(file.path(project_root(), "R", "helpers.R"), warn = FALSE)
  risky <- grep('style\\s*=\\s*"(Title|Subtitle)"', helpers_src, value = TRUE)
  expect_length(risky, 0)
})

make_fake_rv <- function() {
  df_ord <- simulate_two_group_data(400, ordinal = TRUE)
  model_1f <- build_model_string(list(F1 = c("x1", "x2", "x3")))
  inv_ord <- run_invariance_tests(
    model = model_1f, df = df_ord, group_var = "group",
    ordinal_cols = c("x1", "x2", "x3"), estimator = "WLSMV", missing_method = "listwise",
    type = "cfa"
  )
  summ_ord <- summarise_invariance(inv_ord)
  inv_result_shape <- c(
    summ_ord[c("fit_table", "diff_table", "fits")],
    list(conclusion = "test", inv_level_decisions = NULL, structural_comparison = NULL,
         group_var = "group", step_errors = summ_ord$step_errors,
         categorical = inv_ord$categorical, model = inv_ord$model, type = inv_ord$type)
  )
  # Normality tests need continuous data, not the ordinal-factor x1/x2/x3
  # used for the invariance fixture above — mirrors the original script's
  # separate df_norm fixture (PART 1) rather than reusing df_ord.
  set.seed(2026)
  df_continuous <- data.frame(normal_var = rnorm(300, 0, 1), skewed_var = rexp(300, rate = 1))
  norm_tbl <- run_normality_tests(df_continuous, c("normal_var", "skewed_var"))

  list(
    df = df_ord,
    estimator = "WLSMV",
    missing_choice = "listwise",
    ordinal_cols = c("x1", "x2", "x3"),
    cfa_fit = inv_ord$config,
    reliability_results = data.frame(Factor = "F1", N_Items = 3, Alpha = 0.81, Omega = 0.83),
    desc_result = data.frame(Variable = c("x1", "x2", "x3"), N = 800, Mean = 0, SD = 1, Skewness = 0.1, Kurtosis = -0.2),
    normality_result = norm_tbl,
    invariance_result = inv_result_shape
  )
}

test_that("generate_apa_report() completes without error on a realistic fake session", {
  rv_fake <- make_fake_rv()
  tmp_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp_docx, force = TRUE), add = TRUE)

  expect_no_error(generate_apa_report(rv_fake, tmp_docx))
})

test_that("generate_apa_report() output is a non-empty, structurally valid .docx", {
  rv_fake <- make_fake_rv()
  tmp_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp_docx, force = TRUE), add = TRUE)

  generate_apa_report(rv_fake, tmp_docx)
  expect_true(file.exists(tmp_docx))
  expect_gt(file.info(tmp_docx)$size, 0)
  # A .docx is a zip archive; confirm it's structurally real, not just a
  # non-empty file (catches "wrote garbage but didn't crash" false positives).
  expect_no_error(officer::read_docx(tmp_docx))
})

test_that("generate_apa_report() handles a minimal session (only data, no fitted models) without error", {
  df_ord <- simulate_two_group_data(200, ordinal = FALSE)
  rv_minimal <- list(df = df_ord, estimator = "ML", missing_choice = "listwise", ordinal_cols = character(0))
  tmp_docx <- tempfile(fileext = ".docx")
  on.exit(unlink(tmp_docx, force = TRUE), add = TRUE)

  expect_no_error(generate_apa_report(rv_minimal, tmp_docx))
  expect_true(file.exists(tmp_docx))
})

test_that("[regression] report headings are not numbered (APA headings carry no numbers)", {
  skip_if_not_installed("officer")
  path <- withr::local_tempfile(fileext = ".docx")
  rv <- list(df = load_example("campus")$df, latent_vars = list(),
             reliability_results = data.frame(Factor = "A", N_Items = 3, Alpha = .8, Omega = .82, Alpha_95_CI = "[0.75, 0.84]", Omega_95_CI = "[0.77, 0.85]"))
  generate_apa_report(rv, path)
  dir <- withr::local_tempdir()
  utils::unzip(path, exdir = dir)
  styles <- paste(readLines(file.path(dir, "word", "styles.xml"), warn = FALSE), collapse = "\n")
  blocks <- regmatches(styles, gregexpr("<w:style [^>]*>.*?</w:style>", styles, perl = TRUE))[[1]]
  headings <- blocks[grepl("<w:name w:val=\"heading [1-9]\"", blocks)]
  expect_gt(length(headings), 0)
  expect_false(any(grepl("<w:numPr>", headings, fixed = TRUE)))
  expect_true(any(officer::docx_summary(officer::read_docx(path))$text == "Method"))
})
