# The generated Methods section: it describes what was run, cites what it relies on, and its
# reference list holds exactly the works cited.

campus_state <- function() {
  d <- load_example("campus")$df; d$WEL4r <- reverse_item(d$WEL4r, 1, 5)
  scales <- list(Support = paste0("SUP", 1:4), Efficacy = paste0("EFF", 1:4), Stress = paste0("STR", 1:4),
                 Wellbeing = c(paste0("WEL", 1:3), "WEL4r"))
  m <- build_model_string(scales)
  rv <- list(df = d, latent_vars = scales, estimator = "WLSMV", missing_choice = "pairwise", ordinal_cols = names(d)[1:16],
             cfa_model = m, cfa_fit = suppressWarnings(fit_cfa(m, d, names(d)[1:16], "WLSMV")), reliability_results = data.frame(a = 1),
             specs = list(), decision_log = list(list(id = 1, step = "CFA", decision = "Added WEL1 ~~ WEL2", choice = "", reason = "Shared wording",
                                                    needs_reason = TRUE, superseded = FALSE)))
  rv$sem_fit <- suppressWarnings(fit_sem_model(paste(m, "Wellbeing ~ Support + Efficacy + Stress", sep = "\n"), d, names(d)[1:16], "WLSMV"))
  rv
}

test_that("the Methods section describes the analyses that were run, in APA style", {
  sections <- methods_sections(campus_state())
  text <- methods_text(sections)
  expect_equal(vapply(sections, `[[`, "", "heading"),
               c("Software", "Sample and Missing Data", "Measurement Model", "Model Modification", "Structural Model"))
  expect_match(text, sprintf("lavaan %s (Rosseel, 2012)", utils::packageDescription("lavaan", fields = "Version")), fixed = TRUE)
  expect_match(text, "four correlated factors")                      # APA: numbers below 10 in words
  expect_match(text, "One post hoc modification")
  expect_match(text, "WEL1 ~~ WEL2 (Shared wording)", fixed = TRUE)
  expect_match(text, "WLSMV estimator (Flora & Curran, 2004; Muth\u00e9n, 1984)", fixed = TRUE)
  expect_match(text, "CFI = 1.000", fixed = TRUE)
  expect_match(text, "structural part is saturated")
  expect_false(grepl(") (", text, fixed = TRUE))                     # no back-to-back parentheses
  expect_false(grepl("\\{|\\}", text))                               # every citation marker resolved
})

test_that("the reference list holds exactly the works cited, formatted in APA", {
  sections <- methods_sections(campus_state())
  keys <- methods_keys(sections)
  expect_setequal(keys, c("sempathy", "rosseel", "muthen_1984", "flora_curran", "hu_bentler", "marsh", "mcneish_dfi", "raykov_1997",
                          "cronbach", "mcneish", "maccallum", "flora_2020", "kelley_pornprasertmanit", "green_yang", "savalei_2021"))
  refs <- methods_references_text(keys)
  expect_equal(refs, sort(refs))
  expect_match(refs[1], "^Bhatnagar, S\\. \\(2026\\)\\. SEMpathy.*\\[Computer software\\]\\. https://doi.org/10.5281/zenodo.25495148$")   # SEMpathy cites itself
  expect_match(refs[2], "^Cronbach, L\\. J\\. \\(1951\\)")
  expect_true(all(grepl("https://doi.org/", refs, fixed = TRUE)))
})

test_that("each analysis adds its own paragraph and sources", {
  rv <- list(df = load_example("panel")$df, latent_vars = list(), specs = list(), decision_log = list(), lon = list(shape = "panel"))
  rv$panel_result <- fit_panel_models(rv$df, list(stress = paste0("stress_t", 1:4), sleep = paste0("sleep_t", 1:4)))
  rv$dsem_result <- list(vars = c("mood", "rumination"), preset = "means", chains = 2, iter = 1000, divergent = 0,
    summary = data.frame(Param = "phi(1)_11", Type = "Fixed effect", mean = .3, sd = .02, `2.5%` = .26, `97.5%` = .34,
                         Rhat = 1.001, Bulk_ESS = 800, Tail_ESS = 700, check.names = FALSE))
  sections <- methods_sections(rv)
  text <- methods_text(sections)
  expect_true(all(c("Panel Model", "Dynamic Structural Equation Model") %in% vapply(sections, `[[`, "", "heading")))
  expect_match(text, "following Mulder and Hamaker (2021)", fixed = TRUE) |> tryCatch(error = function(e) expect_match(text, "following Mulder & Hamaker (2021)", fixed = TRUE))
  expect_match(text, "four waves|4 waves")
  expect_true(all(c("hamaker_riclpm", "satorra_bentler", "asparouhov_dsem", "vehtari_rhat") %in% methods_keys(sections)))
  expect_match(as.character(methods_html(sections)), "https://doi.org/10.1037/a0038889", fixed = TRUE)
})

test_that("rendered citations and references have no space before punctuation", {
  sections <- methods_sections(campus_state())
  html <- as.character(methods_html(sections))
  expect_false(grepl("</a>\\) [.,;]|</a> [,.;)]", html))
  ref <- as.character(apa_reference("cronbach"))
  expect_match(ref, "<em>Psychometrika</em>, <em>16</em>(3), 297\u2013334.", fixed = TRUE)
})

test_that("fixed parameters show no standard error or interval, as in lavaan", {
  fit <- campus_state()$cfa_fit
  table <- param_table(fit, "=~")
  markers <- table$Estimate == 1 & is.na(table$SE)
  expect_equal(sum(markers), 4)                                     # one marker per factor
  expect_true(all(table$`95% CI`[markers] == "\u2014"))
  expect_false(any(is.na(table$SE[!markers])))
})

test_that("the Results section reports the numbers in APA style", {
  results <- results_sections(campus_state())
  text <- methods_text(results)
  expect_equal(vapply(results, `[[`, "", "heading"), c("Measurement Model", "Structural Model"))
  expect_match(text, "The four-factor measurement model fit the data well, \u03c7\u00b2(98) = 94.14", fixed = TRUE)
  expect_match(text, "Standardized loadings ranged from .66 to .81", fixed = TRUE)
  expect_match(text, "All heterotrait-monotrait ratios were below .85 (maximum = .60), supporting discriminant validity (Henseler et al., 2015)", fixed = TRUE)
  expect_match(text, "Support predicted Wellbeing (\u03b2 = .29, p < .001)", fixed = TRUE)
  expect_match(text, "of the variance in Wellbeing")
  expect_true("henseler" %in% methods_keys(results))
})

test_that("the Word report carries the same Method section and one merged reference list", {
  skip_if_not_installed("officer")
  path <- withr::local_tempfile(fileext = ".docx")
  rv <- campus_state()
  rv$variable_labels <- character(0)
  rv$reliability_results <- suppressWarnings(run_reliability(rv$df, rv$latent_vars))
  generate_apa_report(rv, path)
  text <- officer::docx_summary(officer::read_docx(path))$text
  expect_true(all(c("Method", "Software", "Measurement Model", "Model Modification", "References") %in% text))
  expect_true(any(grepl("WLSMV estimator (Flora & Curran, 2004; Muth\u00e9n, 1984)", text, fixed = TRUE)))
  refs <- text[grepl("https://doi.org/", text, fixed = TRUE)]
  expect_true(any(startsWith(refs, "Raykov, T. (1997)")))
  expect_false(any(duplicated(tolower(sub(".*https://doi.org/", "", refs)))))     # each work once
  expect_equal(refs, refs[order(tolower(refs))])
})

test_that("bootstrapped mediation is described as percentile intervals, with the reason cited", {
  rv <- campus_state()
  rv$med_result <- list(use_bootstrap = TRUE, n_bootstrap = 5000, table = data.frame(a = 1))
  text <- methods_text(methods_sections(rv))
  expect_match(text, "percentile bootstrap confidence intervals based on 5,000 resamples", fixed = TRUE)
  expect_match(text, "Fritz et al., 2012", fixed = TRUE)
  expect_false(grepl("\\{|\\}", text))
  rv$med_result$use_bootstrap <- FALSE
  expect_match(methods_text(methods_sections(rv)), "delta-method confidence intervals (Preacher", fixed = TRUE)
})

test_that("the Method text says how factors were scaled and reports the screened distributions (Jackson et al., 2009)", {
  rv <- campus_state()
  rv$normality_result <- run_normality_tests(rv$df, names(rv$df)[1:16])
  text <- methods_text(methods_sections(rv))
  expect_match(text, "Each factor was scaled by fixing its first loading to 1.", fixed = TRUE)
  expect_match(text, "Univariate skewness of the 16 screened variables ranged from")
  skew <- regmatches(text, regexpr("Univariate skewness[^.]*\\.[^.]*\\.[^.]*\\.", text))
  expect_false(grepl("-[0-9.]", skew))   # minus signs, not hyphens
})
