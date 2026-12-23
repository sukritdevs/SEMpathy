# The APA engine (R/apa_engine.R) is shared with the sibling app; see dev/sync_apa_engine.R.

test_that("the shared APA engine has not been edited without syncing it to the sibling app", {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
  f <- file.path(root, "R", "apa_engine.R")
  recorded <- readLines(testthat::test_path("apa_engine.md5"), warn = FALSE)[1]
  tf <- tempfile(); con <- file(tf, "wb")
  writeLines(readLines(f, warn = FALSE, encoding = "UTF-8"), con, sep = "\n", useBytes = TRUE); close(con)
  expect_identical(unname(tools::md5sum(tf)), recorded,
                   info = "R/apa_engine.R changed: run dev/sync_apa_engine.R to copy it to the other app.")
})

test_that("numbers, symbols and titles follow APA 7", {
  expect_identical(apaw_num0(c(.456, -.004, 1)), c(".46", ".00", "1.00"))
  expect_identical(apaw_num(-1234.5, 1), "\u22121,234.5")
  expect_identical(apaw_p(c(.0004)), "< .001"); expect_identical(apaw_p(.9999), "1.000")
  expect_identical(apaw_typeset("r = -.42 [-0.5, 3-4]"), "r = \u2212.42 [\u22120.5, 3-4]")
  runs <- apaw_stat_runs("N = 200, p < .001, CFI = .95")
  ital <- vapply(runs, function(x) isTRUE(x$pr$italic), NA)
  txt <- vapply(runs, `[[`, "", "value")
  expect_identical(txt[ital], c("N", "p"))
  expect_identical(apaw_sentence_case("The Gaussian Graphical Model in Cross-Sectional and Time-Series Data"),
                   "The Gaussian graphical model in cross-sectional and time-series data")
  expect_identical(apaw_sentence_case("lavaan: An R Package for Structural Equation Modeling"),
                   "lavaan: An R package for structural equation modeling")
  expect_identical(apaw_author_list(list(list(family = "Kan", given = "Kees-Jan"), list(family = "de Jonge", given = "Hannelies"),
                                         list(family = "Epskamp", given = "Sacha"))),
                   "Kan, K. J., de Jonge, H., & Epskamp, S.")
})

test_that("a reference is the same as text and as Word runs, with the right parts in italics", {
  r <- list(type = "journal-article", year = 2020, title = "How to Compare Psychometric Factor and Network Models",
            journal = "Journal of Intelligence", volume = "8", issue = "4", pages = "35", doi = "10.3390/jintelligence8040035",
            authors = list(list(family = "Kan", given = "Kees-Jan"), list(family = "Epskamp", given = "Sacha")))
  txt <- apaw_reference_text(r)
  expect_identical(txt, "Kan, K. J., & Epskamp, S. (2020). How to compare psychometric factor and network models. Journal of Intelligence, 8(4), 35. https://doi.org/10.3390/jintelligence8040035")
  runs <- apaw_reference_runs(r)
  expect_identical(paste(vapply(runs, `[[`, "", "value"), collapse = ""), txt)
  expect_identical(vapply(runs, `[[`, "", "value")[vapply(runs, function(x) isTRUE(x$pr$italic), NA)], c("Journal of Intelligence", "8"))
  # The same italics from the text alone (references typed as text).
  t2 <- apaw_text_reference_runs(txt)
  expect_identical(vapply(t2, `[[`, "", "value")[vapply(t2, function(x) isTRUE(x$pr$italic), NA)], c("Journal of Intelligence", "8"))
  sw <- list(type = "software", year = 2026, title = "Cleome: A network analysis tool", version = "1.0.1", doi = "10.5281/zenodo.25456346",
             authors = list(list(family = "Bhatnagar", given = "Sukrit")))
  expect_match(apaw_reference_text(sw), "^Bhatnagar, S\\. \\(2026\\)\\. Cleome: A network analysis tool \\(Version 1\\.0\\.1\\) \\[Computer software\\]\\. https")
})
