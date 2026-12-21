# Citations: every reference shown comes from its Crossref record (inst/extdata/references.json,
# built by dev/check_references.R), and every in-text label agrees with that record. These
# checks run offline; the online comparison is dev/check_references.R.

records <- reference_records()

test_that("every reference has a Crossref record, and every label matches it", {
  expect_setequal(names(records), names(REFS))
  problems <- Filter(Negate(is.null), lapply(names(REFS), function(k) reference_label_problem(k, records[[k]])))
  expect_equal(unlist(problems), NULL)
  expect_true(all(tolower(vapply(REFS, `[[`, "", "doi")) == vapply(names(REFS), function(k) records[[k]]$doi, "")))
})

test_that("a wrong label would be caught", {
  wrong <- records$hu_bentler
  wrong$authors[[1]]$family <- "Smith"
  expect_match(reference_label_problem("hu_bentler", wrong), "first author is Smith")
  wrong <- records$hu_bentler; wrong$year <- 2010
  expect_match(reference_label_problem("hu_bentler", wrong), "Crossref says 2010")
})

test_that("APA references are formatted from the records", {
  text <- apa_reference_text(records$hu_bentler, REFS$hu_bentler$doi)
  expect_equal(text, paste("Hu, L., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure analysis:",
    "Conventional criteria versus new alternatives. Structural Equation Modeling: A Multidisciplinary Journal, 6(1), 1\u201355.",
    "https://doi.org/10.1080/10705519909540118"))
  expect_match(apa_reference_text(records$wang_maxwell), "^Wang, L\\., & Maxwell")      # nickname in parentheses dropped
  expect_false(grepl("&amp;", apa_reference_text(records$kenny_rmsea), fixed = TRUE))
  expect_match(apa_reference_text(records$putnick), "Developmental Review, 41, 71\u201390")
  expect_match(apa_reference_text(records$cronbach, REFS$cronbach$doi), "10.1007/BF02310555", fixed = TRUE)
  expect_match(as.character(apa_reference("hu_bentler")), "<em>Structural Equation Modeling")
  expect_match(as.character(cite_narrative("usami")), ">Usami et al. \\(2019\\)<")
})

test_that("every glossary source and every citation in the code is a known reference", {
  code <- paste(unlist(lapply(list.files(file.path(project_root(), "R"), full.names = TRUE), readLines, warn = FALSE)), collapse = "\n")
  cited <- unlist(regmatches(code, gregexpr('(?<=cite_narrative\\(")[a-z0-9_]+', code, perl = TRUE)))
  braces <- unlist(regmatches(code, gregexpr("(?<=\\{)@?[a-z0-9_]+(?:; ?@?[a-z0-9_]+)*(?=\\})", code, perl = TRUE)))
  braces <- sub("^@", "", trimws(unlist(strsplit(braces, ";"))))
  braces <- braces[braces %in% names(REFS) | grepl("_", braces)]
  expect_equal(setdiff(c(cited, braces), names(REFS)), character(0))
  glossary <- unlist(lapply(unlist(GLOSSARY, recursive = FALSE), `[[`, "refs"))
  expect_equal(setdiff(glossary, names(REFS)), character(0))
})
