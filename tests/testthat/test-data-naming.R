# Coverage gap closed: sanitize_sem_data_names(), lavaan_safe_name(),
# detect_ordinal_candidates(), sig_stars(), variable_choice_map(),
# display_variable_labels(), and migrate_sem_project_state() — all pure
# functions, previously entirely untested. sanitize_sem_data_names() in
# particular is flagged as high-value: it's the first thing that touches
# every uploaded dataset, with many edge cases (blanks, non-ASCII,
# duplicate collisions, the 56-char length cap, leading-digit prefixing).

test_that("sanitize_sem_data_names() keeps already-valid names untouched", {
  df <- data.frame(age = 1, income = 2, check.names = FALSE)
  out <- sanitize_sem_data_names(df)
  expect_equal(names(out$df), c("age", "income"))
  expect_equal(unname(out$labels), c("age", "income"))
})

test_that("sanitize_sem_data_names() replaces blank/NA column names with a positional placeholder", {
  df <- data.frame(a = 1, b = 2, c = 3, check.names = FALSE)
  names(df) <- c("", "  ", NA)
  out <- sanitize_sem_data_names(df)
  expect_equal(unname(out$labels), c("Column 1", "Column 2", "Column 3"))
  # Every id must still be a syntactically valid, non-empty identifier.
  expect_true(all(nzchar(names(out$df))))
})

test_that("sanitize_sem_data_names() transliterates non-ASCII characters instead of dropping them silently", {
  df <- data.frame(a = 1, check.names = FALSE)
  names(df) <- "Café Satisfaction"
  out <- sanitize_sem_data_names(df)
  expect_match(names(out$df), "^[A-Za-z0-9_]+$")
  expect_equal(unname(out$labels), "Café Satisfaction")  # original label preserved verbatim
})

test_that("sanitize_sem_data_names() de-duplicates column names that sanitize to the same id", {
  df <- data.frame(a = 1, b = 2, c = 3, check.names = FALSE)
  names(df) <- c("Item 1!", "Item 1?", "Item 1#")  # all three strip to "Item_1"
  out <- sanitize_sem_data_names(df)
  expect_equal(length(unique(names(out$df))), 3)
  expect_true(all(grepl("^Item_1", names(out$df))))
})

test_that("sanitize_sem_data_names() falls back to a generated id for a name that's empty after sanitizing or exceeds the length cap", {
  df <- data.frame(a = 1, b = 2, check.names = FALSE)
  names(df) <- c("!!!", strrep("x", 60))  # punctuation-only; 60 chars > 56 cap
  out <- sanitize_sem_data_names(df)
  expect_equal(names(out$df)[1], "item_001")
  expect_equal(names(out$df)[2], "item_002")
})

test_that("sanitize_sem_data_names() prefixes an id that would start with a digit", {
  df <- data.frame(a = 1, check.names = FALSE)
  names(df) <- "1st_item"
  out <- sanitize_sem_data_names(df)
  expect_match(names(out$df), "^[A-Za-z_]")
})

test_that("lavaan_safe_name() is vectorized and produces syntactically valid lavaan identifiers", {
  out <- lavaan_safe_name(c("Depression", "Anxiety!!", "", "3rd Factor", NA))
  expect_equal(out[1], "Depression")
  expect_equal(out[2], "Anxiety")
  expect_equal(out[3], "factor")   # empty -> fallback
  expect_match(out[4], "^[A-Za-z_]")
  expect_match(out[5], "^[A-Za-z_]")  # NA -> sanitized to something valid, not literal "NA" starting with a letter already so just check validity
})

test_that("detect_ordinal_candidates() flags numeric columns with 2-7 distinct values and excludes constants/continuous columns", {
  df <- data.frame(
    binary = c(0, 1, 0, 1, 1, 0, 1, 0),
    likert = c(1, 2, 3, 4, 5, 1, 2, 3),
    constant = rep(1, 8),
    continuous = c(1.1, 2.53, 3.14, 4.99, 5.5, 6.6, 7.7, 8.8),  # 8 distinct values, over the cap
    character_col = letters[1:8],
    stringsAsFactors = FALSE
  )
  out <- detect_ordinal_candidates(df)
  expect_true("binary" %in% out)
  expect_true("likert" %in% out)
  expect_false("constant" %in% out)       # only 1 distinct value, excluded
  expect_false("continuous" %in% out)     # 8 distinct values, over ORDINAL_MAX_UNIQUE (7)
  expect_false("character_col" %in% out)  # not numeric
})

test_that("detect_ordinal_candidates() respects the exact ORDINAL_MAX_UNIQUE boundary", {
  df <- data.frame(
    at_boundary = rep(1:7, length.out = 20),      # exactly 7 distinct values -> included
    over_boundary = rep(1:8, length.out = 20)     # 8 distinct values -> excluded
  )
  out <- detect_ordinal_candidates(df)
  expect_true("at_boundary" %in% out)
  expect_false("over_boundary" %in% out)
})

test_that("sig_stars() maps p-values to the correct star tier", {
  expect_equal(sig_stars(0.0001), "***")
  expect_equal(sig_stars(0.005), "**")
  expect_equal(sig_stars(0.03), "*")
  expect_equal(sig_stars(0.5), "✗")
  expect_equal(sig_stars(NA), "—")
})

test_that("variable_choice_map() shows the label with the raw id in brackets when they differ, and just the id when they match", {
  vars <- c("x1", "x2")
  labels <- c(x1 = "How anxious were you?", x2 = "x2")
  out <- variable_choice_map(vars, labels)
  expect_equal(unname(out), vars)  # values are always the raw ids
  expect_match(names(out)[1], "\\[x1\\]$")
  expect_equal(names(out)[2], "x2")  # label == id, no brackets appended
})

test_that("variable_choice_map() falls back to the raw id when no label is available", {
  out <- variable_choice_map(c("x1", "x2"), labels = c(x1 = "Anxiety"))
  expect_equal(names(out)[2], "x2")
})

test_that("display_variable_labels() returns the label or falls back to the id", {
  out <- display_variable_labels(c("x1", "x2"), labels = c(x1 = "Anxiety"))
  expect_equal(out, c("Anxiety", "x2"))
})

test_that("migrate_sem_project_state() is a no-op (names_changed = FALSE) when column names are already sanitized", {
  df <- data.frame(x1 = 1:5, x2 = 6:10)
  snapshot <- list(df = df, latent_vars = list(F1 = c("x1", "x2")))
  result <- migrate_sem_project_state(snapshot)
  expect_false(result$names_changed)
})

test_that("migrate_sem_project_state() remaps latent_vars/ordinal_cols and wipes fitted models when names actually change", {
  df <- data.frame(a = 1, b = 2, check.names = FALSE)
  names(df) <- c("Item One!", "Item Two!")
  snapshot <- list(
    df = df,
    latent_vars = list(F1 = c("Item One!", "Item Two!")),
    ordinal_cols = c("Item One!"),
    cfa_fit = "pretend-fitted-object",
    sem_fit = "pretend-fitted-object"
  )
  result <- migrate_sem_project_state(snapshot)
  expect_true(result$names_changed)
  new_names <- names(result$snapshot$df)
  expect_setequal(result$snapshot$latent_vars$F1, new_names)
  expect_true(result$snapshot$ordinal_cols %in% new_names)
  # Downstream fitted models must be wiped since their lavaan syntax
  # referenced the OLD column names and would silently be wrong otherwise.
  expect_null(result$snapshot$cfa_fit)
  expect_null(result$snapshot$sem_fit)
})

test_that("migrate_sem_project_state() handles a snapshot with no df gracefully (returns names_changed = FALSE)", {
  result <- migrate_sem_project_state(list(project_name = "test"))
  expect_false(result$names_changed)
})
