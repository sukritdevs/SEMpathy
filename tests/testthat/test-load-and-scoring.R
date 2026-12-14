# File loading faults and the three "say what you are doing" changes, all on simulated data.

write_bytes <- function(text, encoding = "UTF-8") {
  path <- tempfile(fileext = ".csv")
  writeBin(iconv(paste0(paste(text, collapse = "\n"), "\n"), "UTF-8", encoding, toRaw = TRUE)[[1]], path)
  path
}

test_that("a semicolon CSV with decimal commas loads as numeric columns (was one column)", {
  out <- read_data_file(write_bytes(c("a;b;group", "1,5;3;x", "2,25;4;y", "-0,5;;x")))
  expect_equal(names(out), c("a", "b", "group"))
  expect_equal(out$a, c(1.5, 2.25, -0.5))
  expect_equal(out$b, c(3, 4, NA))
})

test_that("semicolon files with decimal points, tabs and quoted headers are read correctly", {
  points <- read_data_file(write_bytes(c("a;b", "1.5;2", "2.5;3")))
  expect_equal(points$a, c(1.5, 2.5))
  tabs <- read_data_file(write_bytes(c("a\tb", "1\t2")))
  expect_equal(names(tabs), c("a", "b"))
  commas_in_names <- read_data_file(write_bytes(c('"Age, years";"Score, total"', "20;3")))
  expect_equal(names(commas_in_names), c("Age, years", "Score, total"))
  long_question <- read_data_file(write_bytes(c('"I feel; often,', 'very; very; tired",b', "1,2", "3,4")))
  expect_equal(ncol(long_question), 2)
  semicolon_in_name <- read_data_file(write_bytes(c('"a;b;c",d', "1,2")))
  expect_equal(names(semicolon_in_name), c("a;b;c", "d"))
})

test_that("a Windows-1252 CSV loads (was 'invalid UTF-8'), even with the accent far down", {
  out <- read_data_file(write_bytes(c("Caf\u00e9;x", "Ren\u00e9;1"), "windows-1252"))
  expect_equal(names(out), c("Caf\u00e9", "x"))
  expect_equal(out[[1]], "Ren\u00e9")
  expect_no_error(sanitize_sem_data_names(out))
  late <- read_data_file(write_bytes(c("name,x", rep("a,1", 400), "Ren\u00e9,2"), "windows-1252"))
  expect_equal(late$name[401], "Ren\u00e9")
})

# A minimal .xlsx written with base R: column b is blank until `from`.
write_sparse_xlsx <- function(n = 1500, from = 1201) {
  dir <- tempfile(); dir.create(file.path(dir, "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "xl", "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "xl", "worksheets"))
  put <- function(name, ...) writeLines(c('<?xml version="1.0" encoding="UTF-8"?>', ...), file.path(dir, name))
  ns <- 'xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"'
  rel <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  put("[Content_Types].xml", '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">',
      '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>',
      '<Default Extension="xml" ContentType="application/xml"/>',
      '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>',
      '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/></Types>')
  relations <- function(target, type) sprintf(
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="%s/%s" Target="%s"/></Relationships>',
    rel, type, target)
  put("_rels/.rels", relations("xl/workbook.xml", "officeDocument"))
  put("xl/_rels/workbook.xml.rels", relations("worksheets/sheet1.xml", "worksheet"))
  put("xl/workbook.xml", sprintf('<workbook %s xmlns:r="%s"><sheets><sheet name="s" sheetId="1" r:id="rId1"/></sheets></workbook>', ns, rel))
  cell <- function(ref, v) sprintf('<c r="%s"><v>%s</v></c>', ref, v)
  text <- function(ref, v) sprintf('<c r="%s" t="inlineStr"><is><t>%s</t></is></c>', ref, v)
  rows <- vapply(seq_len(n), function(i) sprintf('<row r="%d">%s%s</row>', i + 1L, cell(paste0("A", i + 1L), i),
    if (i >= from) cell(paste0("B", i + 1L), 2 + i %% 4) else ""), "")
  put("xl/worksheets/sheet1.xml", sprintf('<worksheet %s><sheetData><row r="1">%s%s</row>', ns, text("A1", "a"), text("B1", "b")),
      rows, "</sheetData></worksheet>")
  path <- tempfile(fileext = ".xlsx")
  old <- setwd(dir); on.exit(setwd(old))
  zip::zip(path, list.files(".", recursive = TRUE, all.files = TRUE))
  path
}

test_that("numbers in an Excel column that starts after row 1000 stay numbers (became TRUE)", {
  out <- read_data_file(write_sparse_xlsx())
  expect_type(out$b, "double")
  expect_equal(out$b[1201:1204], 2 + (1201:1204) %% 4)
  expect_equal(sum(!is.na(out$b)), 300)
})

test_that("the assumed response scale is pooled over the scale, and a bad range is refused", {
  d <- data.frame(q1 = c(1, 5), q2 = c(2, 4), q3 = c("a", "b"))
  coding <- assumed_reverse_coding(d, list(q = names(d)), "q2")
  expect_equal(unlist(coding[c("low", "high", "observed_low", "observed_high")], use.names = FALSE), c(1, 5, 2, 4))
  expect_null(reverse_range_problem(d$q2, 1, 5))
  expect_match(reverse_range_problem(d$q2, 1, 3), "outside")
  expect_match(reverse_range_problem(d$q2, 5, 1), "below")
  expect_match(reverse_range_problem(d$q2, NA_real_, 5), "enter both")
  expect_equal(reverse_item(c(2, 4), 1, 5), c(4, 2))
  expect_equal(describe_reverse_coding(1, 3), "1 \u2192 3, 2 \u2192 2, 3 \u2192 1")
  expect_match(describe_reverse_coding(0, 100), "new = 100 - old")
})

test_that("the replication script reverses on the confirmed scale", {
  out <- generate_replication_script(list(reversed_items = c("q3", "q7"), reverse_ranges = list(q3 = c(1, 5))))
  expect_match(out, 'df[["q3"]] <- 6 - df[["q3"]]', fixed = TRUE)
  expect_match(out, 'for (col in "q7") df[[col]] <- reverse_item(df[[col]])', fixed = TRUE)
})

test_that("blank sum scores are counted", {
  d <- data.frame(a = c(1, 2, NA, NA), b = c(1, NA, 3, NA))
  out <- compute_scale_totals(d, list(S = c("a", "b")), "both")
  expect_match(out$notes[1], "2 of 4 rows are averaged over fewer than 2 items; 1 rows with no answers are blank")
  expect_match(out$notes[2], "S_sum: blank for 3 of 4 rows")
  expect_length(compute_scale_totals(d[1, ], list(S = c("a", "b")), "both")$notes, 0)
})

test_that("moderation reports how many rows the fit used", {
  set.seed(1); n <- 300
  x <- rnorm(n); z <- rnorm(n); y <- .4 * x + .3 * z + .2 * x * z + rnorm(n, sd = .7)
  mk <- function(f) .8 * f + rnorm(n, sd = .6)
  d <- data.frame(x1 = mk(x), x2 = mk(x), x3 = mk(x), z1 = mk(z), z2 = mk(z), z3 = mk(z),
                  y1 = mk(y), y2 = mk(y), y3 = mk(y), unused = rnorm(n))
  d$x1[1:40] <- NA; d$y2[30:60] <- NA; d$unused[61:90] <- NA
  model <- "X =~ x1+x2+x3\nZ =~ z1+z2+z3\nY =~ y1+y2+y3\nY ~ X + Z + X:Z"
  for (method in c("qml", "dblcent")) {
    fit <- suppressWarnings(run_modsem(model, d, method))
    expect_equal(modsem_rows_used(fit), 240)
  }
  expect_match(describe_rows_used(240, 300), "240 of 300. 60 rows")
  expect_equal(describe_rows_used(300, 300), "Rows used: all 300.")
})

# q3 is negatively keyed on a 1-5 scale on which nobody answered 5.
reverse_state <- function() {
  set.seed(2); f <- rnorm(200)
  item <- function(s = 1) pmin(4, pmax(1, round(2.5 + s * f + rnorm(200, sd = .4))))
  d <- data.frame(q1 = item(), q2 = item(), q3 = item(-1))
  shiny::reactiveValues(df = d, df_original = d, latent_vars = list(), custom_lvs = list(),
                        hidden_vars = character(0), lv_expanded = character(0))
}

test_that("nothing is reversed until the answer scale is confirmed, and it can be corrected", {
  rv <- reverse_state()
  original <- shiny::isolate(rv$df$q3)
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(reverse_q = "q3", confirm_scales_btn = 1)
    expect_equal(rv$df$q3, original)                  # asked first
    expect_length(rv$latent_vars, 0)
    expect_match(as.character(output$reverse_preview_ui$html), "1 \u2192 4", fixed = TRUE)
    session$setInputs(rev_high_1_1 = 3, confirm_reverse_btn = 1)
    expect_equal(rv$df$q3, original)                  # a range the data fall outside is refused
    session$setInputs(rev_high_1_1 = 5, confirm_reverse_btn = 2)
    expect_equal(rv$df$q3, 6 - original)              # not 5 - x, which the observed range gives
    expect_equal(rv$reverse_ranges, list(q3 = c(1, 5)))
    expect_equal(rv$latent_vars, list(q = c("q1", "q2", "q3")))
    session$setInputs(reverse_q = "q3", confirm_scales_btn = 2)
    session$setInputs(confirm_reverse_btn = 3)        # the confirmed scale is offered again
    expect_equal(rv$df$q3, 6 - original)
  })
})

test_that("no question is asked when nothing is ticked", {
  rv <- reverse_state()
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(confirm_scales_btn = 1)
    expect_length(rv$latent_vars, 1)
    expect_length(rv$reversed_items, 0)
  })
})

test_that("a flagged text column cannot be reversed and does not end the session", {
  d <- data.frame(q1 = rep(1:5, 20), q2 = rep(1:5, 20), q3r = rep(c("a", "b", "c", "d", "e"), 20))
  rv <- shiny::reactiveValues(df = d, df_original = d, latent_vars = list(), custom_lvs = list(),
                              hidden_vars = character(0), lv_expanded = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$flushReact()
    expect_match(as.character(output$reverse_coding_ui$html), "cannot be reversed here", fixed = TRUE)
    expect_no_warning(session$setInputs(reverse_q = "q3r", confirm_scales_btn = 1))
    expect_equal(rv$df$q3r, d$q3r)
    expect_length(rv$latent_vars, 1)
  })
})

test_that("the note about blank sums is shown with the scores", {
  d <- data.frame(a1 = c(1, 2, NA, 4, 5), a2 = c(1, 2, 3, 4, 5))
  rv <- shiny::reactiveValues(df = d, df_original = d, latent_vars = list(a = c("a1", "a2")),
                              custom_lvs = list(), hidden_vars = character(0), lv_expanded = character(0),
                              totals_added = character(0), variable_labels = character(0))
  shiny::testServer(server_scales, args = list(rv = rv), {
    session$setInputs(totals_type = "sum", compute_totals_btn = 1)
    expect_match(as.character(output$totals_missing_ui$html), "a_sum: blank for 1 of 5 rows")
  })
  expect_match(as.character(scalesUI("s")), "Blank means", fixed = TRUE)
  expect_match(as.character(moderationUI("m")), "Moderation needs complete data", fixed = TRUE)
})

test_that("the replication script's read line works on a Windows-1252 semicolon file", {
  path <- write_bytes(c("Région;score", "Sud-ést;1,5", "Nord;2"), "windows-1252")
  script <- generate_replication_script(list())
  expect_match(script, 'fileEncoding = "windows-1252"', fixed = TRUE)
  df <- read.csv2(path, check.names = FALSE, fileEncoding = "windows-1252")
  expect_equal(sanitize_sem_data_names(df)$df, sanitize_sem_data_names(read_data_file(path))$df)
})
