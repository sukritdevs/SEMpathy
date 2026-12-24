# ── APA 7 typesetting engine, shared by SEMpathy and Cleome ───────────────────
# apa_engine version: 2
#
# This file is identical in both repositories. After editing it in one, run
#   Rscript dev/sync_apa_engine.R <path to the other repository>
# which copies it across and records its checksum in tests/testthat/apa_engine.md5 in both;
# tests/testthat/test-apa-engine.R fails while the file and the recorded checksum disagree.
#
# Plain functions with no app state: text, numbers, Word runs and paragraphs (officer), the
# reference list and the heading fix for the saved file. Each app keeps its own report layout,
# tables and wording; only what APA prescribes the same way for both lives here.

APAW_FONT <- "Times New Roman"
APAW_SIZE <- 12

# ── Numbers ───────────────────────────────────────────────────────────────────

# Minus signs, not hyphens: "-.42" -> "\u2212.42" (at the start or after a space or bracket).
apaw_typeset <- function(text) gsub("(^|[\\s(\\[])-(?=[.0-9])", "\\1\u2212", text, perl = TRUE)

# A statistic that cannot exceed 1 in absolute value (p, r, beta, CFI, RMSEA ...): no leading
# zero. Rounds first, so -0.004 is ".00", never "-.00".
apaw_num0 <- function(x, digits = 2) {
  if (length(x) != 1) return(vapply(x, apaw_num0, "", digits = digits))
  if (is.null(x) || is.na(x)) return("\u2014")
  s <- formatC(round(x, digits) + 0, format = "f", digits = digits)
  apaw_typeset(sub("^(-?)0\\.", "\\1.", s))
}
# Any other number, with its leading zero, a thousands separator and a minus sign.
apaw_num <- function(x, digits = 2) {
  if (length(x) != 1) return(vapply(x, apaw_num, "", digits = digits))
  if (is.null(x) || is.na(x)) return("\u2014")
  apaw_typeset(formatC(round(x, digits) + 0, format = "f", digits = digits, big.mark = ","))
}
# A p value as it stands after "p": "< .001" or ".042" (1.000 when it rounds to 1).
apaw_p <- function(p) {
  if (is.null(p) || is.na(p)) return("\u2014")
  if (p < .001) "< .001" else apaw_num0(p, 3)
}

# ── Word runs and paragraphs (officer) ───────────────────────────────────────

apaw_fp <- function(italic = FALSE, bold = FALSE, size = APAW_SIZE, font = APAW_FONT)
  officer::fp_text(italic = italic, bold = bold, font.size = size, font.family = font)

# Text as runs: statistical symbols in Latin letters in italics (N, M, SD, SE, p, t, F, r, b, B,
# z, df) where they stand before =, <, >, \u2264, \u2265 or "("; Greek letters and abbreviations
# (CI, CFI, RMSEA) stay upright. `italic = TRUE` sets the whole text in italics.
apaw_stat_runs <- function(text, size = APAW_SIZE, font = APAW_FONT, italic = FALSE) {
  text <- apaw_typeset(text)
  plain <- apaw_fp(italic = italic, size = size, font = font)
  ital <- apaw_fp(italic = TRUE, size = size, font = font)
  re <- "(?<![[:alpha:]\\p{L}])(N|n|M|SD|SE|p|t|F|r|b|B|z|df)(?=\\s?(=|<|>|\u2264|\u2265|\\())"
  hits <- gregexpr(re, text, perl = TRUE)[[1]]
  if (hits[1] == -1) return(list(officer::ftext(text, plain)))
  runs <- list(); pos <- 1
  for (k in seq_along(hits)) {
    start <- hits[k]; len <- attr(hits, "match.length")[k]
    if (start > pos) runs <- c(runs, list(officer::ftext(substr(text, pos, start - 1), plain)))
    runs <- c(runs, list(officer::ftext(substr(text, start, start + len - 1), ital)))
    pos <- start + len
  }
  if (pos <= nchar(text)) runs <- c(runs, list(officer::ftext(substring(text, pos), plain)))
  runs
}

# Body paragraph: double-spaced, first line indented 0.5 in (36 pt; APA 7, Section 2.24).
apaw_body_par <- function(doc, text, size = APAW_SIZE, font = APAW_FONT) {
  officer::body_add_fpar(doc, do.call(officer::fpar, c(apaw_stat_runs(text, size, font),
    list(fp_p = officer::fp_par(text.align = "left", line_spacing = 2, first_line = 36)))))
}

# Reference paragraph: double-spaced with a 0.5 in hanging indent. officer counts in points, and
# a hanging indent needs the left padding set to the same amount.
apaw_reference_par <- function(doc, runs) {
  officer::body_add_fpar(doc, do.call(officer::fpar, c(runs,
    list(fp_p = officer::fp_par(text.align = "left", line_spacing = 2, hanging = 36, padding.left = 36)))))
}

# The page number, flush right in the header of every page (APA 7, Section 2.18).
apaw_page_number_header <- function() {
  officer::block_list(officer::fpar(officer::run_word_field(field = "PAGE"),
    fp_p = officer::fp_par(text.align = "right")))
}

# ── References ───────────────────────────────────────────────────────────────

# Reference titles are in sentence case; Crossref often stores them in title case. Every word is
# lower-cased except the first, the first after a colon, question mark or dash, acronyms, words
# with inner capitals or digits (McDonald, SEM, COVID-19), and the proper nouns listed here.
APAW_TITLE_PROPER <- c("Bayesian", "Gaussian", "Ising", "Markov", "Gibbs", "Monte", "Carlo", "Pearson", "Fisher", "Wald",
  "Wishart", "Likert", "Mplus", "Stan", "Hu", "Bentler", "Bentler's", "Cronbach's", "McDonald's", "Johnson-Neyman", "Neyman",
  "Satorra-Bentler", "Erdos", "Renyi", "Spanish", "English", "Walktrap", "Louvain", "R", "PTSD", "DSM", "COVID-19",
  "COGITO", "Beckers", "APA", "Publications", "Communications", "Board", "LMS", "QML", "CFA", "SEM", "VAR")
# Package names keep their own spelling, even at the start of a title.
APAW_TITLE_LOWER <- c("lavaan", "modsem", "semTools", "lavaan/semTools", "mlts", "psychonetrics", "qgraph", "bootnet",
  "networktools", "mgm", "EGAnet", "bnlearn", "glasso", "mlVAR")

apaw_sentence_case <- function(title) {
  title <- gsub("\\bM [Pp]lus\\b", "Mplus", title)
  words <- strsplit(title, " ", fixed = TRUE)[[1]]
  proper <- function(core) {
    core <- gsub("\u2019", "'", core)
    core %in% APAW_TITLE_PROPER || core %in% APAW_TITLE_LOWER ||
      grepl("[[:upper:]]", substring(core, 2)) || grepl("[0-9]", core) ||
      grepl("^[B-HJ-Z][^a-z]*$", core)   # a capital alone or with a symbol (R, R-hat); not the article "A"
  }
  one <- function(part, first) {
    core <- gsub("^[^[:alnum:]]+|[^[:alnum:]'\u2019]+$", "", part)
    if (nzchar(core) && core %in% APAW_TITLE_LOWER) return(part)
    if (first) return(paste0(toupper(substr(part, 1, 1)), substring(part, 2)))
    if (nzchar(core) && proper(core)) part else tolower(part)
  }
  cap_next <- TRUE
  out <- character(length(words))
  for (i in seq_along(words)) {
    w <- words[i]
    if (w %in% APAW_TITLE_PROPER || gsub("\u2019", "'", gsub("[[:punct:]]+$", "", w)) %in% APAW_TITLE_PROPER) out[i] <- w
    else {
      parts <- strsplit(w, "-", fixed = TRUE)[[1]]
      out[i] <- paste(vapply(seq_along(parts), function(j) one(parts[j], cap_next && j == 1), ""), collapse = "-")
    }
    cap_next <- grepl("[:?.!\u2014]$", w) || w %in% c("\u2014", "-", "\u2013")
  }
  paste(out, collapse = " ")
}

# "Family, G. M., Other, A., & Last, B." with up to 20 authors (APA 7, Section 9.8).
apaw_author_list <- function(authors) {
  one <- function(a) {
    given <- trimws(gsub("\\([^)]*\\)", "", a$given %||% ""))   # "Lijuan (Peggy)" -> "Lijuan"
    if (!nzchar(given)) return(a$family %||% "")
    initials <- paste0(substr(strsplit(gsub("-", " ", given), "\\s+")[[1]], 1, 1), ".", collapse = " ")
    paste0(a$family, ", ", initials)
  }
  n <- vapply(authors, one, "")
  if (length(n) == 1) return(n)
  if (length(n) > 20) n <- c(n[1:19], "\u2026", utils::tail(n, 1))
  paste0(paste(utils::head(n, -1), collapse = ", "), ", & ", utils::tail(n, 1))
}

.apaw_title <- function(r) apaw_sentence_case(sub("\\.$", "", gsub(" :", ":", gsub("\\s+", " ", gsub("<[^>]+>", "", r$title %||% "")))))

# One reference from its record (a Crossref record as dev/check_references.R stores it, or a
# software record from CITATION.cff) as plain text. `doi` keeps the capitalisation registered in
# the app (Crossref returns DOIs in lower case).
apaw_reference_text <- function(r, doi = r$doi) {
  if (is.null(r)) return("")
  head <- sprintf("%s (%s). ", apaw_author_list(r$authors), r$year)
  link <- paste0("https://doi.org/", doi)
  if (identical(r$type, "software"))   # APA 7, Section 10.10
    return(sprintf("%s%s (Version %s) [Computer software]. %s", head, r$title, r$version %||% "", link))
  title <- .apaw_title(r)
  pages <- if (nzchar(r$pages %||% "")) gsub("-", "\u2013", r$pages) else ""
  if (identical(r$type, "book-chapter"))
    return(sprintf("%s%s. In %s%s. %s. %s", head, title, r$journal %||% "", if (nzchar(pages)) paste0(" (pp. ", pages, ")") else "",
                   r$publisher %||% "", link))
  if (!nzchar(r$journal %||% "")) return(sprintf("%s%s. %s. %s", head, title, r$publisher %||% "", link))
  vol <- if (nzchar(r$volume %||% "")) paste0(", ", r$volume, if (nzchar(r$issue %||% "")) paste0("(", r$issue, ")") else "") else ""
  sprintf("%s%s. %s%s%s. %s", head, title, r$journal, vol, if (nzchar(pages)) paste0(", ", pages) else "", link)
}

# The same as Word runs: journal name and volume in italics (articles), the title in italics
# (books, software and other stand-alone works), the book title in italics (chapters).
apaw_reference_runs <- function(r, doi = r$doi, size = APAW_SIZE, font = APAW_FONT) {
  plain <- apaw_fp(size = size, font = font); ital <- apaw_fp(italic = TRUE, size = size, font = font)
  run <- function(x, f) officer::ftext(x, f)
  head <- sprintf("%s (%s). ", apaw_author_list(r$authors), r$year)
  link <- paste0("https://doi.org/", doi)
  if (identical(r$type, "software"))
    return(list(run(head, plain), run(r$title, ital), run(sprintf(" (Version %s) [Computer software]. %s", r$version %||% "", link), plain)))
  title <- .apaw_title(r)
  pages <- if (nzchar(r$pages %||% "")) gsub("-", "\u2013", r$pages) else ""
  if (identical(r$type, "book-chapter"))
    return(list(run(paste0(head, title, ". In "), plain), run(r$journal %||% "", ital),
                run(paste0(if (nzchar(pages)) paste0(" (pp. ", pages, ")") else "", ". ", r$publisher %||% "", ". ", link), plain)))
  if (!nzchar(r$journal %||% ""))
    return(list(run(head, plain), run(title, ital), run(paste0(". ", r$publisher %||% "", ". ", link), plain)))
  out <- list(run(paste0(head, title, ". "), plain), run(r$journal, ital))
  if (nzchar(r$volume %||% "")) out <- c(out, list(run(", ", plain), run(r$volume, ital),
    run(if (nzchar(r$issue %||% "")) paste0("(", r$issue, ")") else "", plain)))
  c(out, list(run(paste0(if (nzchar(pages)) paste0(", ", pages) else "", ". ", link), plain)))
}

# Runs for a reference that exists only as formatted text: the italic parts are found from the
# APA pattern of each kind of work.
apaw_text_reference_runs <- function(txt, size = APAW_SIZE, font = APAW_FONT) {
  plain <- apaw_fp(size = size, font = font); ital <- apaw_fp(italic = TRUE, size = size, font = font)
  pieces <- function(...) { x <- c(...); lapply(seq_along(x), function(i) officer::ftext(x[i], if (names(x)[i] == "i") ital else plain)) }
  head <- regmatches(txt, regexec("^(.*?\\([0-9]{4}[a-z]?\\)\\. )(.*)$", txt, perl = TRUE))[[1]]
  if (length(head) != 3) return(list(officer::ftext(txt, plain)))
  rest <- head[3]
  soft <- regmatches(rest, regexec("^(.*?)( \\(Version [^)]*\\) \\[Computer software\\]\\..*)$", rest, perl = TRUE))[[1]]
  if (length(soft) == 3) return(pieces(p = head[2], i = soft[2], p = soft[3]))
  chap <- regmatches(rest, regexec("^(.*?\\. In (?:.*?\\(Eds?\\.\\), )?)(.*?)( \\(pp\\..*)$", rest, perl = TRUE))[[1]]
  if (length(chap) == 4) return(pieces(p = head[2], p = chap[2], i = chap[3], p = chap[4]))
  art <- regmatches(rest, regexec("^(.*?[.?!] )([^.]+?)(, )([0-9]+)(.*)$", rest, perl = TRUE))[[1]]
  if (length(art) == 6) return(pieces(p = head[2], p = art[2], i = art[3], p = art[4], i = art[5], p = art[6]))
  online <- regmatches(rest, regexec("^(.*?[.?!] )([^.]+?)(\\. https://.*)$", rest, perl = TRUE))[[1]]
  if (length(online) == 4) return(pieces(p = head[2], p = online[2], i = online[3], p = online[4]))
  book <- regmatches(rest, regexec("^([^.]+?)( \\([0-9]+[a-z]{2} ed\\.\\))?(\\. .*)$", rest, perl = TRUE))[[1]]
  if (length(book) == 4) return(pieces(p = head[2], i = book[2], p = book[3], p = book[4]))
  list(officer::ftext(txt, plain))
}

# ── The saved file ───────────────────────────────────────────────────────────

# officer's template gives its Heading 1-3 styles outline numbering ("1", "1.1"). APA headings are
# not numbered, so the numbering is taken out of every heading style in the saved file; the styles
# stay, for Word's navigation pane.
apaw_unnumber_headings <- function(path) {
  dir <- tempfile("docx-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = dir)
  styles_path <- file.path(dir, "word", "styles.xml")
  if (!file.exists(styles_path)) return(invisible(path))
  xml <- paste(readLines(styles_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  styles <- gregexpr("<w:style [^>]*>.*?</w:style>", xml, perl = TRUE)
  blocks <- regmatches(xml, styles)[[1]]
  heading <- grepl("w:type=\"paragraph\"", blocks) & grepl("<w:outlineLvl |<w:name w:val=\"heading [1-9]\"", blocks)
  blocks[heading] <- gsub("<w:numPr>.*?</w:numPr>", "", blocks[heading], perl = TRUE)
  regmatches(xml, styles) <- list(blocks)
  writeLines(enc2utf8(xml), styles_path, useBytes = TRUE)
  files <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  files <- c(intersect("[Content_Types].xml", files), setdiff(files, "[Content_Types].xml"))
  unlink(path)
  zip::zip(path, files = files, root = dir, mode = "mirror")
  invisible(path)
}
