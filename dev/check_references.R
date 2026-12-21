# Builds inst/extdata/references.json from Crossref, so that every reference SEMpathy shows
# is the publisher's registered record, not something typed from memory. Also reports any
# in-text label (REFS[[key]]$short) whose first author or year disagrees with that record.
#   Rscript dev/check_references.R          needs an internet connection; about a minute
# tests/testthat/test-references.R then checks the same agreement offline.

suppressWarnings(suppressMessages(pkgload::load_all(".", quiet = TRUE)))
out_path <- "inst/extdata/references.json"
existing <- if (file.exists(out_path)) jsonlite::fromJSON(out_path, simplifyVector = FALSE) else list()

fetch <- function(doi) {
  for (attempt in 1:5) {
    found <- tryCatch(jsonlite::fromJSON(paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = TRUE)),
                                         simplifyVector = FALSE)$message, error = function(e) NULL)
    if (!is.null(found)) return(found)
    Sys.sleep(attempt)     # Crossref asks clients to back off
  }
  NULL
}
record <- function(m) {
  # [[ ]] not $: $ matches partially, and m$issue would return the "issued" date.
  year <- (m[["published-print"]] %||% m[["issued"]])[["date-parts"]][[1]][[1]]
  decode <- function(x) xml2::xml_text(xml2::read_html(paste0("<p>", x %||% "", "</p>")))
  list(doi = tolower(m$DOI), year = year,
       authors = lapply(m$author %||% list(), function(a) list(family = a$family %||% a$name %||% "", given = a$given %||% "")),
       title = decode(m[["title"]][[1]]), journal = decode((m[["container-title"]] %||% list(""))[[1]]),
       volume = m[["volume"]] %||% "", issue = m[["issue"]] %||% "", pages = m[["page"]] %||% m[["article-number"]] %||% "")
}

problems <- 0
records <- list()
for (key in names(REFS)) {
  doi <- tolower(REFS[[key]]$doi)
  cached <- existing[[key]]
  m <- if (!is.null(cached) && identical(cached$doi, doi)) NULL else fetch(doi)
  if (is.null(m) && is.null(cached)) { problems <- problems + 1; cat(sprintf("NOT FOUND  %-16s %s\n", key, doi)); next }
  records[[key]] <- if (is.null(m)) cached else record(m)
  issue <- reference_label_problem(key, records[[key]])
  if (!is.null(issue)) problems <- problems + 1
  cat(sprintf("%-9s  %-16s %s\n", if (is.null(issue)) "ok" else "MISMATCH", key, issue %||% apa_reference_text(records[[key]])))
}
writeLines(jsonlite::toJSON(records, auto_unbox = TRUE, pretty = TRUE), out_path, useBytes = TRUE)
cat(if (problems) sprintf("\n%d reference(s) need attention.\n", problems) else sprintf("\nAll %d references match Crossref. Written to %s.\n", length(records), out_path))
quit(status = as.integer(problems > 0))
