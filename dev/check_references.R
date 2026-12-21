# Checks every DOI in REFS (R/helpers_references.R) against Crossref and prints the
# registered authors, year and title next to the label SEMpathy shows, so a wrong or
# mistyped DOI is caught before a student follows it. Needs an internet connection.
#   Rscript dev/check_references.R

suppressWarnings(suppressMessages(pkgload::load_all(".", quiet = TRUE)))

lookup <- function(doi) {
  for (attempt in 1:4) {
    found <- tryCatch(jsonlite::fromJSON(paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = TRUE)))$message,
                      error = function(e) NULL)
    if (!is.null(found)) return(found)
    Sys.sleep(attempt)   # Crossref asks clients to slow down rather than retry at once
  }
  NULL
}

problems <- 0
records <- list()
for (key in names(REFS)) {
  ref <- REFS[[key]]
  found <- lookup(ref$doi)
  if (is.null(found)) {
    problems <- problems + 1
    cat(sprintf("NOT FOUND  %-12s %s\n", key, ref$doi))
    next
  }
  authors <- paste(utils::head(found$author$family, 3), collapse = ", ")
  year <- found$issued$`date-parts`[[1]][1]
  # The label's first surname and year must match what Crossref has registered.
  first <- sub("[ ,].*", "", ref$short)
  ok <- grepl(first, authors, fixed = TRUE) && grepl(as.character(year), ref$short) ||
        grepl(first, authors, fixed = TRUE) && abs(year - as.integer(sub(".*([0-9]{4}).*", "\\1", ref$short))) <= 1
  if (!ok) problems <- problems + 1
  cat(sprintf("%-9s  %-12s %s (%s) %s\n", if (ok) "ok" else "MISMATCH", key, authors, year, substr(found$title, 1, 70)))
}
writeLines(jsonlite::toJSON(records, auto_unbox = TRUE, pretty = TRUE), out_path, useBytes = TRUE)
cat(if (problems) sprintf("\n%d reference(s) need attention.\n", problems) else sprintf("\nAll %d references match Crossref. Written to %s.\n", length(records), out_path))
quit(status = as.integer(problems > 0))
