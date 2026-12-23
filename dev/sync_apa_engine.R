# Copies R/apa_engine.R from this repository to the sibling app (SEMpathy <-> Cleome) and records
# its checksum in tests/testthat/apa_engine.md5 in both, so that each repository's tests notice
# an edit that was not synced.
#   Rscript dev/sync_apa_engine.R "../Network Automation/v4"     (from SEMpathy)
#   Rscript dev/sync_apa_engine.R ../../SEMpathy                 (from Cleome)
apaw_md5 <- function(f) {   # line endings ignored: one working copy may have CRLF
  tf <- tempfile(); con <- file(tf, "wb"); on.exit(close(con))
  writeLines(readLines(f, warn = FALSE, encoding = "UTF-8"), con, sep = "\n", useBytes = TRUE)
  close(con); on.exit()
  unname(tools::md5sum(tf))
}
args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("Give the path to the other repository.")
other <- normalizePath(args[1], mustWork = TRUE)
here_file <- file.path("R", "apa_engine.R")
other_file <- file.path(other, "R", "apa_engine.R")
if (!file.exists(here_file)) stop("Run this from the root of the repository whose copy is the new one.")
if (file.exists(other_file)) {
  v <- function(f) as.integer(sub(".*apa_engine version: ([0-9]+).*", "\\1", grep("apa_engine version:", readLines(f, 5), value = TRUE)))
  if (v(other_file) > v(here_file)) stop("The other copy has a higher version number; sync from there instead.")
}
file.copy(here_file, other_file, overwrite = TRUE)
md5 <- apaw_md5(here_file)
for (repo in c(".", other)) writeLines(md5, file.path(repo, "tests", "testthat", "apa_engine.md5"))
cat("Synced apa_engine.R (", md5, ") to ", other, "\n", sep = "")
