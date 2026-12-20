required_packages <- c(
  "golem", "pkgload", "shiny", "bslib", "DT", "lavaan", "semPlot", "modsem",
  "readr", "readxl", "nortest", "psych", "semTools", "ggplot2", "dplyr",
  "officer", "flextable", "zip", "jsonlite"
)

current_cran_repo <- getOption("repos")["CRAN"]
if (is.null(getOption("repos")) || is.na(current_cran_repo) || current_cran_repo == "@CRAN@") {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

installed <- rownames(installed.packages())
missing <- setdiff(required_packages, installed)

if (length(missing)) {
  message("Installing missing SEMpathy packages: ", paste(missing, collapse = ", "))
  install.packages(missing, dependencies = TRUE)
} else {
  message("All SEMpathy packages are already installed.")
}

failed <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(failed)) {
  stop("These packages are still unavailable: ", paste(failed, collapse = ", "), call. = FALSE)
}
message("Dependency setup is complete.")

# Optional: the Change over time page. psychonetrics draws panel networks; mlts runs dynamic
# SEM with the Stan sampler. SEMpathy works without them and says how to add them.
optional <- c("psychonetrics", "mlts", "callr")
missing_optional <- optional[!vapply(optional, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_optional)) {
  message("Installing optional packages for Change over time: ", paste(missing_optional, collapse = ", "))
  tryCatch(install.packages(missing_optional), error = function(e) message("Optional packages could not be installed: ", conditionMessage(e)))
}
