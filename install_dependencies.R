required_packages <- c(
  "golem", "pkgload", "shiny", "bslib", "DT", "lavaan", "semPlot", "modsem",
  "readr", "readxl", "nortest", "psych", "semTools", "ggplot2", "dplyr",
  "officer", "flextable", "zip"
)

if (is.null(getOption("repos")) || identical(getOption("repos")["CRAN"], "@CRAN@")) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

installed <- rownames(installed.packages())
missing <- setdiff(required_packages, installed)

if (length(missing) > 0) {
  install.packages(missing)
} else {
  message("All required packages are already installed.")
}
