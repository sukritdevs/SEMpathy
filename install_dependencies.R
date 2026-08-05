required_packages <- c(
  "shiny", "DT", "lavaan", "semPlot", "modsem",
  "readr", "readxl", "nortest", "psych", "semTools", "ggplot2",
  "zip", # fallback for ZIP export when the system 'zip' binary is unavailable
  "officer", "flextable" # APA report export (Export tab)
)

installed <- rownames(installed.packages())
missing <- setdiff(required_packages, installed)

if (length(missing) > 0) {
  install.packages(missing)
} else {
  message("All required packages are already installed.")
}
