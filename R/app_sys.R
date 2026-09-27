# Resolve static files packaged under inst/app.
app_sys <- function(...) {
  system.file(..., package = "SEMpathy")
}
