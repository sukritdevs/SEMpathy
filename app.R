# Root entry point used by shinyapps.io, Docker and the one-click launcher.
pkgload::load_all(".", quiet = TRUE)
run_app()
