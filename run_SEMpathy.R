.libPaths(c("C:/Users/sukri/R/win-library/4.6", .libPaths()))

# Resolve the directory this script lives in
args    <- commandArgs(trailingOnly = FALSE)
script  <- sub("--file=", "", args[grep("--file=", args)])
app_dir <- dirname(normalizePath(script))

shiny::runApp(appDir = app_dir, port = 7331, launch.browser = TRUE)
