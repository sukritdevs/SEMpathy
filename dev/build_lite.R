# Build a browser-only ("lite") copy of SEMpathy that can be exported with {shinylive} and
# hosted as static files (e.g. GitHub Pages). Same approach as Cleome's lite build.
#
# Usage (from the repo root):
#   Rscript dev/build_lite.R <output_dir>          # default: ../sempathy-lite
#   Rscript dev/export_lite.R <site_dir>           # build + export + loading screen in one go
#
# The source in R/ is NOT modified; everything is copied into <output_dir> and patched there.
# Why each patch exists:
#   * golem package -> flat app: Shiny auto-sources an app's R/ folder alphabetically, which
#     breaks the collation order, so the files go in src/ and app.R sources them in
#     DESCRIPTION's Collate order, after attaching the packages in NAMESPACE's import order
#     (so masking is the same as in the package).
#   * Google Fonts: bslib cannot download fonts inside the browser, so they are linked from
#     the CDN instead (local = FALSE).
#   * Cores: parallel::detectCores() returns NA in the browser; use 1.
#   * requireNamespace(): for a package missing from the WebAssembly repo it returns a
#     non-logical value, so `!requireNamespace()` errors. Wrapped.
#   * app_sys(): files are next to app.R instead of inside an installed package.
#   * deps_hint.R names packages only reached through requireNamespace() or pkg::, so
#     shinylive bundles them.
#
# Not available in the browser (crossed out by dev/lite/lite.js):
#   * DSEM: mlts and rstan are not in the WebAssembly repo, and the run needs a separate R
#     process (callr), which a browser tab cannot start.
#   * The Word report: officer::read_docx() never returns in WebAssembly.

args <- commandArgs(trailingOnly = TRUE)
repo <- normalizePath(getwd(), winslash = "/")
if (!file.exists(file.path(repo, "DESCRIPTION")) || !grepl("Package: SEMpathy", paste(readLines(file.path(repo, "DESCRIPTION")), collapse = "\n")))
  stop("Run from the SEMpathy repo root.")
out <- if (length(args) >= 1) args[1] else file.path(dirname(repo), "sempathy-lite")
full_url <- Sys.getenv("SEMPATHY_FULL_URL", "https://github.com/sukritdevs/SEMpathy")

unlink(out, recursive = TRUE)
dir.create(file.path(out, "src"), recursive = TRUE)

collate <- read.dcf(file.path(repo, "DESCRIPTION"), fields = "Collate")[1, 1]
files <- gsub("'", "", trimws(strsplit(collate, "\n")[[1]]))
files <- setdiff(files[nzchar(files)], c("app_sys.R", "globals.R", "run_app.R"))   # app_config.R holds constants: kept
for (f in files) file.copy(file.path(repo, "R", f), file.path(out, "src", f))
file.copy(file.path(repo, "inst/app/www"), out, recursive = TRUE)
file.copy(file.path(repo, "inst/extdata"), out, recursive = TRUE)

# --- patches -----------------------------------------------------------------------------
patch_file <- function(name, fn) {
  p <- file.path(out, "src", name)
  txt <- paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  new <- fn(txt)
  if (identical(new, txt)) stop("lite patch changed nothing in ", name)
  writeLines(enc2utf8(new), p, useBytes = TRUE)
}
patch_file("app_ui.R", function(t) {
  t <- sub('golem::add_resource_path("www", app_sys("app/www"))', "invisible(NULL)", t, fixed = TRUE)
  t <- gsub('font_google\\("([^"]+)"', 'font_google("\\1", local = FALSE', t)
  sub('tags$link(rel = "stylesheet", href = "www/custom.css"),',
      paste0('tags$link(rel = "stylesheet", href = "www/custom.css"),\n',
             '    tags$link(rel = "stylesheet", href = "www/lite.css"),\n',
             '    tags$script(src = "www/lite.js"),'), t, fixed = TRUE)
})
# The Word report does not finish in the browser: officer::read_docx() never returns in
# WebAssembly (traced to its first XML read), even as the first line of app.R. Cleome's lite build
# runs the same officer 0.7.6 / xml2 1.6.0 binaries and its report works (checked 2026-12-24), so the
# cause is something only this bundle loads; XML, pdftools and qpdf are the suspects (only here).
# The report is crossed out in lite.js, and the results bundle is built without it.
patch_file("server_export.R", function(t) {
  t <- sub('if (requireNamespace("officer", quietly = TRUE) && requireNamespace("flextable", quietly = TRUE)) {\n      report_path',
           'if (FALSE) {\n      report_path', t, fixed = TRUE)
  sub('issues <- c(issues, "APA report unavailable because officer or flextable is not installed.")',
      'issues <- c(issues, "APA Word report: only in the full (desktop) version of SEMpathy.")', t, fixed = TRUE)
})
# The home page names what this copy can do: no DSEM, so no mlts.
patch_file("home_server.R", function(t) sub(
  "longitudinal models (RI-CLPM, DSEM), built on lavaan, modsem, psychonetrics and mlts,",
  "panel models (RI-CLPM, panel networks), built on lavaan, modsem and psychonetrics,", t, fixed = TRUE))
for (f in list.files(file.path(out, "src"), full.names = TRUE)) {
  y <- readLines(f, warn = FALSE, encoding = "UTF-8")
  writeLines(enc2utf8(gsub("parallel::detectCores\\(", ".dc(", y)), f, useBytes = TRUE)
}

lite_dir <- file.path(repo, "dev", "lite")
file.copy(file.path(lite_dir, "lite.css"), file.path(out, "www", "lite.css"), overwrite = TRUE)
js <- paste(readLines(file.path(lite_dir, "lite.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
writeLines(enc2utf8(gsub("__FULL_URL__", full_url, js, fixed = TRUE)), file.path(out, "www", "lite.js"), useBytes = TRUE)

# Packages attached in NAMESPACE's import order, so later ones mask earlier ones as in the
# package. semPlot is left out: its dependencies (OpenMx, XML) may be missing in the browser,
# and SEMpathy only calls it as semPlot:: behind requireNamespace(), with a fallback.
imports <- sub("^import\\((.*)\\)$", "\\1", grep("^import\\(", readLines(file.path(repo, "NAMESPACE")), value = TRUE))
imports <- setdiff(imports, "semPlot")
app <- c(
  "options(DT.fillContainer = FALSE)",
  "options(mc.cores = 1L)   # psych (parallel analysis, polychoric correlations) forks otherwise, which a browser cannot",
  "assign('requireNamespace', function(package, ..., quietly = FALSE) isTRUE(suppressWarnings(base::requireNamespace(package, ..., quietly = quietly))), envir = globalenv())",
  "assign('.dc', function(...) 1L, envir = globalenv())",
  sprintf("suppressPackageStartupMessages(library(%s))", imports),
  "assign('app_sys', function(...) { a <- c(...); a <- sub('^app/', '', a); do.call(file.path, as.list(a)) }, envir = globalenv())",
  "addResourcePath('www', 'www')",
  sprintf("source('src/%s', local = FALSE, encoding = 'UTF-8')", files),
  # SEMPATHY_LITE_TRACE=1: log calls of the named functions to the browser console (debugging).
  if (nzchar(Sys.getenv("SEMPATHY_LITE_TRACE"))) c(
    "for (fn in c('generate_apa_report', 'methods_sections', 'results_sections', '.pkg_version', 'draw_sem_diagram')) trace(fn, tracer = substitute(message(sprintf('[trace] %s %s', format(Sys.time(), '%H:%M:%OS2'), F)), list(F = fn)), exit = substitute(message(sprintf('[trace] done %s %s', format(Sys.time(), '%H:%M:%OS2'), F)), list(F = fn)), print = FALSE, where = globalenv())",
    "for (fn in c('read_docx', 'body_add_fpar', 'body_add_img')) try(trace(fn, tracer = substitute(message(sprintf('[trace] %s %s', format(Sys.time(), '%H:%M:%OS2'), F)), list(F = fn)), exit = substitute(message(sprintf('[trace] done %s %s', format(Sys.time(), '%H:%M:%OS2'), F)), list(F = fn)), print = FALSE, where = asNamespace('officer')))",
    "for (fn in c('autofit', 'body_add_flextable', 'flextable')) try(trace(fn, tracer = substitute(message(sprintf('[trace] %s %s', format(Sys.time(), '%H:%M:%OS2'), F)), list(F = fn)), print = FALSE, where = asNamespace('flextable')))"),
  "shinyApp(ui = app_ui, server = app_server)"
)
writeLines(app, file.path(out, "app.R"))

writeLines(c(
  "# Hints so shinylive bundles packages that are only reached via requireNamespace() or pkg::.",
  "if (FALSE) { library(semPlot); library(psychonetrics); library(qgraph); library(jsonlite); library(xml2) }"
), file.path(out, "deps_hint.R"))

cat("Built", length(files), "files into", out, "\n")
