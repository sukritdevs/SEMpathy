# Build-time guard: fail the Docker build if any package in DESCRIPTION's
# Imports failed to install, instead of shipping an app that crashes on launch.
imports <- read.dcf("DESCRIPTION", fields = "Imports")[1, 1]
pkgs <- trimws(sub("\\s*\\(.*\\)", "", strsplit(imports, ",")[[1]]))
pkgs <- pkgs[nzchar(pkgs)]
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
message("All ", length(pkgs), " Imports installed.")
