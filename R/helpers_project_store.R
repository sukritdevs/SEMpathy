# Persistent named projects and portable .sempathy files.
PROJECT_FILE_FORMAT <- "sempathy-project"

project_store_dir <- function() {
  dir <- tools::R_user_dir("SEMpathy", which = "data")
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

slugify_project_name <- function(name) {
  slug <- tolower(trimws(name %||% ""))
  slug <- gsub("[^a-z0-9]+", "-", slug)
  slug <- gsub("^-+|-+$", "", slug)
  if (nzchar(slug)) slug else "project"
}

read_project_manifest <- function(dir = project_store_dir()) {
  empty <- data.frame(Name = character(), Slug = character(), SavedAt = as.POSIXct(character()),
                      SizeBytes = numeric(), stringsAsFactors = FALSE)
  path <- file.path(dir, "manifest.rds")
  if (!file.exists(path)) return(empty)
  tryCatch({
    manifest <- readRDS(path)
    needed <- c("Name", "Slug", "SavedAt", "SizeBytes")
    if (is.data.frame(manifest) && all(needed %in% names(manifest))) manifest else empty
  }, error = function(e) empty)
}

# TRUE when saving as `name` would overwrite a project other than the open one.
project_name_taken <- function(name, current = NULL, dir = project_store_dir()) {
  name %in% read_project_manifest(dir)$Name && !identical(name, current)
}

list_saved_projects <- function(dir = project_store_dir()) read_project_manifest(dir)

save_project_snapshot <- function(snapshot, name, dir = project_store_dir()) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  manifest <- read_project_manifest(dir)
  existing <- manifest[manifest$Name == name, , drop = FALSE]
  base <- slugify_project_name(name)
  slug <- if (nrow(existing)) existing$Slug[1] else base
  if (!nrow(existing) && slug %in% manifest$Slug) {
    i <- 2L
    while (paste0(base, "-", i) %in% manifest$Slug) i <- i + 1L
    slug <- paste0(base, "-", i)
  }
  path <- file.path(dir, paste0(slug, ".rds"))
  saveRDS(snapshot, path)
  row <- data.frame(Name = name, Slug = slug, SavedAt = Sys.time(), SizeBytes = file.info(path)$size,
                    stringsAsFactors = FALSE)
  manifest <- manifest[manifest$Slug != slug, , drop = FALSE]
  manifest <- rbind(manifest, row)
  manifest <- manifest[order(manifest$SavedAt, decreasing = TRUE), , drop = FALSE]
  saveRDS(manifest, file.path(dir, "manifest.rds"))
  invisible(list(slug = slug, path = path))
}

load_project_snapshot <- function(slug, dir = project_store_dir()) {
  path <- file.path(dir, paste0(slug, ".rds"))
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

delete_project <- function(slug, dir = project_store_dir()) {
  path <- file.path(dir, paste0(slug, ".rds"))
  if (file.exists(path)) unlink(path)
  manifest <- read_project_manifest(dir)
  manifest <- manifest[manifest$Slug != slug, , drop = FALSE]
  saveRDS(manifest, file.path(dir, "manifest.rds"))
  invisible(TRUE)
}

project_file_wrap <- function(snapshot, name = NULL) {
  list(format = PROJECT_FILE_FORMAT, version = 1L, name = name %||% snapshot$project_name %||% NULL,
       saved_at = Sys.time(), snapshot = snapshot)
}

project_file_read <- function(path) {
  obj <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.list(obj)) return(list(error = "This file could not be read as a SEMpathy project."))
  if (identical(obj$format, PROJECT_FILE_FORMAT) && is.list(obj$snapshot)) {
    return(list(snapshot = obj$snapshot, name = obj$name %||% obj$snapshot$project_name))
  }
  if (any(c("df", "latent_vars", "sem_fit", "cfa_fit") %in% names(obj))) {
    return(list(snapshot = obj, name = obj$project_name %||% NULL))
  }
  list(error = "This file is not a SEMpathy project or session file.")
}
