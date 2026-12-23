# ------------------------------------------------------------------------------
# Freeze the current Paper 2 results before a rerun
# ------------------------------------------------------------------------------
#
#   Rscript paper2-land/freeze_run.R [label]
#
# Run from the repository root. Makes output/paper2/frozen/<date>_<commit>[_label]/
# with a copy of every table and figure in output/paper2/saved_files_v2 and hard
# links to the cache files, so the large cache costs no extra disk space. The
# cache always writes a new file and renames it over the old one, so a later
# run never changes a frozen cache file. Tables and figures are overwritten in
# place, so they are copied. Where hard links are not possible (another disk)
# the cache files are copied too.
#
# manifest.json records the git commit and whether the working tree was clean,
# the SHA-256 of data/model_dataset.rds and of the Paper 1 property models, the
# R and package versions, and the size and modification time of every file.
# Tables (csv) also get a SHA-256, so a later run can be compared with them.

args <- commandArgs(trailingOnly = TRUE)
label <- if (length(args) > 0) paste0("_", gsub("[^A-Za-z0-9-]+", "-", args[1])) else ""

root <- normalizePath(".")
source_dir <- file.path(root, "output", "paper2", "saved_files_v2")
if (!dir.exists(source_dir)) stop("No results to freeze in ", source_dir, ". Run from the repository root.")

git <- function(...) tryCatch(system2("git", c("-C", shQuote(root), ...), stdout = TRUE, stderr = FALSE), error = function(e) NA_character_)
commit <- git("rev-parse", "HEAD")
dirty <- length(git("status", "--porcelain", "--untracked-files=no")) > 0
sha256 <- function(path) if (file.exists(path)) digest::digest(file = path, algo = "sha256") else NA_character_

target <- file.path(root, "output", "paper2", "frozen",
                    paste0(format(Sys.time(), "%Y%m%d-%H%M"), "_", substr(commit, 1, 7), label))
if (dir.exists(target)) stop(target, " exists already.")

files <- list.files(source_dir, recursive = TRUE, all.files = FALSE)
files <- files[!grepl("\\.tmp$", files)]
for (d in unique(dirname(files))) dir.create(file.path(target, d), recursive = TRUE, showWarnings = FALSE)
linked <- vapply(files, function(f) {
  from <- file.path(source_dir, f); to <- file.path(target, f)
  in_cache <- startsWith(f, "cache/") && grepl("\\.rds$", f)
  (in_cache && isTRUE(suppressWarnings(file.link(from, to)))) || file.copy(from, to, copy.date = TRUE)
}, logical(1))
if (!all(linked)) stop("Could not freeze: ", paste(files[!linked], collapse = ", "))

info <- file.info(file.path(source_dir, files))
packages <- c("mgcv", "dplyr", "tidyr", "purrr", "nabor", "knitr", "rmarkdown")
manifest <- list(
  frozen_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
  source = source_dir,
  git_commit = commit,
  git_tree_clean = !dirty,
  data_sha256 = sha256(file.path(root, "data", "model_dataset.rds")),
  property_models_sha256 = sha256(file.path(root, "output", "paper1", "saved_files", "models_gam2.rds")),
  r_version = R.version.string,
  packages = as.list(vapply(packages, function(p) tryCatch(as.character(packageVersion(p)), error = function(e) NA_character_), "")),
  files = lapply(seq_along(files), function(i) list(
    path = files[i], bytes = info$size[i], modified = format(info$mtime[i], "%Y-%m-%dT%H:%M:%S"),
    sha256 = if (grepl("\\.csv$", files[i])) sha256(file.path(source_dir, files[i])) else NULL))
)
jsonlite::write_json(manifest, file.path(target, "manifest.json"), auto_unbox = TRUE, pretty = TRUE, null = "null")
message("Froze ", length(files), " files (", round(sum(info$size) / 1e9, 1), " GB; cache files as hard links where possible) in ", target)
if (dirty) message("Note: the working tree had uncommitted changes; the commit alone does not describe the code that ran.")
