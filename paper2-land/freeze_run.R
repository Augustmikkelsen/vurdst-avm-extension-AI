# ------------------------------------------------------------------------------
# Freeze the current Paper 2 results before a rerun
# ------------------------------------------------------------------------------
#
#   Rscript paper2-land/freeze_run.R [label]
#
# Run from the repository root. Makes output/paper2/frozen/<date>_<commit>[_label]/
# with a copy of every table and figure in output/paper2/saved_files_v2 (or the
# folder named by PAPER2_OUTPUT) and hard
# links to the cache files, so the large cache costs no extra disk space. The
# cache always writes a new file and renames it over the old one, so a later
# run never changes a frozen cache file. Tables and figures are overwritten in
# place, so they are copied. Where hard links are not possible (another disk)
# the cache files are copied too.
#
# manifest.json records the git commit and whether the working tree was clean,
# the SHA-256 of data/model_dataset.rds and of the Paper 1 property models, the
# R and package versions, and the size and modification time of every file.
# Every file outside the cache (tables and figures) also gets a SHA-256, so a
# later run can be compared with them. Cache files are identified by size and
# modification time only, because hashing many gigabytes takes long.

#
#   Rscript paper2-land/freeze_run.R --verify output/paper2/frozen/<name>
#
# checks a frozen folder against its manifest: every file is there with the
# same size and modification time, and every table has the same SHA-256. It
# stops with a list of the files that differ.
#
# Frozen files are made read-only. A hard-linked cache file shares its
# permissions with the live cache file, so the live one becomes read-only too.
# That does no harm, because cached() never writes into an existing file: it
# writes a new file and renames it over the old name, which replaces the name
# in the live cache only. Anything that tried to write into a frozen file in
# place would fail instead of changing it.

args <- commandArgs(trailingOnly = TRUE)
sha256 <- function(path) if (file.exists(path)) digest::digest(file = path, algo = "sha256") else NA_character_

if (length(args) >= 1 && args[1] == "--verify") {
  if (length(args) < 2) stop("Usage: Rscript paper2-land/freeze_run.R --verify <frozen folder>")
  frozen <- args[2]
  manifest <- jsonlite::read_json(file.path(frozen, "manifest.json"))
  problems <- unlist(lapply(manifest$files, function(f) {
    path <- file.path(frozen, f$path)
    if (!file.exists(path)) return(paste(f$path, "is missing"))
    info <- file.info(path)
    out <- character()
    if (info$size != f$bytes) out <- c(out, paste(f$path, "has changed size"))
    if (format(info$mtime, "%Y-%m-%dT%H:%M:%S") != f$modified) out <- c(out, paste(f$path, "has a new modification time"))
    if (!is.null(f$sha256) && sha256(path) != f$sha256) out <- c(out, paste(f$path, "has changed content"))
    out
  }))
  if (length(problems) > 0) stop(length(problems), " problems in ", frozen, ":\n", paste(problems, collapse = "\n"))
  message("All ", length(manifest$files), " files in ", frozen, " match the manifest (frozen at ", manifest$frozen_at, ", commit ", substr(manifest$git_commit, 1, 7), ").")
  quit(save = "no")
}

label <- if (length(args) > 0) paste0("_", gsub("[^A-Za-z0-9-]+", "-", args[1])) else ""

root <- normalizePath(".")
source_dir <- file.path(root, "output", "paper2", Sys.getenv("PAPER2_OUTPUT", "saved_files_v2"))
if (!dir.exists(source_dir)) stop("No results to freeze in ", source_dir, ". Run from the repository root.")

git <- function(...) tryCatch(system2("git", c("-C", shQuote(root), ...), stdout = TRUE, stderr = FALSE), error = function(e) NA_character_)
commit <- git("rev-parse", "HEAD")
dirty <- length(git("status", "--porcelain", "--untracked-files=no")) > 0
# Untracked R and R Markdown files could also have been sourced
untracked_code <- grep("[.](R|Rmd)$", sub("^\\?\\? ", "", grep("^\\?\\?", git("status", "--porcelain"), value = TRUE)), value = TRUE)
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
packages <- c("mgcv", "nlme", "Matrix", "dplyr", "tidyr", "purrr", "rlang", "nabor", "knitr", "rmarkdown", "ranger", "gbm", "lubridate", "digest", "jsonlite")
manifest <- list(
  frozen_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
  source = source_dir,
  git_commit = commit,
  git_tree_clean = !dirty,
  data_sha256 = sha256(file.path(root, "data", "model_dataset.rds")),
  property_models_sha256 = sha256(file.path(root, "output", "paper1", "saved_files", "models_gam2.rds")),
  untracked_code = as.list(untracked_code),
  r_version = R.version.string,
  platform = R.version$platform,
  blas = extSoftVersion()[["BLAS"]],
  lapack = La_library(),
  rng_kind = as.list(RNGkind()),
  locale = Sys.getlocale("LC_COLLATE"),
  threads = as.list(Sys.getenv(c("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS", "PAPER2_MATCHED_WORKERS", "AVM_WORKERS"))),
  other_inputs_sha256 = list(standard_house_on_lots = sha256(file.path(root, "data", "standard_house_on_lots.csv.gz"))),
  packages = as.list(vapply(packages, function(p) tryCatch(as.character(packageVersion(p)), error = function(e) NA_character_), "")),
  files = lapply(seq_along(files), function(i) list(
    path = files[i], bytes = info$size[i], modified = format(info$mtime[i], "%Y-%m-%dT%H:%M:%S"),
    sha256 = if (!startsWith(files[i], "cache/")) sha256(file.path(source_dir, files[i])) else NULL))
)
jsonlite::write_json(manifest, file.path(target, "manifest.json"), auto_unbox = TRUE, pretty = TRUE, null = "null")
Sys.chmod(c(file.path(target, files), file.path(target, "manifest.json")), mode = "0444", use_umask = FALSE)
message("Froze ", length(files), " files (", round(sum(info$size) / 1e9, 1), " GB; cache files as hard links where possible) in ", target)
if (dirty) message("Note: the working tree had uncommitted changes; the commit alone does not describe the code that ran.")
if (length(untracked_code) > 0) message("Note: untracked code files: ", paste(untracked_code, collapse = ", "))
