# ------------------------------------------------------------------------------
# Shared paths and data loaders
#
# Source this file from any notebook or script in the repository:
#
#   source(here::here("R", "paths.R"))
#
# here::here() finds the repository root from the .Rproj file, so notebooks and
# scripts work from whichever folder they are run.
# ------------------------------------------------------------------------------

dir_root <- here::here()
dir_data <- here::here("data")

# Output folder for one paper (created if missing). Everything below output/ is
# gitignored: saved_files/, checkpoints/, caches and figures.
paper_output_dir <- function(paper) {
  d <- here::here("output", paper)
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
  d
}

# ------------------------------------------------------------------------------
# Zenodo
# ------------------------------------------------------------------------------

zenodo_record <- "21359555"

# Download files from a Zenodo record into `dest` unless they already exist.
download_zenodo_files <- function(files, dest = dir_data, record_id = zenodo_record) {
  if (!dir.exists(dest)) dir.create(dest, recursive = TRUE)
  missing <- files[!file.exists(file.path(dest, files))]
  if (length(missing) == 0) return(invisible(file.path(dest, files)))

  record <- jsonlite::fromJSON(paste0("https://zenodo.org/api/records/", record_id))
  options(timeout = max(3600, getOption("timeout")))

  for (file in missing) {
    i <- match(file, record$files$key)
    if (is.na(i)) stop("File not found in Zenodo record ", record_id, ": ", file)
    message("Downloading ", file, " from Zenodo...")
    curl::curl_download(record$files$links$self[i],
                        destfile = file.path(dest, file),
                        quiet = FALSE)
  }
  invisible(file.path(dest, files))
}

# ------------------------------------------------------------------------------
# Data loaders
# ------------------------------------------------------------------------------

# The final analysis dataset.
#   variant = "original": model_dataset.rds, used by Papers 1-3.
#   variant = "ny":       model_dataset_ny.rds, the experimental rebuild from
#                         data-raw/experimental/.
# The file is not in the repository. Build it with data-raw/02_build_dataset.Rmd
# or copy it into data/ (see data/README.md).
load_model_dataset <- function(variant = c("original", "ny")) {
  variant <- match.arg(variant)
  file <- if (variant == "original") "model_dataset.rds" else "model_dataset_ny.rds"
  path <- file.path(dir_data, file)
  if (!file.exists(path)) {
    stop(path, " not found. Build it with data-raw/02_build_dataset.Rmd ",
         "(or the experimental version) or copy it into data/. See data/README.md.")
  }
  readRDS(path)
}

# Coordinate grid of Denmark with land/ocean indicator, used in spatial plots.
load_coordinate_grid <- function() {
  read.csv2(file.path(dir_data, "coordinates_ocean_land.csv"))
}
