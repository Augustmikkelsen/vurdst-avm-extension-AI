# ------------------------------------------------------------------------------
# Installs the CRAN packages used by run.R and the paper notebooks.
#
#   Rscript install_packages.R
#
# Packages are not pinned (no renv.lock yet); this installs current CRAN
# versions of whatever is missing. paper1-gam/make_figures.R additionally needs
# the internal plotDK package, which is not on CRAN and is not needed by run.R.
# ------------------------------------------------------------------------------

packages <- c(
  # Infrastructure
  "here", "knitr", "rmarkdown", "jsonlite", "curl", "digest",
  # Data handling
  "dplyr", "tidyr", "tibble", "purrr", "stringr", "forcats", "lubridate", "rlang", "data.table",
  # Modelling
  "mgcv", "gratia", "nabor", "FNN", "xgboost", "ranger", "gbm", "caret", "Hmisc",
  # Parallel computing
  "future", "future.apply", "furrr",
  # Plotting and tables
  "ggplot2", "ggpubr", "ggrastr", "ggridges", "gridExtra", "patchwork", "cowplot",
  "pheatmap", "viridis", "viridisLite", "scico", "scales", "kableExtra"
)

missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) == 0) {
  message("All packages are installed.")
} else {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = getOption("repos", "https://cloud.r-project.org"))
}

still_missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(still_missing) > 0) stop("Could not install: ", paste(still_missing, collapse = ", "))
message("Done.")
