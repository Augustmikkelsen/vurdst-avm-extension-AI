# ------------------------------------------------------------------------------
# Exports the analysis data and Paper 1's folds for the Python scripts.
#
#   LC_ALL=C.UTF-8 Rscript paper3-accuracy/ml/export_data.R
#
# Writes to output/paper3/ml/ (gitignored). The rows of property_sales.csv are in
# the order of `dataset_property_sales`, which is the `row` of all predictions.
# ------------------------------------------------------------------------------

suppressMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(tibble)
})
source(here::here("R", "paths.R"))

dir_ml <- file.path(paper_output_dir("paper3"), "ml")
dir.create(dir_ml, showWarnings = FALSE, recursive = TRUE)

dataset <- load_model_dataset()
data.table::fwrite(dataset, file.path(dir_ml, "raw.csv"))

N <- 4
source(here::here("R", "preprocess.R"))
source(here::here("R", "cv.R"))

saveRDS(dataset_property_sales_cv, file.path(dir_ml, "property_sales.rds"))
data.table::fwrite(dataset_property_sales_cv, file.path(dir_ml, "property_sales.csv"))
data.table::fwrite(dataset_lot_sales_cv, file.path(dir_ml, "lot_sales.csv"))

# ------------------------------------------------------------------------------
# Folds
# ------------------------------------------------------------------------------

# fold_paper1 is Paper 1's random assignment. For fold_block5km, the 5 km squares are assigned whole.
set.seed(123)
square <- with(dataset_property_sales_cv,
               paste(coordinate_east %/% 5000, coordinate_north %/% 5000))
squares <- unique(square)
fold_of_square <- setNames(sample(rep_len(1:N, length(squares))), squares)
# Two halves of the houses for the test of stability. Houses with a sale in fold 4 are kept for the test (3).
houses <- unique(dataset_property_sales_cv$id)
half <- sample(rep_len(1:2, length(houses)))
half[houses %in% dataset_property_sales_cv$id[dataset_property_sales_cv$validation_set == 4]] <- 3
data.table::fwrite(data.frame(row = seq_along(square),
                              fold_paper1 = dataset_property_sales_cv$validation_set,
                              fold_block5km = fold_of_square[square],
                              fold_stability = half[match(dataset_property_sales_cv$id, houses)]),
                   file.path(dir_ml, "folds.csv"))

# The lot folds of Paper 2, Section 11 (same functions, order of types and seed)
source(here::here("R", "matched_experiment.R"))
municipality_type_levels <- c("Capital", "Large city", "Commuter", "Provincial", "Rural")
lots <- with(dataset_lot_sales_cv, data.frame(
  east = coordinate_east / 1000, north = coordinate_north / 1000,
  municipality = as.character(municipality),
  m = factor(as.character(municipality_type), levels = municipality_type_levels)))
lots$development <- find_developments(lots)
lot_folds <- lapply(c(random = "random", development = "development", municipality = "municipality"),
                    function(design) group_folds(lots, design_groups(lots, design), 5, 2026))
data.table::fwrite(data.frame(row = seq_len(nrow(lots)), lot_folds), file.path(dir_ml, "lot_folds.csv"))
