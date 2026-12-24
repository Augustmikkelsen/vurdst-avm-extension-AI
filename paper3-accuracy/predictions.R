# ------------------------------------------------------------------------------
# Out-of-fold predictions of Paper I's municipality-type GAM, used by noise.Rmd
#
#   Rscript paper3-accuracy/predictions.R [fold ...]
#
# Same formula, folds and basis dimensions as Paper I, but fitted with discretised
# covariates, like the fast property model in R/matched_experiment.R: about 20
# minutes and 3 GB per fold instead of hours and more than 16 GB. Two settings
# matter. Coordinates are rounded to 500 m and the grid is large (discrete = 1e6),
# because the default puts coordinates on a 100 x 100 grid of the whole country.
# Predictions use discrete = FALSE for the same reason.
#
# Writes output/paper3/saved_files/gam_link_fold<i>.rds: the log prediction of
# fold model i for every property sale, in the row order of dataset_property_sales_cv.
# Also writes property_sales.csv, the same sales for learning_curve.py.
# ------------------------------------------------------------------------------

suppressMessages({library(dplyr); library(tidyr); library(tibble); library(lubridate); library(mgcv)})

source(here::here("R", "paths.R"))
N <- 4
k_spatial <- 1500
k_other <- 10
dataset <- load_model_dataset()
source(here::here("R", "preprocess.R"))
source(here::here("R", "cv.R"))

# Paper I's formula, read from its notebook so that there is one definition
code <- readLines(here::here("paper1-gam", "analysis.Rmd"), encoding = "UTF-8")
first <- grep("^make_gam2_formula <- function", code)
last <- first + which(code[first:length(code)] == "}")[1] - 1
eval(parse(text = code[first:last]))
gam2_formula <- make_gam2_formula(k_spatial, k_other, reference_values)

out <- file.path(paper_output_dir("paper3"), "saved_files")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Data for learning_curve.py
write.csv(dataset_property_sales_cv %>% select(-any_of(c("zoning_use_categories", "type_ordered"))),
          file.path(out, "property_sales.csv"), row.names = FALSE)

folds <- as.integer(commandArgs(trailingOnly = TRUE))
if (length(folds) == 0) folds <- seq_len(N)

sales <- dataset_property_sales_cv %>%
  mutate(across(c(coordinate_east, coordinate_north), ~ 500 * round(.x / 500)))

for (i in folds) {
  file <- file.path(out, sprintf("gam_link_fold%d.rds", i))
  if (file.exists(file)) next
  model <- bam(gam2_formula, data = filter(sales, validation_set != i),
               family = tw(link = "log"), method = "fREML", discrete = 1e6)
  link <- as.vector(predict(model, sales, type = "link", discrete = FALSE, block.size = 10000))
  saveRDS(link, file)
  held_out <- sales$validation_set == i
  error <- link[held_out] - log(sales$sales_price[held_out])
  message("Fold ", i, ": LMAPE ", round(mean(abs(error)), 4), ", PM20 ", round(mean(abs(exp(error) - 1) <= 0.2), 4))
}
