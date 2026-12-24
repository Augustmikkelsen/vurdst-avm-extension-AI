# ------------------------------------------------------------------------------
# Out-of-fold predictions of Paper I's municipality-type GAM, used by noise.Rmd
#
#   Rscript paper3-accuracy/predictions.R [fold ...]
#
# Same formula, folds and settings as Paper I (fit_fold() in R/fit.R), except that
# bam() accumulates the QR decomposition over chunks of 10,000 rows instead of
# one chunk of all rows. The penalised fit is the same up to rounding, but a fold
# needs about 2.5 GB of memory instead of more than 16 GB.
#
# Writes output/paper3/saved_files/gam_link_fold<i>.rds: the log prediction of
# fold model i for every property sale, in the row order of dataset_property_sales_cv.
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

folds <- as.integer(commandArgs(trailingOnly = TRUE))
if (length(folds) == 0) folds <- seq_len(N)

for (i in folds) {
  file <- file.path(out, sprintf("gam_link_fold%d.rds", i))
  if (file.exists(file)) next
  model <- bam(gam2_formula, data = filter(dataset_property_sales_cv, validation_set != i),
               family = tw(link = "log"), method = "fREML", chunk.size = 10000)
  saveRDS(as.vector(predict(model, dataset_property_sales_cv, type = "link", block.size = 20000)), file)
  held_out <- dataset_property_sales_cv$validation_set == i
  error <- readRDS(file)[held_out] - log(dataset_property_sales_cv$sales_price[held_out])
  message("Fold ", i, ": LMAPE ", round(mean(abs(error)), 4), ", PM20 ", round(mean(abs(exp(error) - 1) <= 0.2), 4))
}
