# ------------------------------------------------------------------------------
# Out-of-fold predictions of Paper I's municipality-type GAM, used by noise.Rmd
#
#   Rscript paper3-accuracy/predictions.R [fold ...]
#   Rscript paper3-accuracy/predictions.R squares [fold ...]
#
# With `squares`, whole 5 x 5 km squares are held out instead of single sales, so the
# model cannot learn from sales next door. Writes squares_gam_fold<i>.csv.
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

# Folds of 5 x 5 km squares, used by `squares` here and in learning_curve.py
squares_file <- file.path(out, "square_folds.csv")
if (!file.exists(squares_file)) {
  square <- paste(dataset_property_sales_cv$coordinate_east %/% 5000, dataset_property_sales_cv$coordinate_north %/% 5000)
  set.seed(1)
  fold_of <- sample(rep_len(seq_len(N), n_distinct(square)))
  write.csv(data.frame(row = seq_along(square), fold = fold_of[match(square, unique(square))]), squares_file, row.names = FALSE)
}

arguments <- commandArgs(trailingOnly = TRUE)
squares <- "squares" %in% arguments
folds <- as.integer(setdiff(arguments, "squares"))
if (length(folds) == 0) folds <- seq_len(N)

sales <- dataset_property_sales_cv %>%
  mutate(across(c(coordinate_east, coordinate_north), ~ 500 * round(.x / 500)))
if (squares) sales$validation_set <- read.csv(squares_file)$fold

for (i in folds) {
  file <- file.path(out, sprintf(if (squares) "squares_gam_fold%d.csv" else "gam_link_fold%d.rds", i))
  if (file.exists(file)) next
  # With squares held out the fit can alternate between two solutions whose deviance
  # differs by less than 0.1%, so the number of iterations is capped
  model <- bam(gam2_formula, data = filter(sales, validation_set != i),
               family = tw(link = "log"), method = "fREML", discrete = 1e6,
               control = gam.control(maxit = if (squares) 40 else 200))
  held_out <- which(sales$validation_set == i)
  rows <- if (squares) held_out else seq_len(nrow(sales))
  link <- as.vector(predict(model, sales[rows, ], type = "link", discrete = FALSE, block.size = 10000))
  if (squares) write.csv(data.frame(row = rows, gam = link), file, row.names = FALSE) else saveRDS(link, file)
  error <- link[match(held_out, rows)] - log(sales$sales_price[held_out])
  message("Fold ", i, ": LMAPE ", round(mean(abs(error)), 4), ", PM20 ", round(mean(abs(exp(error) - 1) <= 0.2), 4))
}
