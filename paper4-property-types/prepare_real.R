# ------------------------------------------------------------------------------
# Paper 4: data, folds, boosted trees and scores shared by real_types.R,
# local_sales.R, forward.R, scarce_places.R and repeat_sales.R.
# Sourced by them, not run by itself.
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(xgboost)
})

source(here::here("R", "paths.R"))
args <- commandArgs(trailingOnly = TRUE)
quick <- "--quick" %in% args
threads <- as.integer(sub("--threads=", "", c(grep("^--threads=", args, value = TRUE), "--threads=4")[1]))
target_name <- sub("--target=", "", c(grep("^--target=", args, value = TRUE), "--target=Apartment")[1])
dir_out <- paper_output_dir(file.path("paper4", if (quick) "real_quick" else "real", gsub(" ", "_", tolower(target_name))))
log_step <- function(...) message(format(Sys.time(), "[%H:%M:%S] "), ...)
write_table <- function(x, name) write.csv(x, file.path(dir_out, paste0(name, ".csv")), row.names = FALSE)
N <- 4

sales <- readRDS(file.path(paper_output_dir(file.path("paper4", "data")), "types.rds"))
stopifnot(target_name %in% levels(sales$type))
if (quick) {
  set.seed(1)
  sales <- slice_sample(sales, n = 40000)
}
sales <- sales %>% mutate(row = row_number(), log_price = log(sales_price), address = paste(coordinate_east, coordinate_north))
set.seed(123)
sales <- sales %>%
  left_join(sales %>% distinct(address) %>% mutate(fold = sample(rep(seq_len(N), length.out = n()))), by = "address") %>%
  left_join(sales %>% distinct(municipality) %>% mutate(municipality_fold = sample(rep(seq_len(N), length.out = n()))), by = "municipality")

X <- cbind(sales %>% select(coordinate_east:forest_size, living_space, number_of_rooms, number_of_bathrooms, number_of_floors, lot_size,
                            year_built, year_rebuilt, sales_date_numeric) %>% mutate(across(everything(), as.numeric)) %>% as.matrix(),
           model.matrix(~ municipality_type + roof_type + wall_type + heating_type + type, sales)[, -1])
y <- sales$log_price

# The number of trees is chosen on a tenth of the addresses in the training data,
# or on a tenth of its municipalities
fit_trees <- function(rows, X = get("X", globalenv()), unit = "address") {
  set.seed(1)
  units <- unique(as.character(sales[[unit]][rows]))
  held <- as.character(sales[[unit]][rows]) %in% sample(units, ceiling(length(units) / 10))
  matrix_for <- function(r) xgb.DMatrix(X[r, , drop = FALSE], label = y[r])
  model <- xgb.train(params = list(objective = "reg:squarederror", eta = 0.1, max_depth = if (length(rows) < 5000) 4 else 9,
                                   min_child_weight = 10, subsample = 0.8, colsample_bytree = 0.6, tree_method = "hist", nthread = threads),
                     data = matrix_for(rows[!held]), nrounds = if (quick) 200 else 3000,
                     evals = list(validation = matrix_for(rows[held])), early_stopping_rounds = 50, verbose = 0)
  function(r) predict(model, xgb.DMatrix(X[r, , drop = FALSE]))
}

score <- function(log_price, log_prediction) {
  ratio <- exp(log_prediction - log_price)
  tibble(tested = length(ratio), within_20 = 100 * mean(abs(ratio - 1) <= 0.2), mean_abs_log_error = mean(abs(log(ratio))),
         median_ratio = median(ratio), cod = 100 * mean(abs(ratio - median(ratio))) / median(ratio))
}

# Gain of one model over another in points within 20%, with an interval from
# resampling whole municipalities
gain <- function(predictions, new = "One big model", base = "Own model") {
  d <- predictions %>%
    mutate(hit = 100 * (abs(exp(log_prediction - log_price) - 1) <= 0.2), municipality = sales$municipality[row]) %>%
    group_by(municipality) %>%
    summarise(gain = sum(hit[model == new]) - sum(hit[model == base]), n = sum(model == base))
  set.seed(42)
  b <- replicate(2000, { i <- sample(nrow(d), replace = TRUE); sum(d$gain[i]) / sum(d$n[i]) })
  tibble(gain = sum(d$gain) / sum(d$n), low = quantile(b, 0.025), high = quantile(b, 0.975))
}

is_target <- sales$type == target_name
target_rows <- which(is_target)
other_rows <- which(!is_target)
