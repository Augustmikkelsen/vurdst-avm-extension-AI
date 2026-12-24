# ------------------------------------------------------------------------------
# Paper 4: one big model for houses, apartments and summer houses
#
#   Rscript paper4-property-types/real_types.R [--target="Apartment"] [--threads=4] [--quick]
#
# Run build_types.R first. The target is Apartment, Summer house or House. How
# well are its sales predicted by boosted trees
#
#   Own model              trained on the target type alone
#   Other types, adjusted  trained on the two other types, then given the level
#                          and slope that fit the known target sales
#   One big model          trained on all three, with the type as a variable
#
# when few or many sales of the target type are known, and when none is known in
# the municipality? Test sales are never at an address that is used for training,
# so a flat is not predicted from other flats in its building.
#
# Tables are written to output/paper4/real/<target>/ (not tracked).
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

# The number of trees is chosen on a tenth of the addresses in the training data
fit_trees <- function(rows) {
  set.seed(1)
  addresses <- unique(sales$address[rows])
  held <- sales$address[rows] %in% sample(addresses, ceiling(length(addresses) / 10))
  matrix_for <- function(r) xgb.DMatrix(X[r, , drop = FALSE], label = y[r])
  model <- xgb.train(params = list(objective = "reg:squarederror", eta = 0.1, max_depth = if (length(rows) < 5000) 4 else 9,
                                   min_child_weight = 10, subsample = 0.8, colsample_bytree = 0.6, tree_method = "hist", nthread = threads),
                     data = matrix_for(rows[!held]), nrounds = if (quick) 200 else 3000,
                     evals = list(validation = matrix_for(rows[held])), early_stopping_rounds = 50, verbose = 0)
  function(r) predict(model, xgb.DMatrix(X[r, , drop = FALSE]))
}

compare <- function(train_target, test, train_other, other_trees) {
  own <- fit_trees(train_target)
  joint <- fit_trees(c(train_other, train_target))
  adjust <- lm(y ~ x, tibble(y = y[train_target], x = other_trees(train_target)))
  tibble(row = test, log_price = y[test], `Own model` = own(test),
         `Other types, adjusted` = as.numeric(predict(adjust, tibble(x = other_trees(test)))), `One big model` = joint(test)) %>%
    pivot_longer(-c(row, log_price), names_to = "model", values_to = "log_prediction")
}

score <- function(log_price, log_prediction) {
  ratio <- exp(log_prediction - log_price)
  tibble(tested = length(ratio), within_20 = 100 * mean(abs(ratio - 1) <= 0.2), mean_abs_log_error = mean(abs(log(ratio))),
         median_ratio = median(ratio), cod = 100 * mean(abs(ratio - median(ratio))) / median(ratio))
}

# Gain of one big model over the own model in points within 20%, with an
# interval from resampling whole municipalities
gain <- function(predictions) {
  d <- predictions %>%
    mutate(hit = 100 * (abs(exp(log_prediction - log_price) - 1) <= 0.2), municipality = sales$municipality[row]) %>%
    group_by(municipality) %>%
    summarise(gain = sum(hit[model == "One big model"]) - sum(hit[model == "Own model"]), n = sum(model == "Own model"))
  set.seed(42)
  b <- replicate(2000, { i <- sample(nrow(d), replace = TRUE); sum(d$gain[i]) / sum(d$n[i]) })
  tibble(gain = sum(d$gain) / sum(d$n), low = quantile(b, 0.025), high = quantile(b, 0.975))
}

is_target <- sales$type == target_name
target_rows <- which(is_target)
other_rows <- which(!is_target)

# 1. Few or many sales of the target type. Other types' sales at test addresses
#    are left out as well.
test_rows <- target_rows[sales$fold[target_rows] == 1]
train_rows <- target_rows[sales$fold[target_rows] != 1]
train_other <- other_rows[!sales$address[other_rows] %in% sales$address[test_rows]]
log_step("Model of the other types on ", length(train_other), " sales")
other_trees <- fit_trees(train_other)
sizes <- if (quick) 500 else c(200, 1000, 5000, 20000)
sizes <- c(sizes[sizes < 0.9 * length(train_rows)], length(train_rows))
predictions <- map_dfr(sizes, function(known) {
  map_dfr(seq_len(if (known <= 5000 && !quick) 2 else 1), function(draw) {
    log_step("Target sales known: ", known, ", draw ", draw)
    set.seed(1000 + draw)
    known_rows <- sample(train_rows, known)
    compare(known_rows, test_rows, train_other, other_trees) %>% mutate(known = known, draw = draw, .before = 1)
  })
})
write_table(predictions %>% group_by(known, draw, model) %>% reframe(score(log_price, log_prediction)), "learning_curve")
write_table(predictions %>% group_by(known) %>% group_modify(~ gain(.x)), "gain")
all_known <- predictions %>% filter(known == length(train_rows)) %>% mutate(municipality_type = sales$municipality_type[row])
write_table(all_known %>% group_by(municipality_type, model) %>% reframe(score(log_price, log_prediction)), "by_municipality_type")

# 2. No sales of the target type in the municipality
spatial <- map_dfr(seq_len(N), function(f) {
  log_step("Municipality fold ", f)
  here <- sales$municipality_fold[target_rows] == f
  compare(target_rows[!here], target_rows[here], other_rows, other_trees)
})
write_table(spatial %>% group_by(model) %>% reframe(score(log_price, log_prediction)), "municipalities")
write_table(gain(spatial), "municipalities_gain")
log_step("Done. Tables are in ", dir_out)
