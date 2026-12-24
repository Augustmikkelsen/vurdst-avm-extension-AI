# ------------------------------------------------------------------------------
# Paper 4: one big model with boosted trees
#
#   Rscript paper4-property-types/one_big_model.R [--target=semi_detached] [--threads=4] [--quick]
#
# type_transfer.R asks what can be shared between property types in a model that
# can be read term by term. Its joint models only share what their formulas
# allow. Boosted trees find the interactions between type, location and structure
# themselves, so they show whether one big model loses to separate models because
# types differ, or because the formula is too stiff. Same target types, folds and
# draws as type_transfer.R.
#
#   Own trees      trained on the target type's sales alone
#   Source trees   trained on the source type alone
#   Joint trees    trained on both, with the type as a variable
#
# Tables are written to output/paper4/<target>/ (not tracked).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(lubridate)
  library(xgboost)
})

args <- commandArgs(trailingOnly = TRUE)
quick <- "--quick" %in% args
threads <- as.integer(sub("--threads=", "", c(grep("^--threads=", args, value = TRUE), "--threads=4")[1]))
cores <- 1
target_name <- sub("--target=", "", c(grep("^--target=", args, value = TRUE), "--target=semi_detached")[1])
source(here::here("paper4-property-types", "prepare_types.R"))

numeric_terms <- c("coordinate_east", "coordinate_north", location_terms, structure_terms, "sales_date_numeric", "number_of_bathrooms")
X <- cbind(as.matrix(mutate(sales[numeric_terms], across(everything(), as.numeric))),
           model.matrix(reformulate(c("municipality_type", factor_terms)), sales)[, -1])
type <- cbind(target = as.numeric(sales$target == "target"))
y <- sales$log_price

# The number of trees is chosen on a tenth of the properties in the training data
fit_trees <- function(rows, with_type = FALSE) {
  set.seed(1)
  ids <- unique(sales$id[rows])
  held <- sales$id[rows] %in% sample(ids, ceiling(length(ids) / 10))
  data <- if (with_type) cbind(X, type) else X
  matrix_for <- function(r) xgb.DMatrix(data[r, , drop = FALSE], label = y[r])
  small <- length(rows) < 5000
  model <- xgb.train(params = list(objective = "reg:squarederror", eta = 0.1, max_depth = if (small) 4 else 8,
                                   min_child_weight = 10, subsample = 0.8, colsample_bytree = 0.6,
                                   tree_method = "hist", nthread = threads),
                     data = matrix_for(rows[!held]), nrounds = if (quick) 200 else 3000,
                     evals = list(validation = matrix_for(rows[held])), early_stopping_rounds = 50, verbose = 0)
  function(r) predict(model, xgb.DMatrix(data[r, , drop = FALSE]))
}

compare_trees <- function(train_target, test, source_trees) {
  own <- fit_trees(train_target)
  joint <- fit_trees(c(source_rows, train_target), with_type = TRUE)
  tibble(row = test, log_price = y[test], `Own trees` = own(test), `Source trees` = source_trees(test), `Joint trees` = joint(test)) %>%
    pivot_longer(-c(row, log_price), names_to = "model", values_to = "log_prediction")
}

source_rows <- which(sales$target == "source")
target_rows <- which(sales$target == "target")
log_step("Source trees")
source_trees <- fit_trees(source_rows)

# 1. Few or many sales of the target type, same draws as type_transfer.R
train_rows <- target_rows[sales$fold[target_rows] != 1]
test_rows <- target_rows[sales$fold[target_rows] == 1]
sizes <- if (quick) 200 else c(200, 500, 1000, 2000, 3500, 5000, 10000)
sizes <- c(sizes[sizes < 0.9 * length(train_rows)], length(train_rows))
predictions <- map_dfr(sizes, function(known) {
  map_dfr(seq_len(if (known < length(train_rows) && !quick) 3 else 1), function(draw) {
    log_step("Target sales known: ", known, ", draw ", draw)
    set.seed(1000 + draw)
    known_rows <- tibble(r = train_rows) %>% slice_sample(n = known) %>% pull(r)
    compare_trees(known_rows, test_rows, source_trees) %>%
      mutate(known = known, draw = draw, .before = 1)
  })
})
write_table(predictions %>% group_by(known, draw, model) %>% reframe(score(log_price, log_prediction)), "trees_learning_curve")

# Gain of the joint trees over the own trees in points within 20%, with an
# interval from resampling whole municipalities
hits <- predictions %>%
  mutate(hit = 100 * (abs(exp(log_prediction - log_price) - 1) <= 0.2), municipality = sales$municipality[row]) %>%
  select(known, draw, row, municipality, model, hit) %>% pivot_wider(names_from = model, values_from = hit) %>%
  group_by(known, municipality) %>% summarise(gain = sum(`Joint trees` - `Own trees`), n = n(), .groups = "drop")
set.seed(42)
gain <- hits %>% group_by(known) %>% group_modify(function(d, key) {
  b <- replicate(2000, { i <- sample(nrow(d), replace = TRUE); sum(d$gain[i]) / sum(d$n[i]) })
  tibble(gain = sum(d$gain) / sum(d$n), low = quantile(b, 0.025), high = quantile(b, 0.975))
}) %>% ungroup()
write_table(gain, "trees_gain")

# 2. No sales of the target type in the municipality
spatial <- map_dfr(seq_len(N), function(f) {
  log_step("Municipality fold ", f)
  here <- sales$municipality_fold[target_rows] == f
  compare_trees(target_rows[!here], target_rows[here], source_trees)
})
write_table(spatial %>% group_by(model) %>% reframe(score(log_price, log_prediction)), "trees_municipalities")
log_step("Done. Tables are in ", dir_out)
