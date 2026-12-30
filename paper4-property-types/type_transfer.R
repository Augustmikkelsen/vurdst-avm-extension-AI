# ------------------------------------------------------------------------------
# Paper 4: can one model cover several property types?
#
#   Rscript paper4-property-types/type_transfer.R [--target=semi_detached] [--threads=1] [--cores=4] [--quick]
#
# model_dataset.rds holds detached and semi-detached houses only, so groups of
# houses stand in for a property type with fewer sales:
#
#   semi_detached  semi-detached houses; the source is detached houses
#   coastal_small  detached houses of at most 90 m2 within 1.5 km of the coast,
#                  outside the capital and the large cities (towards summer houses)
#   urban_small    homes of at most 90 m2 on lots of at most 400 m2 in the capital
#                  and the large cities (towards flats)
#
# In the last two the source is all other houses, so the target lies at the edge
# of the source's range. They remain houses. For real apartments and summer
# houses see real_types.R.
#
#   1. Transfer: how well are sales of the target type predicted by a model of
#      their own, by the source type's model, and by joint models, when few or
#      many sales of the target type are known?
#   2. Transfer in space: the same when no sales of the target type are known in
#      the municipality.
#   3. Location: do both types share one location index?
#   4. Lots: the standardised house value at every lot sale, for lot_transfer.R.
#
# Tables are written to output/paper4/<target>/ (not tracked).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(lubridate)
  library(mgcv)
})

args <- commandArgs(trailingOnly = TRUE)
quick <- "--quick" %in% args
threads <- as.integer(sub("--threads=", "", c(grep("^--threads=", args, value = TRUE), "--threads=1")[1]))
cores <- as.integer(sub("--cores=", "", c(grep("^--cores=", args, value = TRUE), "--cores=4")[1]))
target_name <- sub("--target=", "", c(grep("^--target=", args, value = TRUE), "--target=semi_detached")[1])
source(here::here("paper4-property-types", "prepare_types.R"))

# ------------------------------------------------------------------------------
# Models
#
# Log price with Gaussian errors: the comparison is between structures, and the
# fits are many. Paper 1 uses a Tweedie model with a log link.
# ------------------------------------------------------------------------------

smooth <- function(v, k, by = NULL) sprintf("s(%s, k = %d%s)", v, k, if (is.null(by)) "" else paste0(", by = ", by))

# In small samples a variable may take too few values for a curve, for example a
# distance that is at its cap almost everywhere. It then enters linearly, or not
# at all if it does not vary.
smooth_for <- function(data, v, k) {
  n <- vapply(v, function(x) n_distinct(data[[x]]), integer(1))
  c(smooth(v[n > k], k), v[n > 1 & n <= k])
}

# Types confined to some municipality types cannot have curves for all of them
common_terms <- function(k_space, k = 10, by_type = TRUE, data = NULL) {
  by <- if (by_type) "municipality_type"
  c(sprintf("s(coordinate_east, coordinate_north, k = %d)", k_space),
    smooth("sales_date_numeric", k, by),
    smooth(structure_terms, k, by),
    if (is.null(data)) smooth(location_terms, min(k, 6)) else smooth_for(data, location_terms, min(k, 6)),
    "number_of_bathrooms", "municipality_type", factor_terms)
}

# Deviations of the target type
deviation_terms <- function(k_space, k = 6) {
  c("target", smooth(c("sales_date_numeric", structure_terms), k, "target"),
    sprintf("s(coordinate_east, coordinate_north, k = %d, by = target)", k_space))
}

# bam() is fast because it rounds the covariates. Its default puts coordinates on
# a grid of 100 x 100 cells for the whole country as soon as there are more than
# 10,000 distinct addresses, about 4 km a cell, which hurts exactly the models
# with many sales. We therefore round the data ourselves, coordinates to 500 m and
# the other variables finely, and switch bam's own rounding off.
round_covariates <- function(data) {
  grid <- function(x, width) round(x / width) * width
  fine <- function(x) if (n_distinct(x) > 1000) grid(x, diff(range(x)) / 1000) else x
  data %>% mutate(across(c(coordinate_east, coordinate_north), ~ grid(.x, 500)),
                  across(all_of(setdiff(location_terms, "ocean_view")), fine),
                  lot_size = grid(lot_size, 5))
}

fit <- function(terms, data, ...) {
  bam(reformulate(terms, response = "log_price"), data = round_covariates(data), discrete = 1e6,
      nthreads = threads, method = "fREML", ...)
}

k_source <- if (quick) 100 else 600

# A model of the target type alone has to be simpler when there are few sales
fit_own <- function(data) {
  n <- nrow(data)
  if (n < 2000) {
    k_space <- min(60, floor(n / 6))
    terms <- c(sprintf("s(coordinate_east, coordinate_north, k = %d)", k_space),
               smooth_for(data, c("sales_date_numeric", structure_terms), 5),
               smooth_for(data, c("coast_distance", "train_station_distance"), 4), "number_of_bathrooms")
  } else {
    terms <- common_terms(min(k_source, floor(n / 20)), by_type = target_name == "semi_detached" && n >= 5000, data = data)
  }
  fit(terms, data)
}

# The same without coordinates: location enters through distances, views, forest
# and municipality type only. This is the fair benchmark where the target type
# has no sales nearby.
fit_own_no_space <- function(data) {
  small <- nrow(data) < 2000
  fit(c(smooth_for(data, c("sales_date_numeric", structure_terms), if (small) 5 else 10),
        smooth_for(data, if (small) c("coast_distance", "train_station_distance") else location_terms, if (small) 4 else 6),
        "number_of_bathrooms", if (n_distinct(data$municipality_type) > 1) "municipality_type", factor_terms), data)
}

# Correction of the source model's prediction, estimated on target sales
fit_correction <- function(data, detailed) {
  if (!detailed) return(lm(log_price ~ source_prediction, data = data))
  n <- nrow(data)
  terms <- c("source_prediction", smooth_for(data, structure_terms, 5), "s(sales_date_numeric, k = 4)",
             sprintf("s(coordinate_east, coordinate_north, k = %d)", min(200, max(20, floor(n / 15)))))
  fit(terms, data, select = TRUE)
}

# Log predictions. A factor level the model never saw, for example a heating type
# missing from a small sample, is given the reference level.
log_value <- function(model, data) {
  for (v in names(model$xlevels)) {
    unseen <- !as.character(data[[v]]) %in% model$xlevels[[v]]
    if (any(unseen)) data[[v]][unseen] <- if (v %in% names(factor_references)) factor_references[[v]] else model$xlevels[[v]][1]
  }
  # discrete = FALSE: a bam() model fitted with discrete covariates otherwise predicts on
  # a coarse grid (about 100 x 100 points for the map), whatever the grid of the fit
  as.numeric(predict(model, data, discrete = FALSE))
}

# Predictions of every model for the target sales in `test`
compare_models <- function(train_source, train_target, test, source_model) {
  train_target$source_prediction <- log_value(source_model, train_target)
  test$source_prediction <- log_value(source_model, test)
  k_dev <- min(300, max(20, floor(nrow(train_target) / 15)))
  joint <- bind_rows(train_source, train_target)
  own <- fit_own(train_target)
  own_no_space <- fit_own_no_space(train_target)
  level <- fit_correction(train_target, detailed = FALSE)
  correction <- fit_correction(train_target, detailed = TRUE)
  pooled <- fit(c(common_terms(k_source), "target"), joint)
  flexible <- fit(c(common_terms(k_source), deviation_terms(k_dev)), joint)
  tibble(row = test$row, log_price = test$log_price,
         `Source model, unadjusted` = test$source_prediction,
         `Own model` = log_value(own, test),
         `Own model, no coordinates` = log_value(own_no_space, test),
         `Source model, level and slope` = log_value(level, test),
         `Source model, smooth correction` = log_value(correction, test),
         `Joint model, common terms` = log_value(pooled, test),
         `Joint model, own deviations` = log_value(flexible, test)) %>%
    pivot_longer(-c(row, log_price), names_to = "model", values_to = "log_prediction")
}

# ------------------------------------------------------------------------------
# 1. Transfer with few or many sales of the target type
# ------------------------------------------------------------------------------

is_target <- sales$target == "target"
all_source <- sales[!is_target, ]
all_target <- sales[is_target, ]

log_step("Source model on ", nrow(all_source), " sales")
source_model <- fit(common_terms(k_source), all_source)
log_step("Source model done")

target_train <- all_target %>% filter(fold != 1)
target_test <- all_target %>% filter(fold == 1)
sizes <- c(200, 500, 1000, 2000, 3500, 5000, 10000)
sizes <- c(sizes[sizes < 0.9 * nrow(target_train)], nrow(target_train))
if (quick) sizes <- c(200, nrow(target_train))
draws <- function(n) if (n < nrow(target_train) && !quick) 3 else 1

runs <- map_dfr(sizes, ~ tibble(known = .x, draw = seq_len(draws(.x))))
learning <- run_parallel(seq_len(nrow(runs)), function(i) {
  known <- runs$known[i]
  draw <- runs$draw[i]
  log_step("Target sales known: ", known, ", draw ", draw)
  set.seed(1000 + draw)
  compare_models(all_source, target_train %>% slice_sample(n = known), target_test, source_model) %>%
    group_by(model) %>% reframe(score(log_price, log_prediction)) %>% mutate(known = known, draw = draw, .before = 1)
})
write_table(learning, "transfer_learning_curve")

# ------------------------------------------------------------------------------
# 2. Transfer to municipalities without sales of the target type
# ------------------------------------------------------------------------------

spatial_predictions <- run_parallel(seq_len(N), function(f) {
  log_step("Municipality fold ", f)
  compare_models(all_source, all_target %>% filter(municipality_fold != f),
                 all_target %>% filter(municipality_fold == f), source_model)
}) %>% left_join(all_target %>% select(row, municipality, municipality_type), by = "row")

spatial <- bind_rows(
  spatial_predictions %>% group_by(model) %>% reframe(score(log_price, log_prediction)) %>% mutate(municipality_type = "All"),
  spatial_predictions %>% group_by(municipality_type, model) %>% reframe(score(log_price, log_prediction)))
write_table(spatial, "transfer_municipalities")

# Paired intervals for the share within 20%, resampling whole municipalities
within <- spatial_predictions %>%
  mutate(hit = abs(exp(log_prediction - log_price) - 1) <= 0.2) %>%
  group_by(municipality, model) %>% summarise(hits = sum(hit), n = n(), .groups = "drop")
hits <- xtabs(hits ~ municipality + model, within)
counts <- xtabs(n ~ municipality + model, within)
set.seed(42)
boot <- replicate(2000, {
  i <- sample(nrow(hits), replace = TRUE)
  s <- 100 * colSums(hits[i, ]) / colSums(counts[i, ])
  s - s["Own model"]
})
write_table(tibble(model = colnames(hits),
                   gain_over_own = 100 * colSums(hits) / colSums(counts) - (100 * colSums(hits) / colSums(counts))["Own model"],
                   low = apply(boot, 1, quantile, 0.025), high = apply(boot, 1, quantile, 0.975)),
            "transfer_municipalities_gain")

# ------------------------------------------------------------------------------
# 3. One location index?
#
# Both types' own models price the same standard house at the same addresses.
# With one shared index, the two log values lie on a line.
# ------------------------------------------------------------------------------

log_step("Location index")
target_model <- fit_own(all_target)
standard_house <- function(data) {
  for (v in c("sales_date_numeric", "year_built", "year_rebuilt", "living_space", "lot_size", "number_of_bathrooms"))
    data[[v]] <- reference_values[[v]]
  for (v in factor_terms) data[[v]] <- factor(factor_references[[v]], levels = levels(sales[[v]]))
  data
}
at <- standard_house(all_target) %>% distinct(id, .keep_all = TRUE)
index <- at %>% transmute(municipality, municipality_type,
                          value_source = log_value(source_model, at),
                          value_target = log_value(target_model, at))
line <- function(d) {
  p <- prcomp(d[c("value_source", "value_target")])$rotation[, 1]
  tibble(n = nrow(d), correlation = cor(d$value_source, d$value_target),
         slope_ols = unname(coef(lm(value_target ~ value_source, d))[2]), slope_symmetric = unname(p[2] / p[1]),
         residual_sd = sd(resid(lm(value_target ~ value_source, d))),
         mean_gap = mean(d$value_target - d$value_source))
}
municipal <- index %>% group_by(municipality) %>% filter(n() >= 30) %>%
  summarise(value_source = mean(value_source), value_target = mean(value_target))
write_table(bind_rows(line(index) %>% mutate(level = "Addresses", .before = 1),
                      index %>% group_by(level = municipality_type) %>% group_modify(~ line(.x)) %>% ungroup(),
                      index %>% group_by(municipality) %>% mutate(across(starts_with("value"), ~ .x - mean(.x))) %>%
                        ungroup() %>% line() %>% mutate(level = "Within municipalities", .before = 1),
                      line(municipal) %>% mutate(level = "Municipality means", .before = 1)), "location_index")

if (target_name != "semi_detached") {
  log_step("Done. Tables are in ", dir_out)
  quit(save = "no")
}

# Elasticities of price with respect to size, age factors: what differs by type
effect <- function(model, v, from, to) {
  d <- at[rep(1, 2), ]
  d[[v]] <- c(from, to)
  diff(log_value(model, d))
}
changes <- tribble(~variable, ~from, ~to, "living_space", 100, 140, "lot_size", 400, 800, "year_built", 1970, 2010)
write_table(changes %>% mutate(source = pmap_dbl(list(variable, from, to), ~ effect(source_model, ..1, ..2, ..3)),
                               target = pmap_dbl(list(variable, from, to), ~ effect(target_model, ..1, ..2, ..3)),
                               elasticity_source = if_else(variable == "year_built", NA, source / log(to / from)),
                               elasticity_target = if_else(variable == "year_built", NA, target / log(to / from))),
            "effects_by_type")

# ------------------------------------------------------------------------------
# 4. Lots with the value of a standard house, for lot_transfer.R
# ------------------------------------------------------------------------------

log_step("Lots")
lots <- dataset_lot_sales %>% mutate(log_price = log(sales_price))
at_date <- standard_house(lots)
at_date$sales_date_numeric <- lots$sales_date_numeric
lots <- lots %>%
  mutate(value = log_value(source_model, at_date),
         floor_area = lot_size * maximum_coverage_percentage / 100, rest_area = lot_size - floor_area)

# Developments: chains of lot sales less than 100 m apart
clusters <- cutree(hclust(dist(lots[c("coordinate_east", "coordinate_north")]), "single"), h = 100)
lots$development <- clusters

saveRDS(list(index = index, lots = lots, spatial_predictions = spatial_predictions,
             source_model = source_model, target_model = target_model), file.path(dir_out, "type_transfer.rds"))
log_step("Done. Tables are in ", dir_out)
