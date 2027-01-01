# ------------------------------------------------------------------------------
# Paper 4: from the price of a standard summer house to the price of a lot
#
#   Rscript paper4-property-types/summer_curve.R [--cores=4] [--quick]
#
# Run build_types.R first. The steps of Paper 2, from the residual method to a
# hybrid with a map, on lots in summer house zones:
#
#   Residual               price of the standard summer house less an assumed building value
#   Constant building value  the same, with the building value estimated on lot sales
#   Linear, Log-linear, Log-linear with levels, Smooth   curves
#   V0, V25, V100, V400    lot sales only, with a map of k basis functions
#   H0, H25, H100, H400    the same with the price of the standard summer house
#   Local weighting        V400 near other lot sales, H25 farther away
#
# Accuracy is the share within 20% of the price, for random lots, developments,
# municipalities, and with nearby lot sales removed or as many at random. The last
# part replaces the standard summer house by a larger and newer one.
#
# In the model of summer house prices the effects of the building differ between
# types of municipality, as in Paper 2. Tables are written to
# output/paper4/summer_curve/ (not tracked).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(mgcv)
})

source(here::here("R", "paths.R"))
args <- commandArgs(trailingOnly = TRUE)
quick <- "--quick" %in% args
cores <- as.integer(sub("--cores=", "", c(grep("^--cores=", args, value = TRUE), "--cores=4")[1]))
dir_types <- paper_output_dir(file.path("paper4", "data"))
dir_out <- paper_output_dir(file.path("paper4", if (quick) "summer_curve_quick" else "summer_curve"))
write_table <- function(x, name) write.csv(x, file.path(dir_out, paste0(name, ".csv")), row.names = FALSE)
log_step <- function(...) message(format(Sys.time(), "[%H:%M:%S] "), ...)

lots <- readRDS(file.path(dir_types, "summer_lots.rds"))
houses <- readRDS(file.path(dir_types, "types.rds")) %>% filter(type == "Summer house", !id %in% lots$id) %>% droplevels()

# ------------------------------------------------------------------------------
# Price of the standard summer house
# ------------------------------------------------------------------------------

location_terms <- c("coast_distance", "lake_distance", "stream_distance", "road_distance", "highway_distance", "train_station_distance",
                    "railway_distance", "windturbine_distance", "ocean_view", "lake_view", "forest_size")
# The capital and the large cities have few summer houses, so they share a region
region_of <- function(m) factor(if_else(m %in% c("Capital", "Large city"), "Capital and large city", as.character(m)))
lots$region <- region_of(lots$municipality_type)
houses$region <- region_of(houses$municipality_type)
stopifnot(all(lots$region %in% houses$region), !anyNA(lots$region))
round_covariates <- function(data) {
  grid <- function(x, width) round(x / width) * width
  fine <- function(x) if (n_distinct(x) > 1000) grid(x, diff(range(x)) / 1000) else x
  data %>% mutate(across(c(coordinate_east, coordinate_north), ~ grid(.x, 500)), across(all_of(location_terms), fine), lot_size = grid(lot_size, 5))
}
building <- c("living_space", "year_built", "year_rebuilt")
house_model <- bam(reformulate(c("region", "s(coordinate_east, coordinate_north, k = 600)", "s(sales_date_numeric, k = 10)", "s(lot_size, k = 10)",
                                 sprintf("s(%s, k = 6)", location_terms), sprintf("s(%s, by = region, k = 6)", building),
                                 "number_of_bathrooms", "roof_type", "wall_type", "heating_type"), "log(sales_price)"),
                   data = round_covariates(houses), discrete = 1e6, method = "fREML")
log_step("House model done")
# The rebuilding year 1970 stands for "not rebuilt" (see build_types.R)
standard <- list(reference = tibble(living_space = 80, year_built = 1980), new = tibble(living_space = 120, year_built = 2020)) %>%
  map(~ mutate(.x, year_rebuilt = 1970, number_of_bathrooms = 1, roof_type = "Fiber cement", wall_type = "Wood", heating_type = "Electric heating"))
standard_price <- function(data, house) {
  as.numeric(predict(house_model, bind_cols(select(data, -any_of(names(standard[[house]]))), standard[[house]]), discrete = FALSE))
}
prepare <- function(data, house = "reference") {
  data %>% mutate(x = standard_price(data, house), X = exp(x) / 1e6, size = log(lot_size))
}
lots <- prepare(lots) %>% mutate(row = row_number(), price = sales_price / 1e6)
xy <- as.matrix(lots[c("coordinate_east", "coordinate_north")])

# ------------------------------------------------------------------------------
# Models. Each takes training and test lots and returns predicted prices
# ------------------------------------------------------------------------------

lot_terms <- c("s(size, k = 6)", "s(sales_date_numeric, k = 6)")
in_logs <- function(terms) function(train, test) {
  model <- bam(reformulate(c(terms, lot_terms), "price"), data = train, family = Gamma("log"), method = "fREML", discrete = TRUE, nthreads = 1)
  as.numeric(predict(model, test, type = "response", discrete = FALSE))
}
in_kroner <- function(formula) function(train, test) as.numeric(predict(bam(formula, data = train, method = "fREML"), test))
detailed <- function(k, x = NULL) {
  in_logs(c("region", x, sprintf("s(%s, k = 5)", location_terms), if (k > 0) sprintf("s(coordinate_east, coordinate_north, k = %d)", k)))
}
curves <- list(`Constant building value` = in_kroner(price ~ offset(X) + s(size, k = 6) + s(sales_date_numeric, k = 6)),
               Linear = in_kroner(price ~ X + s(size, k = 6) + s(sales_date_numeric, k = 6)),
               `Log-linear` = in_logs("x"), `Log-linear with levels` = in_logs(c("x", "region")), Smooth = in_logs("s(x, k = 10)"))
building_values <- c(0.4, 0.6, 0.8, 1)
residual <- map(set_names(building_values, sprintf("Residual, %.1f million", building_values)), function(K) {
  force(K)
  # The assumed building value grows by 2% a year up to 2024
  function(train, test) test$X - K * 1.02^(test$sales_date_numeric - 2024)
})
maps <- c(0, 25, 100, 400)
matched <- c(set_names(map(maps, ~ detailed(.x)), paste0("V", maps)), set_names(map(maps, ~ detailed(.x, "x")), paste0("H", maps)))
models <- c(residual, curves, matched)

run_parallel <- function(x, f) {
  out <- parallel::mclapply(x, f, mc.cores = cores, mc.preschedule = FALSE)
  # A worker killed for lack of memory returns NULL, which bind_rows() would drop silently
  failed <- !vapply(out, is.data.frame, logical(1))
  if (any(failed)) stop("A run failed: ", format(out[failed][[1]]))
  bind_rows(out)
}
value <- function(models, train, test, ...) {
  distance <- nabor::knn(xy[train, , drop = FALSE], xy[test, , drop = FALSE], k = 1)$nn.dists[, 1]
  about <- tibble(...)
  imap_dfr(models, function(f, name) tibble(about, model = name, row = test, distance, prediction = f(lots[train, ], lots[test, ])))
}

# ------------------------------------------------------------------------------
# Accuracy
# ------------------------------------------------------------------------------

set.seed(1)
lots$development <- cutree(hclust(dist(xy), "single"), h = 100)
grouped_folds <- function(g, n = 5) { u <- unique(g); sample(rep(seq_len(n), length.out = length(u)))[match(g, u)] }
folds <- tibble(`Random lots` = grouped_folds(lots$row), Developments = grouped_folds(lots$development), Municipalities = grouped_folds(as.character(lots$municipality)))
jobs <- expand_grid(design = names(folds), fold = seq_len(if (quick) 1 else 5))
predictions <- run_parallel(seq_len(nrow(jobs)), function(i) {
  held <- folds[[jobs$design[i]]] == jobs$fold[i]
  value(models, which(!held), which(held), design = jobs$design[i], radius = 0, removal = "None")
})
log_step("Cross-validation done")

# Paper 2's distance test: 20 sets of 100 lots
sets <- matrix(sample(nrow(lots), 2000), ncol = 20)
jobs <- expand_grid(set = seq_len(if (quick) 1 else 20), radius = c(0, 0.5, 1, 2, 5), removal = c("Nearby", "Random")) %>% filter(radius > 0 | removal == "Nearby")
removed <- run_parallel(seq_len(nrow(jobs)), function(i) {
  j <- jobs[i, ]
  test <- sets[, j$set]
  rest <- setdiff(lots$row, test)
  near <- nabor::knn(xy[test, ], xy[rest, ], k = 1)$nn.dists[, 1] < 1000 * j$radius
  set.seed(500 + j$set)
  train <- if (j$removal == "Nearby") rest[!near] else sample(rest, sum(!near))
  # The other models are run for the largest distance only
  tested_models <- if (j$radius == 5 && j$removal == "Nearby") models else matched[c("V25", "H25", "V400", "H400")]
  value(tested_models, train, test, design = "Distance", radius = j$radius, removal = j$removal) %>% mutate(left = length(train))
})
log_step("Distance test done")

all <- bind_rows(predictions, removed)
key <- c("design", "radius", "removal", "row", "distance")
blend <- all %>% filter(model %in% c("V400", "H25")) %>% select(all_of(key), left, model, prediction) %>% pivot_wider(names_from = model, values_from = prediction) %>%
  mutate(w = exp(-distance / 250), prediction = exp(w * log(V400) + (1 - w) * log(H25)), model = "Local weighting") %>% select(-V400, -H25, -w)
all <- bind_rows(all, blend) %>% mutate(price = lots$price[row], municipality = lots$municipality[row], hit = 100 * (abs(prediction / price - 1) <= 0.2),
                                        error = if_else(prediction > 0, abs(log(pmax(prediction, 1e-9) / price)), NA_real_))
saveRDS(all, file.path(dir_out, "predictions.rds"))
write_table(all %>% group_by(design, radius, removal, model) %>%
              summarise(left = mean(left), lots = n(), within_20 = mean(hit), mean_abs_log_error = mean(error, na.rm = TRUE), not_positive = 100 * mean(prediction <= 0),
                        median_ratio = median(prediction / price), .groups = "drop"), "accuracy")

interval <- function(d) {
  m <- d %>% group_by(municipality) %>% summarise(s = sum(difference), n = n())
  set.seed(42)
  b <- replicate(2000, { i <- sample(nrow(m), replace = TRUE); sum(m$s[i]) / sum(m$n[i]) })
  tibble(difference = sum(m$s) / sum(m$n), low = quantile(b, 0.025), high = quantile(b, 0.975))
}
compare <- function(d, new, base) {
  d %>% filter(model %in% c(new, base)) %>% select(design, radius, removal, row, municipality, model, hit) %>% pivot_wider(names_from = model, values_from = hit) %>%
    mutate(difference = .data[[new]] - .data[[base]]) %>% group_by(design, radius, removal) %>% group_modify(~ interval(.x)) %>% ungroup() %>%
    mutate(comparison = paste(new, "less", base), .before = 1)
}
best <- all %>% filter(design == "Municipalities", grepl("^Residual", model)) %>% group_by(model) %>% summarise(hit = mean(hit)) %>% slice_max(hit, n = 1, with_ties = FALSE) %>% pull(model)
main <- all %>% filter(design != "Distance")
write_table(bind_rows(map_dfr(maps, ~ compare(main, paste0("H", .x), paste0("V", .x))), map_dfr(c(25, 400), ~ compare(removed %>% left_join(distinct(all, design, radius, removal, row, model, municipality, hit), by = c("design", "radius", "removal", "row", "model")), paste0("H", .x), paste0("V", .x))),
                      compare(main, "Log-linear with levels", best), compare(main, "Linear", "Constant building value"), compare(main, "Log-linear with levels", "Smooth"),
                      compare(main, "Log-linear with levels", "Log-linear"), compare(main, "H25", "Log-linear with levels"), compare(main, "H25", "V400"), compare(main, "Local weighting", "H25"),
                      compare(all %>% filter(design == "Distance", radius == 5, removal == "Nearby"), "Log-linear with levels", "V400"),
                      compare(all %>% filter(design == "Distance", radius == 5, removal == "Nearby"), "Log-linear with levels", best)), "differences")
write_table(map_dfr(c(25, 400), function(k) {
  all %>% filter(design == "Distance", radius > 0, model %in% paste0(c("H", "V"), k)) %>% select(radius, removal, row, municipality, model, hit) %>%
    pivot_wider(names_from = c(model, removal), values_from = hit) %>%
    mutate(difference = .data[[paste0("H", k, "_Nearby")]] - .data[[paste0("V", k, "_Nearby")]] - .data[[paste0("H", k, "_Random")]] + .data[[paste0("V", k, "_Random")]]) %>%
    group_by(radius) %>% group_modify(~ interval(.x)) %>% ungroup() %>% mutate(k = k, .before = 1)
}), "distance_contrast")

# Accuracy at the distances of the summer houses themselves. The houses that were
# sold stand in for the stock.
stock <- houses %>% distinct(coordinate_east, coordinate_north, .keep_all = TRUE)
stock$distance <- nabor::knn(xy, as.matrix(stock[c("coordinate_east", "coordinate_north")]), k = 1)$nn.dists[, 1]
breaks <- c(-1, 100, 200, 500, 1000, 2000, 5000, Inf)
share <- as.numeric(prop.table(table(cut(stock$distance, breaks))))
by_distance <- all %>% filter(removal != "Random", model %in% c("V25", "H25", "V400", "H400", "Local weighting")) %>% mutate(group = cut(distance, breaks)) %>%
  group_by(model, group) %>% summarise(tests = n(), within_20 = mean(hit), .groups = "drop") %>% mutate(share_of_houses = share[as.integer(group)])
write_table(by_distance, "by_distance")
write_table(by_distance %>% group_by(model) %>% summarise(within_20 = sum(within_20 * share_of_houses) / sum(share_of_houses)), "distance_standardised")

# ------------------------------------------------------------------------------
# Another standard summer house
# ------------------------------------------------------------------------------

stock <- stock %>% mutate(sales_date_numeric = 2024)
new_lots <- lots %>% mutate(x = standard_price(lots, "new"), X = exp(x) / 1e6)
old_stock <- prepare(stock)
new_stock <- prepare(stock, "new")
write_table(tibble(region = old_stock$region, ratio = new_stock$X / old_stock$X) %>% group_by(region) %>% summarise(houses = n(), ratio = median(ratio)), "standard_price_ratio")
write_table(tibble(share_above_p99 = 100 * mean(old_stock$X > quantile(lots$X, 0.99)), p99 = quantile(lots$X, 0.99), median_lots = median(lots$X), median_stock = median(old_stock$X),
                   median_lot_price = median(lots$price), median_share = 100 * median(lots$price / lots$X)), "range")
change <- imap_dfr(c(curves, matched["H25"]), function(f, name) {
  tibble(model = name, region = stock$region, old = f(lots, old_stock), new = f(new_lots, new_stock))
})
write_table(change %>% group_by(model) %>% summarise(not_positive = 100 * mean(old <= 0 | new <= 0), median_change = 100 * median(exp(abs(log(new / old)))[old > 0 & new > 0] - 1),
                                                     p90_change = 100 * quantile(exp(abs(log(new / old)))[old > 0 & new > 0] - 1, 0.9)), "other_standard_house")
write_table(change %>% mutate(across(c(old, new), ~ pmax(.x, 0))) %>% group_by(model) %>% mutate(old = old / sum(old), new = new / sum(new)) %>%
              group_by(model, region) %>% summarise(share_old = 100 * sum(old), share_new = 100 * sum(new), .groups = "drop"), "other_standard_house_shares")
elasticity <- function(terms) {
  m <- bam(reformulate(c(terms, lot_terms), "price"), data = lots, family = Gamma("log"), method = "fREML")
  tibble(terms = paste(terms, collapse = " + "), elasticity = coef(m)[["x"]], standard_error = summary(m)$p.table["x", 2])
}
write_table(bind_rows(elasticity("x"), elasticity(c("x", "region"))), "elasticity")
log_step("Done. Tables are in ", dir_out)
