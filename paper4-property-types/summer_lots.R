# ------------------------------------------------------------------------------
# Paper 4: does the price of a standard summer house help to value summer house
# lots, and can the price of a standard ordinary house do the same job?
#
#   Rscript paper4-property-types/summer_lots.R [--cores=4]
#
# Run build_types.R first. This repeats the matched experiment of Paper 2 for
# lots in summer house zones. The lot model is the same in every version. Only
# the location value it is given differs:
#
#   No house price      none
#   Summer house price  value of a standard summer house at the lot, from a model
#                       of summer house sales
#   House price         value of a standard ordinary house at the lot, from a
#                       model of ordinary house sales
#   Both                both values
#
# Every version is fitted with and without a location surface of its own. Lots
# are predicted for held-out groups of nearby lots, for held-out municipalities,
# and with all lot sales within 5 km removed. A last test removes lot sales within 1
# to 10 km, and as many at random. House and summer house sales stay
# known everywhere, except sales of the lots' own properties.
#
# The house models are additive, simpler than Paper 1's, with Gaussian errors in
# logs. Tables are written to output/paper4/summer_lots/ (not tracked).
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
cores <- as.integer(sub("--cores=", "", c(grep("^--cores=", args, value = TRUE), "--cores=4")[1]))
dir_types <- paper_output_dir(file.path("paper4", "data"))
dir_out <- paper_output_dir(file.path("paper4", "summer_lots"))
write_table <- function(x, name) write.csv(x, file.path(dir_out, paste0(name, ".csv")), row.names = FALSE)

lots <- readRDS(file.path(dir_types, "summer_lots.rds")) %>% mutate(row = row_number(), log_price = log(sales_price))
types <- readRDS(file.path(dir_types, "types.rds")) %>% filter(type != "Apartment", !id %in% lots$id) %>% droplevels()

# ------------------------------------------------------------------------------
# Value of a standard house at every lot, on the date of the lot sale
# ------------------------------------------------------------------------------

location_terms <- c("coast_distance", "lake_distance", "stream_distance", "road_distance", "highway_distance", "train_station_distance",
                    "railway_distance", "windturbine_distance", "ocean_view", "lake_view", "forest_size")
round_covariates <- function(data) {
  grid <- function(x, width) round(x / width) * width
  fine <- function(x) if (n_distinct(x) > 1000) grid(x, diff(range(x)) / 1000) else x
  data %>% mutate(across(c(coordinate_east, coordinate_north), ~ grid(.x, 500)), across(all_of(location_terms), fine), lot_size = grid(lot_size, 5))
}
house_formula <- reformulate(c("s(coordinate_east, coordinate_north, k = 600)", "s(sales_date_numeric, k = 10)",
                               sprintf("s(%s, k = 10)", c("living_space", "year_built", "year_rebuilt", "lot_size")),
                               sprintf("s(%s, k = 6)", location_terms), "number_of_bathrooms", "roof_type", "wall_type", "heating_type"), "log(sales_price)")
# The rebuilding year 1970 stands for "not rebuilt" (see build_types.R)
standard <- list(House = tibble(living_space = 140, year_built = 1970, year_rebuilt = 1970, lot_size = 800, number_of_bathrooms = 1,
                                roof_type = "Fiber cement", wall_type = "Brick", heating_type = "District heating"),
                 `Summer house` = tibble(living_space = 80, year_built = 1980, year_rebuilt = 1970, lot_size = 1200, number_of_bathrooms = 1,
                                         roof_type = "Fiber cement", wall_type = "Wood", heating_type = "Electric heating"))
# discrete = FALSE: a bam() model fitted with discrete covariates otherwise predicts on
# a coarse grid (about 100 x 100 points for the map), whatever the grid of the fit
value_at_lots <- function(of_type) {
  sales <- types %>% filter(type == of_type) %>% droplevels()
  model <- bam(house_formula, data = round_covariates(sales), discrete = 1e6, nthreads = 1, method = "fREML")
  as.numeric(predict(model, bind_cols(lots %>% select(-lot_size), standard[[of_type]]), discrete = FALSE))
}
values <- parallel::mclapply(names(standard), value_at_lots, mc.cores = min(2, cores))
stopifnot(all(vapply(values, is.numeric, logical(1))))
lots$value_house <- values[[1]]
lots$value_summer <- values[[2]]

# ------------------------------------------------------------------------------
# Matched comparison
# ------------------------------------------------------------------------------

versions <- list(`No house price` = NULL, `Summer house price` = "s(value_summer, k = 8)", `House price` = "s(value_house, k = 8)",
                 Both = c("s(value_summer, k = 8)", "s(value_house, k = 8)"))
fit_lots <- function(terms, k, data) {
  base <- c("s(log(lot_size), k = 6)", "s(sales_date_numeric, k = 6)", "s(coast_distance, k = 5)")
  space <- if (k > 0) sprintf("s(coordinate_east, coordinate_north, k = %d)", k)
  bam(reformulate(c(base, space, terms), "log_price"), data = data, method = "fREML")
}
xy <- as.matrix(lots[c("coordinate_east", "coordinate_north")])

set.seed(1)
lots$development <- cutree(hclust(dist(xy), "single"), h = 100)
grouped_folds <- function(g, n = 10) { u <- unique(g); sample(rep(seq_len(n), length.out = length(u)))[match(g, u)] }
lots$fold_development <- grouped_folds(lots$development)
lots$fold_municipality <- grouped_folds(lots$municipality)
lots$fold_buffer <- grouped_folds(lots$development, 40)

training_rows <- function(design, f) {
  if (design == "Lots within 5 km removed") {
    test <- xy[lots$fold_buffer == f, , drop = FALSE]
    near <- apply(xy, 1, function(p) min((test[, 1] - p[1])^2 + (test[, 2] - p[2])^2) < 5000^2)
    which(!near)
  } else which(lots[[c(`Held-out developments` = "fold_development", `Held-out municipalities` = "fold_municipality")[[design]]]] != f)
}
test_rows <- function(design, f) which(lots[[switch(design, `Held-out developments` = "fold_development", `Held-out municipalities` = "fold_municipality",
                                                    "fold_buffer")]] == f)

runs <- expand_grid(design = c("Held-out developments", "Held-out municipalities", "Lots within 5 km removed"), f = 1:40, k = c(0, 100)) %>%
  filter(f <= 10 | design == "Lots within 5 km removed")
# A worker killed for lack of memory returns NULL, which bind_rows() would drop silently
bind_complete <- function(results) {
  stopifnot("A run failed" = all(vapply(results, is.data.frame, logical(1))))
  bind_rows(results)
}
predictions <- bind_complete(parallel::mclapply(seq_len(nrow(runs)), function(i) {
  r <- runs[i, ]
  train <- lots[training_rows(r$design, r$f), ]
  test <- lots[test_rows(r$design, r$f), ]
  imap_dfr(versions, ~ tibble(design = r$design, k = r$k, version = .y, row = test$row, municipality = test$municipality, log_price = test$log_price,
                              log_prediction = as.numeric(predict(fit_lots(.x, r$k, train), test))))
}, mc.cores = cores))

scores <- predictions %>% group_by(design, k, version) %>%
  summarise(lots = n(), within_20 = 100 * mean(abs(exp(log_prediction - log_price) - 1) <= 0.2),
            mean_abs_log_error = mean(abs(log_prediction - log_price)), .groups = "drop")
write_table(scores, "scores")

# Differences in mean absolute log error, resampling municipalities
errors <- predictions %>% mutate(error = abs(log_prediction - log_price)) %>%
  select(design, k, row, municipality, version, error) %>% pivot_wider(names_from = version, values_from = error)
difference <- function(d, a, b) {
  m <- d %>% group_by(municipality) %>% summarise(s = sum(.data[[a]] - .data[[b]]), n = n())
  set.seed(42)
  boot <- replicate(2000, { i <- sample(nrow(m), replace = TRUE); sum(m$s[i]) / sum(m$n[i]) })
  tibble(comparison = paste(a, "less", tolower(b)), difference = sum(m$s) / sum(m$n), low = quantile(boot, 0.025), high = quantile(boot, 0.975))
}
write_table(errors %>% group_by(design, k) %>%
              group_modify(~ bind_rows(difference(.x, "Summer house price", "No house price"), difference(.x, "House price", "No house price"),
                                       difference(.x, "Summer house price", "House price"), difference(.x, "Both", "Summer house price"))), "differences")

# Paper II's distance test. All training lots within a radius of any test lot are
# removed. As a control, equally many are removed at random. If the house price
# stands in for missing neighbours, its gain grows more when the near lots go.
removals <- expand_grid(f = 1:40, radius = c(0, 1, 2, 5, 10), removal = c("Nearby lots", "Random lots"), k = c(0, 100)) %>%
  filter(radius > 0 | removal == "Nearby lots")
distance_errors <- bind_complete(parallel::mclapply(seq_len(nrow(removals)), function(i) {
  r <- removals[i, ]
  test <- which(lots$fold_buffer == r$f)
  rest <- setdiff(seq_len(nrow(lots)), test)
  near <- rest[nabor::knn(xy[test, , drop = FALSE], xy[rest, , drop = FALSE], k = 1)$nn.dists[, 1] < 1000 * r$radius]
  set.seed(500 + r$f)
  removed <- if (r$removal == "Nearby lots") near else sample(rest, length(near))
  train <- lots[setdiff(rest, removed), ]
  imap_dfr(versions[c("No house price", "Summer house price", "House price")], ~ tibble(r, left = nrow(train), version = .y, municipality = lots$municipality[test], row = test,
             error = abs(as.numeric(predict(fit_lots(.x, r$k, train), lots[test, ])) - lots$log_price[test])))
}, mc.cores = cores, mc.preschedule = FALSE))
write_table(distance_errors %>% group_by(k, radius, removal, version) %>% summarise(left = mean(left), mean_abs_log_error = mean(error), .groups = "drop"), "distance")
gains <- distance_errors %>% pivot_wider(names_from = version, values_from = error) %>% mutate(gain = `No house price` - `Summer house price`)
contrast <- gains %>% filter(radius > 0) %>% select(k, radius, removal, municipality, row, gain) %>% pivot_wider(names_from = removal, values_from = gain) %>%
  group_by(k, radius) %>% group_modify(function(d, key) {
    m <- d %>% group_by(municipality) %>% summarise(s = sum(`Nearby lots` - `Random lots`), n = n())
    set.seed(42)
    boot <- replicate(2000, { i <- sample(nrow(m), replace = TRUE); sum(m$s[i]) / sum(m$n[i]) })
    tibble(gain_nearby_removed = mean(d$`Nearby lots`), gain_random_removed = mean(d$`Random lots`), difference = sum(m$s) / sum(m$n),
           low = quantile(boot, 0.025), high = quantile(boot, 0.975))
  })
write_table(contrast, "distance_contrast")
print(as.data.frame(contrast), digits = 3)

# Elasticity of the lot price with respect to the two standard values
elasticity <- function(v) {
  m <- lm(reformulate(c(v, "log(lot_size)", "sales_date_numeric", "municipality_type"), "log_price"), lots)
  tibble(value = v, elasticity = coef(m)[[v]], standard_error = summary(m)$coefficients[v, 2], r_squared = summary(m)$r.squared)
}
write_table(bind_rows(elasticity("value_summer"), elasticity("value_house")), "elasticity")
print(as.data.frame(scores), digits = 4)
