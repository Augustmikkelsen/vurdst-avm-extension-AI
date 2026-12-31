# ------------------------------------------------------------------------------
# Paper 4: one explainable model for places with and without sales of the type
#
#   Rscript paper4-property-types/nearby_correction.R [--target="Apartment"] [--cores=4] [--quick]
#
# Run build_types.R first. The target is Apartment or Summer house. The model has
# two steps. An additive model without a map gives the price from size, age, date,
# materials and distances. The errors at the nearest known sales of the type are
# then averaged by kriging and added. The correction fades to zero where the
# nearest sales are far away. Two versions are compared, which differ in one term:
#
#   Own sales      nothing is taken from houses
#   House price    a smooth function of the price of a standard house at the
#                  address is added to the additive model
#
# They are tested as the boosted trees are in real_types.R (few or many sales known,
# none in the municipality), local_sales.R (0 to 250 local sales) and
# nearby_removed.R (nearby sales removed), on the same test sales as the last two.
#
# The errors are assumed to have a common part that fades over kilometres, one that
# fades over a hundred metres or so, and a part of their own. Ranges and sizes are
# chosen on a quarter of the addresses used for estimation, all sales known.
#
# Tables are written to output/paper4/real/<target>/ (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))
suppressPackageStartupMessages(library(mgcv))
cores <- as.integer(sub("--cores=", "", c(grep("^--cores=", args, value = TRUE), "--cores=4")[1]))
stopifnot(target_name %in% c("Apartment", "Summer house"))

location_terms <- c("coast_distance", "lake_distance", "stream_distance", "road_distance", "highway_distance", "train_station_distance",
                    "railway_distance", "windturbine_distance", "ocean_view", "lake_view", "forest_size")
grid <- function(x, width) round(x / width) * width
fine <- function(x) if (n_distinct(x) > 1000) grid(x, diff(range(x)) / 1000) else x
xy <- as.matrix(sales[c("coordinate_east", "coordinate_north")])
data <- sales %>% mutate(across(c(coordinate_east, coordinate_north), ~ grid(.x, 500)), across(all_of(location_terms), fine), lot_size = grid(lot_size, 5))
levels_of <- function(rows, v) n_distinct(data[[v]][rows])
smooths <- function(rows, v, k) {
  n <- map_int(v, ~ levels_of(rows, .x))
  c(sprintf("s(%s, k = %d)", v[n > k], k), v[n > 1 & n <= k])
}
fit <- function(terms, rows) bam(reformulate(terms, "log_price"), data = data[rows, ], discrete = 1e6, method = "fREML")
# A factor level that a small sample lacks is given the commonest level
log_value <- function(model, at) {
  for (v in names(model$xlevels)) {
    unseen <- !as.character(at[[v]]) %in% model$xlevels[[v]]
    if (any(unseen)) at[[v]] <- replace(as.character(at[[v]]), unseen, names(which.max(table(model$model[[v]]))))
  }
  as.numeric(predict(model, at, discrete = FALSE, block.size = 5000))
}

# Price of a standard house at every address of the target type
log_step("House model")
house_rows <- which(sales$type == "House")
house_model <- fit(c("s(coordinate_east, coordinate_north, k = 600)", smooths(house_rows, c("sales_date_numeric", "living_space", "year_built", "year_rebuilt", "lot_size"), 10),
                     smooths(house_rows, location_terms, 6), "number_of_bathrooms", "roof_type", "wall_type", "heating_type"), house_rows)
places <- data[target_rows, ] %>% distinct(address, .keep_all = TRUE) %>% select(address, coordinate_east, coordinate_north, all_of(location_terms))
places$house_value <- log_value(house_model, mutate(places, living_space = 140, year_built = 1970, year_rebuilt = 1970, lot_size = 800, number_of_bathrooms = 1,
                                                    sales_date_numeric = 2020, roof_type = "Fiber cement", wall_type = "Brick", heating_type = "District heating"))
data$house_value <- places$house_value[match(data$address, places$address)]
rm(house_model)

additive <- function(rows, house) {
  small <- length(rows) < 2000
  fit(c(smooths(rows, c("sales_date_numeric", "living_space", "year_built", "year_rebuilt", if (target_name == "Apartment") "number_of_floors" else "lot_size"), if (small) 5 else 10),
        smooths(rows, if (small) c("coast_distance", "train_station_distance") else location_terms, if (small) 4 else 6),
        "number_of_bathrooms", keep(c("roof_type", "wall_type", "heating_type"), ~ levels_of(rows, .x) > 1), if (house) "s(house_value, k = 5)"), rows)
}
# Kriging of the errors at the 40 nearest known sales. size and range are those of
# the two parts, relative to the variance of the part of its own
krige <- function(train, error, test, p) {
  at <- !duplicated(sales$address[test])
  to <- xy[test[at], , drop = FALSE]
  near <- nabor::knn(xy[train, ], to, k = min(40, length(train)))
  covariance <- function(d) p$far_size * exp(-d / p$far) + p$near_size * exp(-d / p$near)
  correction <- vapply(seq_len(nrow(to)), function(i) {
    if (near$nn.dists[i, 1] > 8 * p$far) return(0)
    j <- train[near$nn.idx[i, ]]
    S <- covariance(as.matrix(dist(xy[j, , drop = FALSE])))
    diag(S) <- diag(S) + 1
    sum(covariance(near$nn.dists[i, ]) * solve(S, error[near$nn.idx[i, ]]))
  }, numeric(1))
  correction[match(sales$address[test], sales$address[test[at]])]
}
parameters <- expand_grid(far = c(1000, 3000, 8000, 20000), near = c(100, 300), far_size = c(0.3, 1, 3), near_size = c(0.3, 1))
versions <- c(`Own sales` = FALSE, `House price` = TRUE)
chosen <- list()
value <- function(train, test, ...) {
  imap_dfr(versions, function(house, name) {
    model <- additive(train, house)
    base <- log_value(model, data[test, ])
    error <- y[train] - log_value(model, data[train, ])
    tibble(..., version = name, row = test, log_price = y[test], `No correction` = base, Correction = base + krige(train, error, test, chosen[[name]]))
  }) %>% pivot_longer(c(`No correction`, Correction), names_to = "step", values_to = "log_prediction")
}
run_parallel <- function(x, f) {
  out <- parallel::mclapply(x, f, mc.cores = cores, mc.preschedule = FALSE)
  # A worker killed for lack of memory returns NULL, which bind_rows() would drop silently
  failed <- !vapply(out, is.data.frame, logical(1))
  if (any(failed)) stop("A run failed: ", format(out[failed][[1]]))
  bind_rows(out)
}

# The ranges and sizes of the correction, chosen on address fold 2
test_rows <- target_rows[sales$fold[target_rows] == 1]
train_rows <- target_rows[sales$fold[target_rows] != 1]
inner <- train_rows[sales$fold[train_rows] != 2]
set.seed(1)
held <- train_rows[sales$fold[train_rows] == 2]
held <- sample(held, min(4000, length(held)))
tuning <- imap_dfr(versions, function(house, name) {
  model <- additive(inner, house)
  error <- y[inner] - log_value(model, data[inner, ])
  base <- log_value(model, data[held, ])
  run_parallel(seq_len(nrow(parameters)), function(i) parameters[i, ] %>% mutate(version = name, mean_error = mean(abs(y[held] - base - krige(inner, error, held, parameters[i, ])))))
})
for (v in names(versions)) chosen[[v]] <- tuning %>% filter(version == v) %>% slice_min(mean_error, n = 1, with_ties = FALSE)
write_table(tuning %>% arrange(version, mean_error), "nearby_correction_tuning")
print(bind_rows(chosen))

# 1. Few or many sales in the country (the draws of real_types.R)
sizes <- if (quick) 1000 else c(200, 1000, 5000, 20000)
sizes <- c(sizes[sizes < 0.9 * length(train_rows)], length(train_rows))
number <- run_parallel(rev(sizes), function(known) {
  map_dfr(seq_len(if (known <= 5000 && !quick) 2 else 1), function(draw) {
    set.seed(1000 + draw)
    value(sample(train_rows, known), test_rows, design = "Number", radius = NA, removal = NA, known = known)
  })
})
log_step("Number of sales done")

# 2. None in the municipality (the splits of real_types.R)
municipalities <- unique(as.character(sales$municipality))
split_folds <- function(split) {
  set.seed(200 + split)
  setNames(sample(rep(seq_len(N), length.out = length(municipalities))), municipalities)[as.character(sales$municipality)]
}
jobs <- expand_grid(split = seq_len(if (quick) 1 else 5), f = seq_len(if (quick) 1 else N))
none <- run_parallel(seq_len(nrow(jobs)), function(i) {
  here <- split_folds(jobs$split[i])[target_rows] == jobs$f[i]
  value(target_rows[!here], target_rows[here], design = "Municipalities", radius = NA, removal = NA, known = 0)
})
log_step("Municipalities done")

# 3. 0 to 250 local sales (the splits and draws of local_sales.R)
is_target <- sales$type == target_name
jobs <- expand_grid(split = if (quick) 1 else 1:2, f = seq_len(if (quick) 1 else N), local = if (quick) 25 else c(0, 10, 25, 50, 100, 250))
local <- run_parallel(seq_len(nrow(jobs)), function(i) {
  j <- jobs[i, ]
  in_test_part <- sales$fold == j$split
  here <- split_folds(j$split) == j$f
  order_in_municipality <- ave(runif(nrow(sales)), sales$municipality, is_target & !in_test_part, FUN = rank)
  train <- which(is_target & !in_test_part & (!here | order_in_municipality <= j$local))
  value(train, which(is_target & here & in_test_part), design = "Local sales", radius = NA, removal = NA, known = j$local)
})
log_step("Local sales done")

# 4. Nearby sales removed (the areas and draws of nearby_removed.R)
set.seed(1)
tested <- sales[target_rows, ] %>% distinct(address, coordinate_east, coordinate_north)
tested$area <- suppressWarnings(kmeans(tested[c("coordinate_east", "coordinate_north")], 200, iter.max = 50))$cluster
area_set <- sample(rep(seq_len(10), length.out = 200))
tested <- tested %>% group_by(area) %>% slice_sample(n = 25) %>% ungroup() %>% mutate(set = area_set[area])
jobs <- expand_grid(set = seq_len(if (quick) 1 else 10), radius = if (quick) c(0, 5) else c(0, 0.5, 1, 2, 5), removal = c("Nearby", "Random")) %>% filter(radius > 0 | removal == "Nearby")
distance <- run_parallel(seq_len(nrow(jobs)), function(i) {
  j <- jobs[i, ]
  here <- tested %>% filter(set == j$set)
  test <- target_rows[sales$address[target_rows] %in% here$address]
  rest <- setdiff(target_rows, test)
  near <- nabor::knn(as.matrix(here[c("coordinate_east", "coordinate_north")]), xy[rest, ], k = 1)$nn.dists[, 1] < 1000 * j$radius
  set.seed(500 + j$set)
  value(if (j$removal == "Nearby") rest[!near] else sample(rest, sum(!near)), test, design = "Distance", radius = j$radius, removal = j$removal, known = NA)
})

all <- bind_rows(number, none, local, distance)
saveRDS(all, file.path(dir_out, "nearby_correction.rds"))
key <- c("design", "known", "radius", "removal")
write_table(all %>% group_by(across(all_of(key)), version, step) %>% reframe(score(log_price, log_prediction)), "nearby_correction")
# What the house price adds to the model with the correction
write_table(all %>% filter(step == "Correction") %>% mutate(model = version) %>% group_by(across(all_of(key))) %>%
              group_modify(~ gain(.x, new = "House price", base = "Own sales")) %>% ungroup(), "nearby_correction_gain")
log_step("Done. Tables are in ", dir_out)
