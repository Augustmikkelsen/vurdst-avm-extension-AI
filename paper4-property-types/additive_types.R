# ------------------------------------------------------------------------------
# Paper 4: borrowing location values in an additive model
#
#   Rscript paper4-property-types/additive_types.R [--target="Apartment"] [--cores=2] [--splits=5] [--fine-only] [--quick]
#
# Run build_types.R first. The target is Apartment or Summer house. Every model
# is additive in logs, as in Papers 1 and 2:
#
#   Own model             the target type alone, location from its own sales
#   Own, no map           the same without a location surface: distances and views only
#   Own, house values     the own model with the location value of houses (what a
#                         standard house would cost there) as one more term
#   House values only     the own model without a map but with that term
#   Own, coarse map       the own model with a map of only 50 basis functions
#   House values, coarse map   the same with the location value of houses added
#   Joint, common map     houses and the target together: one location surface,
#                         size and age effects of their own
#   Joint, own departures the same with a second surface for how the target type
#                         departs from the common one, shrunk towards zero
#
# They are compared with few or many sales of the target type known, and with none
# in the municipality, over several ways of dividing the municipalities. Test sales are never at an address used for training.
#
# Last, with all sales known: how close does an additive model of the type alone get
# to boosted trees with a finer map, effects that differ between kinds of
# municipality, and the average residual of nearby sales added?
#
# Tables are written to output/paper4/real/<target>/ (not tracked).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(mgcv)
  library(nabor)
})

source(here::here("R", "paths.R"))
args <- commandArgs(trailingOnly = TRUE)
option <- function(name, default) sub(paste0("--", name, "="), "", c(grep(paste0("^--", name, "="), args, value = TRUE), default)[1])
quick <- "--quick" %in% args
cores <- as.integer(option("cores", "2"))
splits <- as.integer(option("splits", "5"))
target_name <- option("target", "Apartment")
stopifnot(target_name %in% c("Apartment", "Summer house"))
dir_out <- paper_output_dir(file.path("paper4", if (quick) "real_quick" else "real", gsub(" ", "_", tolower(target_name))))
log_step <- function(...) message(format(Sys.time(), "[%H:%M:%S] "), ...)
write_table <- function(x, name) write.csv(x, file.path(dir_out, paste0(name, ".csv")), row.names = FALSE)
N <- 4
k_map <- if (quick) 100 else 600

location_terms <- c("coast_distance", "lake_distance", "stream_distance", "road_distance", "highway_distance", "train_station_distance",
                    "railway_distance", "windturbine_distance", "ocean_view", "lake_view", "forest_size")
grid <- function(x, width) round(x / width) * width
fine <- function(x) if (n_distinct(x) > 1000) grid(x, diff(range(x)) / 1000) else x

# The folds are those of real_types.R. bam's own rounding is too coarse for a
# national map (see type_transfer.R), so the covariates are rounded here.
sales <- readRDS(file.path(paper_output_dir(file.path("paper4", "data")), "types.rds"))
if (quick) {
  set.seed(1)
  sales <- slice_sample(sales, n = 40000)
}
sales <- sales %>% mutate(row = row_number(), east = coordinate_east, north = coordinate_north, log_price = log(sales_price), address = paste(coordinate_east, coordinate_north))
set.seed(123)
sales <- sales %>%
  left_join(sales %>% distinct(address) %>% mutate(fold = sample(rep(seq_len(N), length.out = n()))), by = "address") %>%
  filter(type %in% c("House", target_name)) %>%
  mutate(across(c(coordinate_east, coordinate_north), ~ grid(.x, 500)), across(all_of(location_terms), fine), lot_size = grid(lot_size, 5),
         target = as.numeric(type == target_name), type = factor(if_else(target == 1, "target", "house"), levels = c("house", "target")))

map_term <- function(k, extra = "") sprintf("s(coordinate_east, coordinate_north, k = %d%s)", k, extra)
levels_of <- function(data, v) n_distinct(data[[v]])
smooths <- function(data, v, k, by = "") {
  n <- map_int(v, ~ levels_of(data, .x))
  c(sprintf("s(%s, k = %d%s)", v[n > k], k, by), v[n > 1 & n <= k])
}
size_term <- if (target_name == "Apartment") "number_of_floors" else "lot_size"
structure_terms <- c("living_space", "year_built", "year_rebuilt")
factors <- c("roof_type", "wall_type", "heating_type")
fit <- function(terms, data) bam(reformulate(terms, "log_price"), data = data, discrete = 1e6, method = "fREML")

# discrete = FALSE: a bam() model fitted with discrete covariates otherwise predicts on
# a coarse grid (about 100 x 100 points for the map), whatever the grid of the fit
# A factor level that a small sample lacks is given the commonest level
log_value <- function(model, data) {
  for (v in names(model$xlevels)) {
    unseen <- !as.character(data[[v]]) %in% model$xlevels[[v]]
    if (any(unseen)) data[[v]] <- replace(as.character(data[[v]]), unseen, names(which.max(table(model$model[[v]]))))
  }
  as.numeric(predict(model, data, discrete = FALSE))
}

own_terms <- function(data, map = TRUE, k_most = k_map) {
  small <- nrow(data) < 2000
  c(smooths(data, c("sales_date_numeric", structure_terms, size_term), if (small) 5 else 10),
    smooths(data, if (small) c("coast_distance", "train_station_distance") else location_terms, if (small) 4 else 6),
    "number_of_bathrooms", keep(factors, ~ levels_of(data, .x) > 1),
    if (map) map_term(min(k_most, max(20, floor(nrow(data) / if (small) 6 else 20)))))
}
house_terms <- c(map_term(k_map), smooths(sales, c("sales_date_numeric", structure_terms), 10), "s(lot_size, k = 10)",
                 smooths(sales, location_terms, 6), "number_of_bathrooms", factors)
# Size, age, date and materials have effects of their own in each type
joint_terms <- c("type", map_term(k_map), smooths(sales, location_terms, 6), sprintf("s(%s, k = 10, by = type)", c("sales_date_numeric", structure_terms)),
                 "s(lot_size, k = 10, by = type)", if (size_term == "number_of_floors") "s(number_of_floors, k = 5, by = target)",
                 "number_of_bathrooms:type", paste0(factors, ":type"))
if (target_name == "Apartment") joint_terms <- setdiff(c(joint_terms, "s(lot_size, k = 10)"), "s(lot_size, k = 10, by = type)")

houses <- sales %>% filter(target == 0)
all_target <- sales %>% filter(target == 1)

# What a standard house would cost at each target address
standard <- tibble(living_space = 140, year_built = 1970, year_rebuilt = 1970, lot_size = 800, number_of_bathrooms = 1, sales_date_numeric = 2020,
                   roof_type = "Fiber cement", wall_type = "Brick", heating_type = "District heating")
house_value <- function(train) {
  at <- all_target %>% distinct(address, .keep_all = TRUE) %>% select(address, coordinate_east, coordinate_north, all_of(location_terms))
  at %>% transmute(address, house_value = log_value(fit(house_terms, train), bind_cols(at, standard)))
}
compare <- function(train, test) {
  joint <- bind_rows(houses, train)
  k_own <- min(300, max(20, floor(nrow(train) / 15)))
  borrowed <- "s(house_value, k = 5)"
  coarse <- own_terms(train, k_most = 50)
  tibble(row = test$row, municipality = test$municipality, log_price = test$log_price,
         `Own model` = log_value(fit(own_terms(train), train), test),
         `Own, no map` = log_value(fit(own_terms(train, map = FALSE), train), test),
         `Own, house values` = log_value(fit(c(own_terms(train), borrowed), train), test),
         `House values only` = log_value(fit(c(own_terms(train, map = FALSE), borrowed), train), test),
         `Own, coarse map` = log_value(fit(coarse, train), test),
         `House values, coarse map` = log_value(fit(c(coarse, borrowed), train), test),
         `Joint, common map` = log_value(fit(joint_terms, joint), test),
         `Joint, own departures` = log_value(fit(c(joint_terms, map_term(k_own, ", bs = \"ts\", by = target")), joint), test)) %>%
    pivot_longer(-c(row, municipality, log_price), names_to = "model", values_to = "log_prediction")
}
score <- function(log_price, log_prediction) {
  ratio <- exp(log_prediction - log_price)
  tibble(tested = length(ratio), within_20 = 100 * mean(abs(ratio - 1) <= 0.2), mean_abs_log_error = mean(abs(log(ratio))),
         median_ratio = median(ratio), cod = 100 * mean(abs(ratio - median(ratio))) / median(ratio))
}
# Gain over the own model, with an interval from resampling whole municipalities
gains <- function(predictions) {
  hits <- predictions %>% mutate(hit = 100 * (abs(exp(log_prediction - log_price) - 1) <= 0.2)) %>%
    group_by(municipality, model) %>% summarise(hits = sum(hit), n = n(), .groups = "drop") %>% pivot_wider(names_from = model, values_from = hits)
  set.seed(42)
  draws <- replicate(2000, sample(nrow(hits), replace = TRUE))
  map_dfr(setdiff(unique(predictions$model), "Own model"), function(m) {
    d <- hits[[m]] - hits[["Own model"]]
    b <- apply(draws, 2, function(i) sum(d[i]) / sum(hits$n[i]))
    tibble(model = m, gain = sum(d) / sum(hits$n), low = quantile(b, 0.025), high = quantile(b, 0.975))
  })
}
run_parallel <- function(x, f) {
  out <- parallel::mclapply(x, f, mc.cores = cores, mc.preschedule = FALSE)
  failed <- !vapply(out, is.data.frame, logical(1))
  if (any(failed)) stop("A run failed: ", format(out[failed][[1]]))
  bind_rows(out)
}

train <- all_target %>% filter(fold != 1)
test <- all_target %>% filter(fold == 1)

if (!"--fine-only" %in% args) {
  log_step("House model on ", nrow(houses), " sales")
  values <- house_value(houses)
  train <- train %>% left_join(values, by = "address")
  test <- test %>% left_join(values, by = "address")
  all_target <- all_target %>% left_join(values, by = "address")
  sizes <- if (quick) 1000 else c(200, 1000, 5000, 20000)
  sizes <- c(sizes[sizes < 0.9 * nrow(train)], nrow(train))
  # Which municipalities are held out together matters, so the split is repeated
  municipalities <- unique(as.character(all_target$municipality))
  folds_of <- function(split) {
    set.seed(200 + split)
    setNames(sample(rep(seq_len(N), length.out = length(municipalities))), municipalities)[as.character(all_target$municipality)]
  }
  municipality_folds <- map(seq_len(if (quick) 1 else splits), folds_of)
  jobs <- c(map(sizes, ~ list(known = .x)), if (quick) list(list(split = 1, fold = 1)) else
    unlist(map(seq_len(splits), function(s) map(seq_len(N), ~ list(split = s, fold = .x))), recursive = FALSE))
  predictions <- run_parallel(rev(jobs), function(job) {
    if (is.null(job$known)) {
      log_step("Split ", job$split, ", municipality fold ", job$fold)
      here <- municipality_folds[[job$split]] == job$fold
      return(compare(all_target[!here, ], all_target[here, ]) %>% mutate(known = 0, split = job$split))
    }
    log_step("Target sales known: ", job$known)
    set.seed(1001)
    compare(slice_sample(train, n = job$known), test) %>% mutate(known = job$known, split = 1)
  })
  # known = 0 marks the test with none in the municipality
  write_table(predictions %>% group_by(known, model) %>% reframe(score(log_price, log_prediction)), "additive")
  write_table(predictions %>% filter(known == 0) %>% group_by(split, model) %>% reframe(score(log_price, log_prediction)), "additive_by_split")
  write_table(predictions %>% group_by(known) %>% group_modify(~ gains(.x)) %>% ungroup(), "additive_gain")
}

# A finer map, effects by kind of municipality, and nearby sales. The number of
# neighbours and the distance over which their weight falls are chosen on fold 2.
fine_terms <- function(data) {
  by_place <- if (target_name == "Apartment") c("municipality_type", sprintf("s(%s, by = municipality_type, k = 8)", c("sales_date_numeric", "living_space", "year_built")))
  c(own_terms(data, map = FALSE), map_term(if (quick) 200 else 1500), by_place)
}
nearby <- function(model, from, to, neighbours, distance) {
  at <- function(data) as.matrix(data[c("east", "north")])
  near <- knn(at(from), at(to), neighbours)
  weight <- exp(-near$nn.dists / distance)
  residual <- from$log_price - log_value(model, from)
  rowSums(matrix(residual[near$nn.idx], nrow(to)) * weight) / (rowSums(weight) + 1)
}
log_step("Finer map and nearby sales")
inner <- fit(fine_terms(filter(train, fold != 2)), filter(train, fold != 2))
tuning <- expand_grid(neighbours = c(5, 15, 40), distance = c(50, 200, 500)) %>%
  mutate(error = map2_dbl(neighbours, distance, function(k, h) {
    held <- filter(train, fold == 2)
    mean(abs(held$log_price - log_value(inner, held) - nearby(inner, filter(train, fold != 2), held, k, h)))
  }))
best <- slice_min(tuning, error, n = 1, with_ties = FALSE)
final <- fit(fine_terms(train), train)
fine_value <- log_value(final, test)
write_table(bind_rows(score(test$log_price, fine_value) %>% mutate(model = "Finer map", .before = 1),
                      score(test$log_price, fine_value + nearby(final, train, test, best$neighbours, best$distance)) %>%
                        mutate(model = "Finer map and nearby sales", neighbours = best$neighbours, distance = best$distance, .before = 1)), "additive_fine")
log_step("Done. Tables are in ", dir_out)
