# ------------------------------------------------------------------------------
# Paper 4: where do the location values of the property types differ?
#
#   Rscript paper4-property-types/location_maps.R
#
# Run type_effects.R first. The standard dwelling of each type is priced at the
# addresses where two types meet (at least five sales of the other type within
# 1 km). The table holds averages over squares of 2 km with at least five such
# addresses: the difference in log price between the two types, less its average
# over the country. Written to output/paper4/real/effects/location_map.csv (not tracked).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(purrr)
  library(mgcv)
  library(nabor)
})

source(here::here("R", "paths.R"))
dir_out <- paper_output_dir(file.path("paper4", "real", "effects"))
types <- readRDS(file.path(paper_output_dir(file.path("paper4", "data")), "types.rds"))
# Prediction does not need the data and the matrices kept with each model
models <- readRDS(file.path(dir_out, "models.rds")) %>%
  map(function(m) { m[c("model", "fitted.values", "linear.predictors", "residuals", "weights", "prior.weights", "wt", "y", "offset", "R", "Ve", "Vc")] <- NULL; m })
invisible(gc())
location_terms <- c("coast_distance", "lake_distance", "stream_distance", "road_distance", "highway_distance", "train_station_distance",
                    "railway_distance", "windturbine_distance", "ocean_view", "lake_view", "forest_size")
# The same standard dwellings as in type_effects.R
standard <- list(House = tibble(living_space = 140, year_built = 1970, lot_size = 800, wall_type = "Brick", heating_type = "District heating", number_of_floors = 1),
                 Apartment = tibble(living_space = 80, year_built = 1970, lot_size = 0, wall_type = "Brick", heating_type = "District heating", number_of_floors = 4),
                 `Summer house` = tibble(living_space = 80, year_built = 1980, lot_size = 1200, wall_type = "Wood", heating_type = "Electric heating", number_of_floors = 1)) %>%
  map(~ mutate(.x, year_rebuilt = 1970, number_of_bathrooms = 1, sales_date_numeric = 2020, roof_type = "Fiber cement"))
log_value <- function(of_type, at) as.numeric(predict(models[[of_type]], bind_cols(at, standard[[of_type]]), discrete = FALSE, block.size = 5000))

near <- function(from, to) {
  xy <- c("coordinate_east", "coordinate_north")
  knn(as.matrix(to[xy]), as.matrix(from[xy]), k = 5)$nn.dists[, 5] < 1000
}
meeting <- function(other) {
  a <- types %>% filter(type == "House")
  b <- types %>% filter(type == other)
  at <- bind_rows(a[near(a, b), ], b[near(b, a), ]) %>% distinct(coordinate_east, coordinate_north, .keep_all = TRUE) %>%
    select(municipality, municipality_type, coordinate_east, coordinate_north, all_of(location_terms))
  at %>% mutate(house = log_value("House", at), value = log_value(other, at), difference = value - house - mean(value - house),
                # Departure from the line that links the two types
                departure = resid(lm(value ~ house))) %>%
    group_by(east = 2000 * floor(coordinate_east / 2000) + 1000, north = 2000 * floor(coordinate_north / 2000) + 1000) %>%
    summarise(municipality = names(which.max(table(as.character(municipality)))), addresses = n(), across(c(house, value, difference, departure), mean), .groups = "drop") %>%
    filter(addresses >= 5) %>% mutate(type = other, .before = 1)
}
map <- map_dfr(c("Apartment", "Summer house"), meeting)
write.csv(map, file.path(dir_out, "location_map.csv"), row.names = FALSE)
map %>% group_by(type) %>% summarise(squares = n(), p10 = quantile(difference, 0.1), p90 = quantile(difference, 0.9), departure_p10 = quantile(departure, 0.1), departure_p90 = quantile(departure, 0.9)) %>% print()

# How the location values of the other types rise with those of houses, in all
# squares and in the half where houses are cheaper and dearer. Municipalities are
# resampled for the intervals.
slopes <- function(d) {
  slope <- function(d) coef(lm(value ~ house, d, weights = addresses))[["house"]]
  places <- split(d, d$municipality)
  set.seed(42)
  b <- replicate(1000, slope(bind_rows(places[sample(length(places), replace = TRUE)])))
  tibble(squares = nrow(d), slope = slope(d), low = quantile(b, 0.025), high = quantile(b, 0.975))
}
split_at <- map %>% group_by(type) %>% mutate(half = if_else(house < median(house), "Cheaper half", "Dearer half")) %>% ungroup()
write.csv(bind_rows(map %>% group_by(type) %>% group_modify(~ slopes(.x)) %>% mutate(half = "All"), split_at %>% group_by(type, half) %>% group_modify(~ slopes(.x))),
          file.path(dir_out, "location_slopes.csv"), row.names = FALSE)
