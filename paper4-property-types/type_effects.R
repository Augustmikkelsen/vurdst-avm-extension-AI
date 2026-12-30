# ------------------------------------------------------------------------------
# Paper 4: do houses, apartments and summer houses share one location index, and
# do size and age matter alike?
#
#   Rscript paper4-property-types/type_effects.R
#
# Run build_types.R first. One additive model per type, in logs. Each model
# prices the same standard dwelling of its type at the addresses where the types
# meet: addresses of one type with at least five sales of the other type within
# 1 km. With one shared location index the two sets of values lie on a line.
#
# Estimation error alone lowers these correlations. Each model is therefore also
# fitted on two random halves of the addresses. The agreement between the halves
# shows how reliable a type's location values are, and the correlation between
# types is reported both as it is and corrected for that (Spearman's formula).
#
# Tables are written to output/paper4/real/effects/ (not tracked).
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
dir_out <- paper_output_dir(file.path("paper4", "real", "effects"))
write_table <- function(x, name) write.csv(x, file.path(dir_out, paste0(name, ".csv")), row.names = FALSE)
types <- readRDS(file.path(paper_output_dir(file.path("paper4", "data")), "types.rds"))

location_terms <- c("coast_distance", "lake_distance", "stream_distance", "road_distance", "highway_distance", "train_station_distance",
                    "railway_distance", "windturbine_distance", "ocean_view", "lake_view", "forest_size")
round_covariates <- function(data) {
  grid <- function(x, width) round(x / width) * width
  fine <- function(x) if (n_distinct(x) > 1000) grid(x, diff(range(x)) / 1000) else x
  data %>% mutate(across(c(coordinate_east, coordinate_north), ~ grid(.x, 500)), across(all_of(location_terms), fine), lot_size = grid(lot_size, 5))
}

standard <- list(House = tibble(living_space = 140, year_built = 1970, lot_size = 800, wall_type = "Brick", heating_type = "District heating", number_of_floors = 1),
                 Apartment = tibble(living_space = 80, year_built = 1970, lot_size = 0, wall_type = "Brick", heating_type = "District heating", number_of_floors = 4),
                 `Summer house` = tibble(living_space = 80, year_built = 1980, lot_size = 1200, wall_type = "Wood", heating_type = "Electric heating", number_of_floors = 1)) %>%
  # The rebuilding year 1970 stands for "not rebuilt" (see build_types.R), whatever the building year
  map(~ mutate(.x, year_rebuilt = 1970, number_of_bathrooms = 1, sales_date_numeric = 2020, roof_type = "Fiber cement"))

set.seed(1)
types <- types %>% mutate(address = paste(coordinate_east, coordinate_north)) %>%
  left_join(distinct(., address) %>% mutate(half = sample(rep(1:2, length.out = n()))), by = "address")

fit_type <- function(of_type, halves = 1:2) {
  data <- types %>% filter(type == of_type, half %in% halves) %>% droplevels()
  terms <- c("s(coordinate_east, coordinate_north, k = 800)", "s(sales_date_numeric, k = 10)", "s(living_space, k = 10)", "s(year_built, k = 10)",
             "s(year_rebuilt, k = 8)", sprintf("s(%s, k = 6)", location_terms), "number_of_bathrooms", "roof_type", "wall_type", "heating_type",
             if (of_type == "Apartment") "s(number_of_floors, k = 5)" else "s(lot_size, k = 10)")
  bam(reformulate(terms, "log(sales_price)"), data = round_covariates(data), discrete = 1e6, nthreads = 1, method = "fREML")
}
fits <- expand_grid(type = names(standard), part = c("both", "first", "second"))
fitted <- parallel::mclapply(seq_len(nrow(fits)), function(i) fit_type(fits$type[i], switch(fits$part[i], both = 1:2, first = 1, second = 2)),
                             mc.cores = 3, mc.preschedule = FALSE)
stopifnot(all(vapply(fitted, inherits, logical(1), "bam")))
part_models <- function(p) setNames(fitted[fits$part == p], fits$type[fits$part == p])
models <- part_models("both")
halves <- list(part_models("first"), part_models("second"))

# discrete = FALSE: a bam() model fitted with discrete covariates otherwise predicts on
# a coarse grid (about 100 x 100 points for the map), whatever the grid of the fit
# Effects of size and age within each type
value <- function(of_type, ...) {
  at <- types %>% filter(type == of_type) %>% slice(1) %>% select(coordinate_east, coordinate_north, all_of(location_terms))
  as.numeric(predict(models[[of_type]], bind_cols(at, mutate(standard[[of_type]], ...)), discrete = FALSE))
}
elasticity <- function(t, from, to) (value(t, living_space = to) - value(t, living_space = from)) / log(to / from)
write_table(map_dfr(names(standard), ~ tibble(type = .x, size_60_80 = elasticity(.x, 60, 80), size_80_110 = elasticity(.x, 80, 110),
                                              size_110_140 = elasticity(.x, 110, 140),
                                              year_1970_to_2010 = value(.x, year_built = 2010) - value(.x, year_built = 1970),
                                              coordinates_edf = sum(models[[.x]]$edf[grepl("coordinate_east", names(coef(models[[.x]])))]))), "effects")

# Location values of two types at the same addresses
log_value <- function(from, of_type, at) as.numeric(predict(from[[of_type]], bind_cols(at, standard[[of_type]]), discrete = FALSE))
compare <- function(a, b) {
  near <- function(from, to) {
    q <- as.matrix(from[c("coordinate_east", "coordinate_north")])
    knn(as.matrix(to[c("coordinate_east", "coordinate_north")]), q, k = 5)$nn.dists[, 5] < 1000
  }
  sales_a <- types %>% filter(type == a)
  sales_b <- types %>% filter(type == b)
  at <- bind_rows(sales_a[near(sales_a, sales_b), ], sales_b[near(sales_b, sales_a), ]) %>%
    distinct(coordinate_east, coordinate_north, .keep_all = TRUE) %>%
    select(municipality, municipality_type, coordinate_east, coordinate_north, all_of(location_terms))
  index <- at %>% select(municipality, municipality_type) %>%
    mutate(x = log_value(models, a, at), y = log_value(models, b, at),
           x1 = log_value(halves[[1]], a, at), x2 = log_value(halves[[2]], a, at),
           y1 = log_value(halves[[1]], b, at), y2 = log_value(halves[[2]], b, at))
  line <- function(d) {
    p <- prcomp(d[c("x", "y")])$rotation[, 1]
    # Agreement of two halves, scaled up to the full sample
    full <- function(r) 2 * r / (1 + r)
    reliability_a <- full(cor(d$x1, d$x2))
    reliability_b <- full(cor(d$y1, d$y2))
    tibble(addresses = nrow(d), correlation = cor(d$x, d$y), reliability_a, reliability_b,
           corrected = correlation / sqrt(reliability_a * reliability_b), slope_symmetric = unname(p[2] / p[1]), residual_sd = sd(resid(lm(y ~ x, d))))
  }
  bind_rows(line(index) %>% mutate(level = "All", .before = 1),
            index %>% group_by(municipality) %>% mutate(across(c(x, y, x1, x2, y1, y2), ~ .x - mean(.x))) %>% ungroup() %>% line() %>% mutate(level = "Within municipalities", .before = 1),
            index %>% group_by(level = municipality_type) %>% filter(n() >= 500) %>% group_modify(~ line(.x)) %>% ungroup()) %>%
    mutate(pair = paste(a, "and", tolower(b)), .before = 1)
}
result <- bind_rows(compare("House", "Apartment"), compare("House", "Summer house"))
write_table(result, "location_index")
print(as.data.frame(result), digits = 3)
print(read.csv(file.path(dir_out, "effects.csv")), digits = 3)
saveRDS(models, file.path(dir_out, "models.rds"))
