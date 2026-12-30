# ------------------------------------------------------------------------------
# Paper 4: definitions shared by type_transfer.R and one_big_model.R
#
# Reads target_name, quick and cores from the calling script. Creates `sales`
# with the target type marked and folds by property and by municipality, the
# lists of variables, score() and run_parallel().
# ------------------------------------------------------------------------------

source(here::here("R", "paths.R"))
dir_out <- paper_output_dir(file.path("paper4", if (quick) paste0(target_name, "_quick") else target_name))
N <- 4

dataset <- load_model_dataset()
source(here::here("R", "preprocess.R"))
rm(dataset)

log_step <- function(...) message(format(Sys.time(), "[%H:%M:%S] "), ...)
write_table <- function(x, name) write.csv(x, file.path(dir_out, paste0(name, ".csv")), row.names = FALSE)

# ------------------------------------------------------------------------------
# Data
# ------------------------------------------------------------------------------

targets <- list(
  semi_detached = function(d) d$house_type == "Semi-detached",
  coastal_small = function(d) d$house_type == "Detached" & d$living_space <= 90 & d$coast_distance < 1500 &
    !d$municipality_type %in% c("Capital", "Large city"),
  urban_small = function(d) d$living_space <= 90 & d$lot_size <= 400 & d$municipality_type %in% c("Capital", "Large city"))
stopifnot(target_name %in% names(targets))

# The type indicator is an ordered factor: mgcv then reads by = target as the
# deviation of the target type from the source type.
prepare_sales <- function(data) {
  data %>%
    mutate(target = ordered(if_else(targets[[target_name]](data), "target", "source"), levels = c("source", "target")),
           log_price = log(sales_price),
           row = row_number())
}

sales <- prepare_sales(dataset_property_sales)
if (quick) {
  set.seed(1)
  sales <- sales %>% slice_sample(n = 30000) %>% mutate(row = row_number())
}

# Folds by property, so that repeated sales of a house stay together
set.seed(123)
property_folds <- sales %>% distinct(id) %>% mutate(fold = sample(rep(seq_len(N), length.out = n())))
municipality_folds <- sales %>% distinct(municipality) %>% mutate(municipality_fold = sample(rep(seq_len(N), length.out = n())))
sales <- sales %>% left_join(property_folds, by = "id") %>% left_join(municipality_folds, by = "municipality")

location_terms <- c("coast_distance", "lake_distance", "stream_distance", "road_distance", "highway_distance",
                    "train_station_distance", "railway_distance", "windturbine_distance", "ocean_view",
                    "lake_view", "forest_size")
structure_terms <- c("year_built", "year_rebuilt", "living_space", "lot_size")
factor_terms <- c("roof_type", "wall_type", "heating_type")

score <- function(log_price, log_prediction) {
  e <- log_prediction - log_price
  ratio <- exp(e)
  tibble(tested = length(e), within_20 = 100 * mean(abs(ratio - 1) <= 0.2), mean_abs_log_error = mean(abs(e)),
         median_ratio = median(ratio), cod = 100 * mean(abs(ratio - median(ratio))) / median(ratio),
         slope = unname(coef(lm(log_price ~ log_prediction))[2]))
}

# Independent fits, run side by side
run_parallel <- function(x, f) {
  out <- parallel::mclapply(x, f, mc.cores = cores, mc.preschedule = FALSE)
  # A worker killed for lack of memory returns NULL, which bind_rows() would drop silently
  failed <- vapply(out, function(r) is.null(r) || inherits(r, "try-error"), logical(1))
  if (any(failed)) stop("A run failed: ", format(out[failed][[1]]))
  bind_rows(out)
}

