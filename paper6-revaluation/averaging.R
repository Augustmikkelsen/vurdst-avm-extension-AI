# ------------------------------------------------------------------------------
# Paper VI, first experiment: fresh, indexed or averaged house values
#
# For each valuation round Y, additive models are fitted to
#   old   sales in the three years [Y - 6, Y - 3)
#   new   sales in the three years [Y - 3, Y)
#   both  sales in all six years
# and compared on sales in year Y of houses that no model has seen. The old value
# is moved forward with a municipal index. "Average" is the mean, on the log
# scale, of the indexed old value and the new value.
#
# Usage, from the repository root:
#   Rscript paper6-revaluation/averaging.R                # all types, 4 workers
#   Rscript paper6-revaluation/averaging.R Capital        # one municipality type
#   AVM_WORKERS=2 Rscript paper6-revaluation/averaging.R
#
# Output (not tracked): output/paper6/averaging_{sales,accuracy}.csv
#
# The house model is a simplified version of Paper I's: fewer location terms, a
# smaller basis and discrete fitting. Replace `house_formula` and `fit_house()`
# to test other models.
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(mgcv)
})
source(here::here("R", "paths.R"))

rounds   <- 2020:2023
workers  <- as.integer(Sys.getenv("AVM_WORKERS", "4"))
shrink_n <- 20    # weight of the type-level index, in number of sales
moved_by <- 0.05  # a home "moves" when its relative log change exceeds this

house_formula <- log_price ~
  s(year, k = 6) +
  s(coordinate_east, coordinate_north, k = 250) +
  s(log(living_space), k = 8) +
  s(log(lot_size), k = 8) +
  s(year_built, k = 10) +
  s(year_rebuilt, k = 8) +
  s(coast_distance, k = 6) +
  number_of_bathrooms + house_type + roof_type

# ---- Data --------------------------------------------------------------------

prepare_sales <- function(data) {
  sales <- data |>
    filter(type == "Property sale") |>
    mutate(
      sales_date = as.Date(sales_date),
      year = as.integer(format(sales_date, "%Y")) +
        (as.integer(format(sales_date, "%j")) - 0.5) / 365.25,
      log_price = log(sales_price),
      # A missing distance means that the feature is far away
      coast_distance = coalesce(as.numeric(coast_distance), 5000),
      year_rebuilt = pmax(coalesce(year_rebuilt, year_built), year_built),
      number_of_bathrooms = coalesce(as.numeric(number_of_bathrooms), 1),
      lot_size = pmax(lot_size, 50)
    ) |>
    select(id, municipality, municipality_type, year, log_price, living_space,
           lot_size, year_built, year_rebuilt, coast_distance, roof_type,
           number_of_bathrooms, house_type, coordinate_east, coordinate_north)
  stopifnot(!anyNA(sales[setdiff(names(sales), "roof_type")]))
  sales
}

# Rare roof types get the most common level, so every model knows every level
lump_roofs <- function(sales, min_n = 400) {
  counts <- sort(table(sales$roof_type), decreasing = TRUE)
  common <- names(counts)[counts > min_n]
  sales |>
    mutate(
      roof_type = factor(if_else(roof_type %in% common, roof_type, common[1])),
      house_type = factor(house_type)
    )
}

# ---- Models ------------------------------------------------------------------

fit_house <- function(data) {
  bam(house_formula, data = data, discrete = TRUE, nthreads = 1)
}

# Log value of `homes` at the end of the window the model was fitted to
value_at <- function(model, homes, date) {
  # discrete = FALSE: otherwise mgcv rounds the coordinates to a coarse grid
  as.numeric(predict(model, mutate(homes, year = date - 0.01), discrete = FALSE))
}

# Median log price change by municipality, shrunk towards the median of the type
municipal_index <- function(gap, municipality) {
  overall <- median(gap)
  tibble(gap, municipality) |>
    summarise(index = (median(gap) * n() + shrink_n * overall) / (n() + shrink_n),
              .by = municipality)
}

centre <- function(x, group) x - ave(x, group, FUN = median)

# ---- One round for one municipality type -------------------------------------

run_round <- function(sales, Y) {
  window <- function(from, to) filter(sales, year >= from, year < to)
  seen <- window(Y - 6, Y)
  last_year <- window(Y - 1, Y)
  test <- window(Y, Y + 1) |>
    filter(!id %in% seen$id, municipality %in% last_year$municipality)

  model_old  <- fit_house(window(Y - 6, Y - 3))
  model_new  <- fit_house(window(Y - 3, Y))
  model_both <- fit_house(seen)

  index <- municipal_index(last_year$log_price - value_at(model_old, last_year, Y - 3),
                           last_year$municipality)

  values <- test |>
    left_join(index, by = "municipality") |>
    mutate(old = value_at(model_old, test, Y - 3) + index,
           new = value_at(model_new, test, Y),
           average = (old + new) / 2,
           both = value_at(model_both, test, Y))

  rules <- c("old", "new", "average", "both")
  half_year <- floor(values$year * 2)
  lapply(rules, function(rule) {
    v <- values[[rule]]
    # Remove the common market movement in the test year, the same way for all rules
    error <- centre(v - values$log_price, half_year)
    change <- centre(v - values$old, values$municipality)
    tibble(round = Y, municipality_type = values$municipality_type,
           municipality = values$municipality, sale = seq_along(v), rule = rule,
           within20 = abs(exp(error) - 1) <= 0.2,
           abs_error = abs(error),
           moved = abs(change) > moved_by)
  }) |>
    bind_rows()
}

# ---- Summary with intervals clustered by municipality ------------------------

summarise_round <- function(d, draws = 1000) {
  rules <- unique(d$rule)
  hits <- xtabs(within20 ~ municipality + rule, d)[, rules]
  n <- xtabs(~ municipality + rule, d)[, "new"]
  boot <- replicate(draws, {
    i <- sample(length(n), replace = TRUE)
    share <- colSums(hits[i, , drop = FALSE]) / sum(n[i])
    100 * (share - share["new"])
  })
  d |>
    summarise(sales = n(), PM20 = 100 * mean(within20), LMAPE = mean(abs_error),
              moved = 100 * mean(moved), .by = c(round, rule)) |>
    mutate(PM20_minus_new = PM20 - PM20[rule == "new"],
           ci_low = apply(boot, 1, quantile, 0.025)[rule],
           ci_high = apply(boot, 1, quantile, 0.975)[rule])
}

# ---- Run ---------------------------------------------------------------------

sales <- prepare_sales(load_model_dataset())
types <- commandArgs(trailingOnly = TRUE)
if (length(types) == 0) types <- unique(sales$municipality_type)
stopifnot(types %in% sales$municipality_type)

jobs <- expand.grid(Y = rounds, type = types, stringsAsFactors = FALSE)
results <- parallel::mclapply(seq_len(nrow(jobs)), function(i) {
  sales |>
    filter(municipality_type == jobs$type[i]) |>
    lump_roofs() |>
    run_round(jobs$Y[i])
}, mc.cores = workers, mc.preschedule = FALSE)
# A worker that is killed, for example for lack of memory, returns NULL
failed <- vapply(results, function(r) is.null(r) || inherits(r, "try-error"), logical(1))
if (any(failed)) stop("Failed jobs: ", toString(which(failed)), "\n", results[[which(failed)[1]]])
results <- bind_rows(results)

set.seed(123)
accuracy <- results |>
  group_split(round) |>
  lapply(summarise_round) |>
  bind_rows()

out <- paper_output_dir("paper6")
write.csv(results, file.path(out, "averaging_sales.csv"), row.names = FALSE)
write.csv(accuracy, file.path(out, "averaging_accuracy.csv"), row.names = FALSE)
print(as.data.frame(mutate(accuracy, across(where(is.numeric), \(x) round(x, 2)))))
