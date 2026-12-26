# ------------------------------------------------------------------------------
# Extended land model
#
# Paper 2's model relates lot prices to the price of a standard house. This
# version adds three things, none of which is used in Paper 2:
#
#   1. the local errors of the house price model: residuals of house sales are
#      kriged to the lots, since the spatial smooth of the property model is too
#      coarse to follow single neighbourhoods;
#   2. the houses around the lot: how close they are, and their age and size;
#   3. kriging of the lot model's own residuals in space and time, which uses
#      nearby lot sales where there are any and leaves the curve alone elsewhere.
#
# It also finds teardown sales: houses that were replaced after the sale.
#
# Needs R/matched_experiment.R and R/local_kriging.R. Lots are in the layout of
# matched_lots(); house sales are in the layout of house_sales_km().
# ------------------------------------------------------------------------------

# House sales with coordinates in km and `residual`, the log of price over the
# property model's prediction. Extreme residuals are cut, so that single sales
# do not dominate their neighbourhood.
house_sales_km <- function(houses, log_prediction, limit = 0.8) {
  residual <- log(houses$sales_price) - log_prediction
  data.frame(id = houses$id, east = houses$coordinate_east / 1000, north = houses$coordinate_north / 1000,
             t = houses$sales_date_numeric, year_built = houses$year_built, living_space = houses$living_space,
             lot_size = houses$lot_size, residual = pmin(pmax(residual - median(residual), -limit), limit))
}

# Residual of the property model at each lot, predicted from house sales nearby.
# The covariance is estimated in a tenth of the 4 km cells, taken whole so that
# short distances are represented.
local_house_residual <- function(houses, lots, neighbours = 60) {
  cell <- (round(houses$east / 4) * 7 + round(houses$north / 4) * 3) %% 10 == 0
  p <- fit_residual_covariance(houses[cell, ], houses$residual[cell], neighbours = 15)
  predict_residual(houses, houses$residual, lots, p, neighbours)$residual
}

# The houses sold around each lot: log distance (km) to the 100th nearest, and
# the mean age and log mean size of the nearest 30
house_neighbourhood <- function(houses, lots) {
  near <- nabor::knn(coordinates_km(houses), coordinates_km(lots), k = 100)
  mean_of <- function(v) rowMeans(matrix(v[near$nn.idx[, 1:30]], ncol = 30))
  data.frame(near_houses = log(near$nn.dists[, 100]), near_year_built = mean_of(houses$year_built),
             near_living_space = log(mean_of(houses$living_space)), near_lot_size = log(mean_of(houses$lot_size)))
}

add_house_information <- function(lots, houses) {
  cbind(lots, house_residual = local_house_residual(houses, lots), house_neighbourhood(houses, lots))
}

neighbourhood_terms <- "s(near_houses, k = 4) + s(near_year_built, k = 4) + s(near_living_space, k = 4) + s(near_lot_size, k = 4)"

# A thin plate smooth with few basis functions covers the broad pattern.
# Kriging covers the local one.
extended_formula <- function(training) {
  paste("price ~ x + house_residual +", spatial_term(25, training), "+", neighbourhood_terms, "+", lot_terms)
}

# Fit a lot model and the covariance of its residuals. Any formula for log
# prices works, for example matched_formula() for Paper 2's models.
fit_kriged <- function(formula, training) {
  model <- fit_gamma(formula, training)
  residual <- log(training$price) - as.numeric(predict(model, training, discrete = FALSE))
  centre <- median(residual)
  list(model = model, training = training[c("east", "north", "t", "floor_area", "rest_area")],
       residual = residual - centre, centre = centre, covariance = fit_residual_covariance(training, residual - centre))
}

# Predictions with and without kriging, and an interval for a single sale.
# `time_cap` holds the date terms of the lot model at the end of the training
# period. Kriging uses the real date.
predict_kriged <- function(fit, new, time_cap = Inf, level = 0.95) {
  inside <- clamp_areas(new, fit$training)
  inside$t <- pmin(inside$t, time_cap)
  model <- as.numeric(predict(fit$model, inside, discrete = FALSE))
  local <- predict_residual(fit$training, fit$residual, new, fit$covariance)
  middle <- model + fit$centre + local$residual
  half <- qnorm((1 + level) / 2) * sqrt(local$variance)
  data.frame(model = exp(model), kriged = exp(middle), lower = exp(middle - half), upper = exp(middle + half))
}

# ------------------------------------------------------------------------------
# Prediction intervals by municipality type
# ------------------------------------------------------------------------------

# The kriging variance has one noise level for the whole country, but prices are
# noisier in some regions than in others. The width is therefore calibrated by
# municipality type: lots inside the training set are held out in the same way
# as the lots to be predicted (`group`, for example the municipality), and the
# half-width is the `level` quantile of their absolute standardized errors.
# Types with fewer than `min_lots` held-out lots use all types together.
interval_width <- function(make_formula, training, group, level = 0.95, n_folds = 4, seed = 91, min_lots = 50) {
  fold <- group_folds(training, group, n_folds, seed)
  z <- numeric(nrow(training))
  for (i in seq_len(n_folds)) {
    out <- fold == i
    p <- predict_kriged(fit_kriged(make_formula(training[!out, ]), training[!out, ]), training[out, ])
    z[out] <- abs(standardized_error(p, training$price[out]))
  }
  width <- tapply(z, training$m, quantile, probs = level, names = FALSE)
  few <- tapply(z, training$m, length)
  width[is.na(few) | few < min_lots] <- quantile(z, level, names = FALSE)
  width
}

# Log standard deviation behind an interval from predict_kriged() at its default
# level, and the error of a price in units of it
log_sd <- function(prediction) log(prediction$upper / prediction$lower) / (2 * qnorm(0.975))
standardized_error <- function(prediction, price) log(price / prediction$kriged) / log_sd(prediction)

# Intervals with the calibrated width for lots of municipality type `m`
calibrate_interval <- function(prediction, m, width) {
  half <- unname(width[as.character(m)]) * log_sd(prediction)
  prediction$lower <- prediction$kriged * exp(-half)
  prediction$upper <- prediction$kriged * exp(half)
  prediction
}

# ------------------------------------------------------------------------------
# Teardown sales
# ------------------------------------------------------------------------------

# House sales where the property has a newer house in the housing stock. The
# published data have one `id` per property, so the house that was sold can be
# compared with the one standing on 1 January 2024. A demolition is inferred,
# not observed. To leave out corrections of the register, the house sold must be
# at least `min_age` years old, the new one must be from the year of the sale or
# at most `max_gap` years later, and the living space must differ by more than
# `min_change` m2. Only the last sale before the replacement counts.
teardown_sales <- function(houses, stock, min_age = 10, max_gap = 3, min_change = 10) {
  j <- match(houses$id, stock$id)
  sold <- floor(houses$sales_date_numeric)
  gap <- stock$year_built[j] - sold
  replaced <- !is.na(j) & gap >= 0 & houses$year_built < sold
  last <- houses$sales_date_numeric == ave(ifelse(replaced, houses$sales_date_numeric, -Inf), houses$id, FUN = max)
  replaced & last & gap <= max_gap & sold - houses$year_built >= min_age &
    abs(stock$living_space[j] - houses$living_space) > min_change
}
