# ------------------------------------------------------------------------------
# The choice of standard house, and land values for the housing stock
#
# Used by Section 12 of paper2-land/analysis.Rmd, after matched_experiment.R:
#   source(here::here("R", "standard_house.R"), local = knitr::knit_global())
#
# The property model is multiplicative with building effects by municipality
# type, so another standard house multiplies EV_S by one factor per type. The
# factors come from the rescaling check in Section 3.3.
# ------------------------------------------------------------------------------

# One row per stock property, in the same layout as matched_lots(). `value` is
# the predicted property value. Floor and rest area are kept inside the range of
# the lot sales, and all properties are valued at T_ref.
stock_data <- function(stock, ev, spec, lots) {
  stopifnot(identical(stock$obs_id, ev$obs_id))
  out <- data.frame(t = T_ref, m = factor(as.character(stock$municipality_type), levels = municipality_type_levels),
                    east = stock$coordinate_east / 1000, north = stock$coordinate_north / 1000,
                    floor_area = stock$floor_area, rest_area = stock$rest_area,
                    coverage_missing = factor(stock$coverage_missing, levels = levels(lots$coverage_missing)))
  for (v in amenity_variables) out[[v]] <- as.numeric(stock[[v]])
  out$x <- log(ensemble_ev(ev, spec))
  out$value <- exp(rowMeans(log(as.matrix(ev[, paste0("ev__Model", seq_len(N))]))))
  out$distance <- nearest_distance(lots, out)
  clamp_areas(out, lots)
}

# Factor by which EV_S changes with the standard house, by municipality type, for
# each of the four property models and for their geometric mean, which is the
# EV_S used here. The log of EV (actual building) over EV_S (reference house) is a
# sum of building terms, so the saved values for the stock determine each term
# without the fitted models. `max_residual` shows that the sum is exact.
building_factors <- function(stock, ev, houses, tolerance = 1e-6) {
  variables <- names(houses$reference)
  n_models <- sum(grepl("^ev__Model[0-9]+$", names(ev)))
  stopifnot(identical(stock$obs_id, ev$obs_id), n_models > 0)
  y <- vapply(seq_len(n_models), function(i) {
    log(ev[[paste0("ev__Model", i)]] / ev[[paste0("ev_s__reference_actual_T__Model", i)]])
  }, numeric(nrow(ev)))
  do.call(rbind, lapply(municipality_type_levels, function(type) {
    rows <- which(as.character(stock$municipality_type) == type)
    x <- do.call(cbind, lapply(variables, function(v) {
      value <- as.character(stock[[v]][rows]); reference <- as.character(houses$reference[[v]])
      level <- setdiff(unique(value), reference)
      column <- match(value, level); set <- !is.na(column)
      Matrix::sparseMatrix(i = which(set), j = column[set], x = 1, dims = c(length(rows), length(level)),
                           dimnames = list(NULL, if (length(level) > 0) paste(v, level)))
    }))
    # The small ridge only settles terms that the stock cannot tell apart
    b <- as.matrix(Matrix::solve(Matrix::crossprod(x) + Matrix::Diagonal(ncol(x), 1e-9), Matrix::crossprod(x, y[rows, ])))
    residual <- max(abs(y[rows, ] - as.matrix(x %*% b)))
    stopifnot(residual < tolerance)
    do.call(rbind, lapply(setdiff(names(houses), "reference"), function(h) {
      differs <- variables[vapply(variables, function(v) !identical(as.character(houses[[h]][[v]]), as.character(houses$reference[[v]])), logical(1))]
      terms <- paste(differs, vapply(houses[[h]][differs], as.character, ""))
      stopifnot(terms %in% colnames(x))
      shift <- colSums(b[match(terms, colnames(x)), , drop = FALSE])
      data.frame(house = h, municipality_type = type, ratio_mean = exp(mean(shift)),
                 t(setNames(exp(shift), paste0("Model", seq_along(shift)))), max_residual = residual)
    }))
  }))
}

# Log factor by municipality type for one house (zero for the reference house)
house_shift <- function(rescaling, h) {
  if (h == "reference") return(setNames(numeric(length(municipality_type_levels)), municipality_type_levels))
  r <- rescaling[rescaling$house == h, ]
  setNames(log(r$ratio_mean), r$municipality_type)[municipality_type_levels]
}

# EV_S for another house, on the log scale (`x`), in kroner (`ev_s`), and as the
# deviation from the municipality type's mean over `centre` (`x_centred`)
change_house <- function(data, shift, centre) {
  data$x <- data$x + shift[as.character(data$m)]
  centre_means <- tapply(centre$x + shift[as.character(centre$m)], centre$m, mean)
  data$ev_s <- exp(data$x)
  data$x_centred <- data$x - centre_means[as.character(data$m)]
  data
}

# Curves without date and lot terms, fitted to `d` and evaluated at `n`
simple_curves <- list(
  unit = function(d, n) n$ev_s + mean(d$price - d$ev_s),
  linear = function(d, n) as.numeric(predict(lm(price ~ ev_s, data = d), n)),
  loglinear = function(d, n) predict_response(fit_gamma("price ~ x", d), n),
  smooth = function(d, n) predict_response(fit_gamma("price ~ s(x, k = 10)", d), n),
  smooth_centred = function(d, n) predict_response(fit_gamma("price ~ m + s(x_centred, k = 10)", d), n),
  loglinear_levels = function(d, n) predict_response(fit_gamma("price ~ m + x", d), n),
  loglinear_regional = function(d, n) predict_response(fit_gamma("price ~ m + m:x", d), n),
  regional = function(d, n) predict_response(fit_gamma("price ~ m + s(x_centred, by = m, k = 10)", d), n)
)

# Land values of the stock for every curve and house: a list of matrices with
# one column per curve
values_by_house <- function(lots, stock, rescaling, houses, centre = lots) {
  lapply(setNames(houses, houses), function(h) {
    shift <- house_shift(rescaling, h)
    d <- change_house(lots, shift, centre); n <- change_house(stock, shift, centre)
    vapply(simple_curves, function(curve) curve(d, n), numeric(nrow(stock)))
  })
}

# Absolute change in per cent, 100 (exp|log(new / old)| - 1), leaving out
# properties with a non-positive value. `above_tolerance` counts the properties
# whose value changes by more than `tolerance` per cent. `not_positive` is the
# share with a non-positive value for the old house and `not_positive_either`
# the share left out, with a non-positive value for either house.
change_summary <- function(new, old, tolerance = 1e-6) {
  ok <- new > 0 & old > 0
  change <- 100 * (exp(abs(log(new[ok] / old[ok]))) - 1)
  data.frame(median = median(change), p90 = quantile(change, 0.9, names = FALSE), p9999 = quantile(change, 0.9999, names = FALSE),
             max = max(change), compared = sum(ok), above_tolerance = sum(change > tolerance),
             not_positive = 100 * mean(old <= 0), not_positive_either = 100 * mean(!ok))
}

house_changes <- function(values) {
  do.call(rbind, lapply(setdiff(names(values), "reference"), function(h) do.call(rbind, lapply(names(simple_curves), function(k) {
    cbind(house = h, curve = k, change_summary(values[[h]][, k], values$reference[, k]))
  }))))
}

land_shares <- function(values, m) {
  do.call(rbind, lapply(names(values), function(h) do.call(rbind, lapply(names(simple_curves), function(k) {
    total <- tapply(pmax(values[[h]][, k], 0), m, sum)
    data.frame(house = h, curve = k, municipality_type = names(total), share = 100 * as.numeric(total) / sum(total))
  }))))
}

# Slope in kroner and elasticity by municipality type (least squares)
slopes_by_house <- function(lots, rescaling, houses) {
  do.call(rbind, lapply(houses, function(h) {
    d <- change_house(lots, house_shift(rescaling, h), lots)
    do.call(rbind, lapply(municipality_type_levels, function(type) {
      z <- d[d$m == type, ]
      data.frame(house = h, municipality_type = type, slope = unname(coef(lm(price ~ ev_s, z))[2]),
                 elasticity = unname(coef(lm(log(price) ~ x, z))[2]))
    }))
  }))
}

# How often the land value exceeds the value of the whole standard property
exceeds_property <- function(values, stock) {
  do.call(rbind, lapply(colnames(values), function(k) {
    above <- values[, k] > exp(stock$x)
    data.frame(curve = k, municipality_type = c("All", municipality_type_levels), exceeds = 100 * c(mean(above), tapply(above, stock$m, mean)))
  }))
}

# Land values of the stock from the matched model of Section 11 with and without
# EV_S, at the same spatial detail in both arms, fitted to all lots. The
# prediction is exact: with discrete = TRUE, mgcv rounds the coordinates of a
# large block of properties to a grid of 100 by 100 points, about 4 km apart.
stock_matched_values <- function(lots, stock, k) {
  fingerprint <- input_fingerprint(matched_data(lots), matched_data(stock), k)
  cached(sprintf("house_stock_matched_exact_k%d__%s", k, fingerprint), {
    value <- function(with_ev) {
      model <- fit_gamma(matched_formula(lots, k, with_ev), lots)
      as.numeric(predict(model, stock, type = "response", discrete = FALSE, block.size = 50000))
    }
    data.frame(with = value(TRUE), without = value(FALSE))
  })
}

stock_difference <- function(values, distance) {
  band <- cut(distance, c(-1, 0.5, 1, 2, 5, Inf), labels = c("< 0.5", "0.5-1", "1-2", "2-5", "> 5"))
  change <- abs(log(values$without / values$with))
  data.frame(distance_km = levels(band), share_of_stock = 100 * as.numeric(table(band)) / length(band),
             median_difference = 100 * as.numeric(tapply(change, band, function(x) exp(median(x)) - 1)),
             over_50_per_cent = 100 * as.numeric(tapply(change > log(1.5), band, mean)))
}

# ------------------------------------------------------------------------------
# A dated building cost inside the curve
# ------------------------------------------------------------------------------

# Curve in EV_S minus a building cost: one national smooth curve, or a
# log-linear curve with regional levels. The cost at T_ref is `share` of
# the mean EV_S of the lots at their sale dates and is deflated by `growth` a year to the sale date. `factor`
# is the value of the standard house relative to the reference house. The cost
# follows it unless `fixed_cost` is TRUE. The log-linear curve is not defined
# where the cost exceeds EV_S: such lots are not used for estimation, and such
# parcels have no prediction.
cost_curve <- function(training, test, share, growth, mean_value, factor = 1, fixed_cost = FALSE, curve = "smooth") {
  cost <- function(d) share * mean_value * (if (fixed_cost) 1 else factor) * (1 + growth)^(-(T_ref - d$t)) / 1e6
  training$z <- factor * exp(training$x) / 1e6 - cost(training)
  test <- clamp_areas(test, training)
  test$z <- factor * exp(test$x) / 1e6 - cost(test)
  if (curve == "smooth") return(predict_response(fit_gamma(paste("price ~ s(z, k = 10) +", lot_terms), training), test))
  defined <- test$z > 0
  prediction <- rep(NA_real_, nrow(test))
  model <- fit_gamma(paste("price ~ m + log(z) +", lot_terms), training[training$z > 0, ])
  prediction[defined] <- predict_response(model, test[defined, ])
  prediction
}

# `factor` is the value of the other house relative to the reference house
cost_sensitivity <- function(lots, stock, splits, factor, shares = c(0.25, 0.5, 0.75), growth = 0.02, curve = "smooth") {
  mean_value <- mean(exp(lots$x))
  value <- function(share, ...) cost_curve(lots, stock, share, growth, mean_value, ..., curve = curve)
  # Parcels without a prediction on either side are left out of the changes
  change <- function(a, b) { both <- !is.na(a) & !is.na(b); change_summary(a[both], b[both]) }
  none <- value(0)
  held_out <- function(share, design) {
    p <- do.call(rbind, lapply(Filter(function(s) s$info$design == design, splits), function(s) {
      data.frame(row = s$test, prediction = cost_curve(lots[s$training, ], lots[s$test, ], share, growth, mean_value, curve = curve))
    }))
    hit <- abs(p$prediction / lots$price[p$row] - 1) <= 0.2
    100 * mean(hit & !is.na(hit))  # no prediction counts as a miss
  }
  do.call(rbind, lapply(c(0, shares), function(share) {
    base <- value(share)
    against_none <- change(base, none)
    follows <- change(value(share, factor), base)
    fixed <- change(value(share, factor, fixed_cost = TRUE), base)
    data.frame(curve = curve, share = share, factor = factor, undefined = 100 * mean(is.na(base)), random = held_out(share, "random"), municipality = held_out(share, "municipality"),
               median = against_none$median, p90 = against_none$p90, follows_max = follows$max, fixed_median = fixed$median, fixed_p90 = fixed$p90)
  }))
}
