# ------------------------------------------------------------------------------
# Matched experiment: what do house prices add to a model of lot prices?
#
# Every model is fitted twice on the same lot sales, with and without the
# standardized property value EV_S, and nothing else changes. The comparison is
# repeated at several levels of spatial detail and for several ways of holding
# out lot sales. Used by Section 11 of paper2-land/analysis.Rmd.
#
# Source it into the notebook environment with
#   source(here::here("R", "matched_experiment.R"), local = knitr::knit_global())
# It needs the notebook's parameters, `cached()`, `reference_values` and the lot
# sales with EV_S. Fits are cached one training set at a time, so an
# interrupted run continues where it stopped.
# ------------------------------------------------------------------------------

amenity_variables <- c("coast_distance", "lake_distance", "stream_distance", "road_distance",
                       "highway_distance", "train_station_distance", "railway_distance",
                       "windturbine_distance", "ocean_view", "lake_view", "forest_size")
view_variables <- c("ocean_view", "lake_view")

# ------------------------------------------------------------------------------
# Data
# ------------------------------------------------------------------------------

# One row per lot sale. `x` is the log of EV_S at the sale date (geometric mean
# over the four property models). Coordinates are in kilometres.
matched_lots <- function(lots, ev, spec) {
  stopifnot(identical(lots$obs_id, ev$obs_id))
  out <- data.frame(row = seq_len(nrow(lots)), obs_id = lots$obs_id,
                    price = lots$sales_price, t = lots$sales_date_numeric,
                    m = factor(as.character(lots$municipality_type), levels = municipality_type_levels),
                    municipality = as.character(lots$municipality),
                    east = lots$coordinate_east / 1000, north = lots$coordinate_north / 1000,
                    floor_area = lots$floor_area, rest_area = lots$rest_area,
                    coverage_missing = factor(lots$coverage_missing))
  for (v in amenity_variables) out[[v]] <- as.numeric(lots[[v]])
  out$x <- log(ensemble_ev(ev, spec))
  out
}

coordinates_km <- function(data) as.matrix(data[, c("east", "north")])

# Distance (km) from each row of `to` to the nearest row of `from`
nearest_distance <- function(from, to) nabor::knn(coordinates_km(from), coordinates_km(to), k = 1)$nn.dists[, 1]

# ------------------------------------------------------------------------------
# Groups and folds
# ------------------------------------------------------------------------------

# A development is a chain of lot sales, each within `link_km` of the next.
# Lots that share a development are never split between training and test.
find_developments <- function(data, link_km = 0.1, neighbours = 200) {
  nn <- nabor::knn(coordinates_km(data), k = min(neighbours, nrow(data)))
  parent <- seq_len(nrow(data))
  root <- function(i) { while (parent[i] != i) i <- parent[i]; i }
  for (i in seq_len(nrow(data))) {
    for (j in nn$nn.idx[i, nn$nn.dists[i, ] <= link_km]) {
      a <- root(i); b <- root(j)
      if (a != b) parent[max(a, b)] <- min(a, b)
    }
  }
  vapply(seq_len(nrow(data)), root, numeric(1))
}

# Whole groups are assigned to folds within municipality type, largest first,
# each to the fold with the fewest lots so far.
group_folds <- function(data, group, n_folds, seed) {
  set.seed(seed)
  fold <- integer(nrow(data))
  for (type in levels(droplevels(data$m))) {
    in_type <- which(data$m == type)
    size <- table(group[in_type])
    size <- size[sample(length(size))]
    size <- sort(size, decreasing = TRUE, method = "radix")
    load <- numeric(n_folds)
    order_of_folds <- sample(n_folds)
    for (g in names(size)) {
      j <- order_of_folds[which.min(load[order_of_folds])]
      load[j] <- load[j] + size[[g]]
      fold[in_type[as.character(group[in_type]) == g]] <- j
    }
  }
  fold
}

design_groups <- function(data, design) {
  switch(design,
         random = seq_len(nrow(data)),
         development = data$development,
         municipality = data$municipality)
}

# ------------------------------------------------------------------------------
# Models
# ------------------------------------------------------------------------------

lot_terms <- "s(t, k = 10) + s(floor_area, k = 6) + s(rest_area, k = 6) + coverage_missing"

fit_gamma <- function(formula, data) {
  mgcv::bam(as.formula(formula, env = globalenv()), data = data, family = Gamma(link = "log"),
            method = "fREML", discrete = TRUE)
}

predict_response <- function(model, data) as.numeric(predict(model, data, type = "response", discrete = FALSE))

# Floor and rest area are kept inside the range of the training lots
clamp_areas <- function(test, training) {
  for (v in c("floor_area", "rest_area")) {
    r <- range(training[[v]])
    test[[v]] <- pmin(pmax(test[[v]], r[1]), r[2])
  }
  test
}

amenity_terms <- function(training) {
  k <- pmin(vapply(amenity_variables, function(v) length(unique(training[[v]])), numeric(1)) - 1, 10)
  k[view_variables] <- pmin(k[view_variables], 5)
  use <- k >= 3
  paste0("s(", amenity_variables[use], ", k = ", k[use], ")", collapse = " + ")
}

spatial_term <- function(k, training) {
  if (k == 0) return(NULL)
  sprintf("s(east, north, k = %d)", as.integer(min(k, floor(nrow(training) / 8))))
}

# The two arms differ only in `+ x`: a log-linear curve in EV_S with one level
# per municipality type. The levels are in both arms.
matched_formula <- function(training, k, with_ev) {
  paste("price ~", paste(c("m", lot_terms, amenity_terms(training), if (with_ev) "x", spatial_term(k, training)),
                         collapse = " + "))
}

predict_matched <- function(training, test, k, with_ev) {
  predict_response(fit_gamma(matched_formula(training, k, with_ev), training), clamp_areas(test, training))
}

# Curves from fixed to flexible form, all with the same date and lot terms.
# The first two are fitted by least squares in kroner.
curve_forms <- c(unit = "Unit slope", linear = "Linear", loglinear = "Log-linear",
                 loglinear_levels = "Log-linear, regional levels", smooth = "Smooth",
                 smooth_levels = "Smooth, regional levels", regional = "Regional curves",
                 regional_spatial = "Regional curves, coarse spatial term")

predict_curve <- function(training, test, form) {
  test <- clamp_areas(test, training)
  centre <- tapply(training$x, training$m, mean)
  for (type in names(centre)[is.na(centre)]) centre[type] <- mean(training$x)
  training$xc <- training$x - centre[as.character(training$m)]
  test$xc <- test$x - centre[as.character(test$m)]
  training$ev_s <- exp(training$x); test$ev_s <- exp(test$x)
  kroner <- function(f) as.numeric(predict(mgcv::bam(as.formula(f), data = training, method = "fREML", discrete = TRUE),
                                           test, discrete = FALSE))
  loglink <- function(...) predict_response(fit_gamma(paste("price ~", paste(c(..., lot_terms), collapse = " + ")), training), test)
  switch(form,
         unit = test$ev_s + kroner(paste("I(price - ev_s) ~", lot_terms)),
         linear = kroner(paste("price ~ ev_s +", lot_terms)),
         loglinear = loglink("x"),
         loglinear_levels = loglink("m", "x"),
         smooth = loglink("s(x, k = 10)"),
         smooth_levels = loglink("m", "s(xc, k = 10)"),
         regional = loglink("m", "s(xc, by = m, k = 10)"),
         regional_spatial = loglink("m", "s(xc, by = m, k = 10)", spatial_term(25, training)))
}

# ------------------------------------------------------------------------------
# Running training sets
# ------------------------------------------------------------------------------

# A split is a list with `key`, `training` and `test` (row numbers), `info`
# (columns added to the result) and, if EV_S is not the main one, `x`.
run_split <- function(split, data, spatial_grid = matched_spatial_grid, curves = FALSE) {
  cached(paste0("matched_", split$key), {
    if (!is.null(split$x)) data$x <- split$x
    training <- data[split$training, ]
    test <- data[split$test, ]
    if (!is.null(split$time_cap)) test$t <- pmin(test$t, max(training$t))
    grid <- expand.grid(with_ev = c(FALSE, TRUE), k = spatial_grid)
    out <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
      data.frame(row = test$row, model = "matched", k = grid$k[i], with_ev = grid$with_ev[i],
                 prediction = predict_matched(training, test, grid$k[i], grid$with_ev[i]))
    }))
    if (curves) out <- rbind(out, do.call(rbind, lapply(names(curve_forms), function(f) {
      data.frame(row = test$row, model = f, k = NA, with_ev = TRUE, prediction = predict_curve(training, test, f))
    })))
    out$distance <- nearest_distance(training, test)[match(out$row, test$row)]
    cbind(out, as.data.frame(split$info))
  })
}

# Splits are independent, so they can run in parallel. Forking shares the data;
# on Windows the splits run one at a time.
run_splits <- function(splits, data, ..., workers = matched_workers) {
  if (.Platform$OS.type == "windows") workers <- 1
  out <- parallel::mclapply(splits, run_split, data = data, ..., mc.cores = workers, mc.preschedule = FALSE)
  failed <- vapply(out, inherits, logical(1), "try-error")
  if (any(failed)) stop("Failed splits: ", paste(vapply(splits[failed], `[[`, "", "key"), collapse = ", "), "\n", out[[which(failed)[1]]])
  add_outcome(do.call(rbind, out), data)
}

add_outcome <- function(predictions, data) {
  predictions$price <- data$price[predictions$row]
  predictions$municipality <- data$municipality[predictions$row]
  predictions$hit <- 100 * (abs(predictions$prediction / predictions$price - 1) <= 0.2)
  predictions$log_error <- ifelse(predictions$prediction > 0, abs(log(pmax(predictions$prediction, 1) / predictions$price)), NA)
  predictions
}

outer_splits <- function(data, design, n_folds = 5, seed = 2026) {
  fold <- group_folds(data, design_groups(data, design), n_folds, seed)
  lapply(seq_len(n_folds), function(i) list(key = sprintf("outer_%s_%d", design, i), training = which(fold != i),
                                            test = which(fold == i), info = list(design = design, fold = i)))
}

# Folds inside each training set, used only to choose tuning parameters
inner_splits <- function(splits, data, n_inner = 4, seed = 50) {
  unlist(lapply(splits, function(s) {
    training <- data[s$training, ]
    inner <- group_folds(training, design_groups(training, s$info$design), n_inner, seed + s$info$fold)
    lapply(seq_len(n_inner), function(j) list(key = sprintf("inner_%s_%d_%d", s$info$design, s$info$fold, j),
                                              training = s$training[inner != j], test = s$training[inner == j],
                                              info = c(s$info, inner = j)))
  }), recursive = FALSE)
}

# Buffers: the same test lots are valued again after all training lots within
# `radius` km of any test lot in the round have been removed.
buffer_splits <- function(data, radii = c(0, 0.5, 1, 2, 5), rounds = 20, n_test = 100, seed = 77) {
  set.seed(seed)
  pool <- sample(nrow(data))
  unlist(lapply(seq_len(rounds), function(r) {
    test <- pool[((r - 1) * n_test + 1):(r * n_test)]
    distance <- nearest_distance(data[test, ], data)
    lapply(radii, function(b) list(key = sprintf("buffer_%02d_%s", r, b),
                                   training = setdiff(which(b == 0 | distance > b), test), test = test,
                                   info = list(design = "buffer", fold = r, radius = b)))
  }), recursive = FALSE)
}

# Forward in time: everything, including the property model, is estimated on
# sales before 1 January of the year in which the test lots were sold.
forward_splits <- function(data, cutoffs, ev_forward) {
  lapply(cutoffs, function(year) list(key = sprintf("forward_%d", year), training = which(data$t < year),
                                      test = which(data$t >= year & data$t < year + 1), time_cap = year,
                                      x = ev_forward[[as.character(year)]],
                                      info = list(design = "forward", fold = year)))
}

# ------------------------------------------------------------------------------
# Property model on earlier sales
# ------------------------------------------------------------------------------

# Paper 1's formula, fitted with discretized covariates so that it runs on an
# ordinary machine: coordinates are rounded to `grid_m` metres and the other
# covariates are binned by mgcv. Section 11.5 of the notebook compares the result
# with the exact fits for the same training data. mgcv's default tolerance
# (1e-7) is never reached for some years, because the last iterations alternate
# between two solutions whose deviance differs by less than 0.01 per cent.
fast_property_x <- function(key, training, lots, ref, time_cap = Inf, grid_m = 500, threads = 1) {
  cached(paste0("matched_property_", key), {
    round_coordinates <- function(d) {
      d$coordinate_east <- round(d$coordinate_east / grid_m) * grid_m
      d$coordinate_north <- round(d$coordinate_north / grid_m) * grid_m
      d
    }
    start <- Sys.time()
    model <- mgcv::bam(make_gam2_formula(k_spatial, k_other, ref), data = round_coordinates(training),
                       family = tw(link = "log"), method = "fREML", discrete = 1e6, nthreads = threads,
                       control = mgcv::gam.control(epsilon = 1e-4))
    value <- standard_property_value(lots, model, spec_main, time_cap)
    list(x = log(value), converged = model$converged, hours = as.numeric(difftime(Sys.time(), start, units = "hours")), n = nrow(training))
  })
}

# ------------------------------------------------------------------------------
# Tuning, gains and intervals
# ------------------------------------------------------------------------------

# Spatial detail chosen on the inner folds (mean absolute log error), then
# applied to the outer test lots
choose_detail <- function(inner) {
  score <- aggregate(log_error ~ design + fold + with_ev + k, inner[inner$model == "matched", ], mean)
  do.call(rbind, lapply(split(score, score[c("design", "fold", "with_ev")], drop = TRUE), function(s) s[which.min(s$log_error), ]))
}

apply_detail <- function(outer, chosen) {
  merge(outer[outer$model == "matched", ], chosen[c("design", "fold", "with_ev", "k")], by = c("design", "fold", "with_ev", "k"))
}

# Paired gain from EV_S. The intervals resample municipalities and hold the
# fitted models fixed. `without_lower` etc. are intervals for each arm on its
# own; only `lower` and `upper` say whether the arms differ.
paired_gain <- function(a, b, draws = 999, seed = 6) {
  pair <- merge(a[c("row", "fold", "municipality", "hit", "log_error")], b[c("row", "fold", "hit", "log_error")],
                by = c("row", "fold"), suffixes = c("_a", "_b"))
  total <- rowsum(cbind(with = pair$hit_a, without = pair$hit_b, error = pair$log_error_a - pair$log_error_b, n = 1), pair$municipality)
  set.seed(seed)
  boot <- replicate(draws, { s <- colSums(total[sample(nrow(total), replace = TRUE), ]); s[c("with", "without", "error")] / s[["n"]] })
  interval <- function(x) quantile(x, c(0.025, 0.975), names = FALSE)
  gain <- interval(boot["with", ] - boot["without", ]); with <- interval(boot["with", ]); without <- interval(boot["without", ])
  error <- interval(boot["error", ])
  data.frame(n = nrow(pair), without = mean(pair$hit_b), with = mean(pair$hit_a), gain = mean(pair$hit_a - pair$hit_b),
             lower = gain[1], upper = gain[2], without_lower = without[1], without_upper = without[2],
             with_lower = with[1], with_upper = with[2],
             lmape_without = mean(pair$log_error_b), lmape_with = mean(pair$log_error_a),
             lmape_change_lower = error[1], lmape_change_upper = error[2])
}

gain_by <- function(predictions, by) {
  predictions <- predictions[predictions$model == "matched", ]
  do.call(rbind, lapply(split(predictions, predictions[by], drop = TRUE), function(p) {
    cbind(p[1, by, drop = FALSE], paired_gain(p[p$with_ev, ], p[!p$with_ev, ]))
  }))
}

accuracy <- function(p) {
  ok <- p$prediction > 0
  data.frame(n = nrow(p), pm20 = mean(p$hit), lmape = mean(p$log_error, na.rm = TRUE), median_ratio = median(p$prediction / p$price),
             slope = unname(coef(lm(log(p$price[ok]) ~ log(p$prediction[ok])))[2]), not_positive = 100 * mean(!ok))
}

# ------------------------------------------------------------------------------
# Distance-weighted blend
# ------------------------------------------------------------------------------

# Geometric mean of the detailed model without EV_S (weight exp(-d / lambda),
# d the distance to the nearest training lot) and the coarse model with EV_S
blend <- function(predictions, lambda, k_near = 400, k_far = 25) {
  p <- predictions[predictions$model == "matched", ]
  near <- p[!p$with_ev & p$k == k_near, ]
  far <- p[p$with_ev & p$k == k_far, ]
  keys <- intersect(c("design", "fold", "inner", "radius", "row"), names(p))
  far <- far[match(do.call(paste, near[keys]), do.call(paste, far[keys])), ]
  w <- if (lambda == 0) 0 else exp(-near$distance / lambda)
  near$prediction <- exp(w * log(near$prediction) + (1 - w) * log(far$prediction))
  near$model <- "blend"; near$k <- NA; near$with_ev <- NA; near$lambda <- lambda
  near
}

choose_lambda <- function(inner, data, grid = matched_lambda_grid) {
  score <- do.call(rbind, lapply(grid, function(l) {
    b <- add_outcome(blend(inner, l), data)
    cbind(aggregate(log_error ~ design + fold, b, mean), lambda = l)
  }))
  do.call(rbind, lapply(split(score, score[c("design", "fold")], drop = TRUE), function(s) s[which.min(s$log_error), ]))
}

apply_lambda <- function(outer, chosen, data) {
  add_outcome(do.call(rbind, lapply(seq_len(nrow(chosen)), function(i) {
    blend(outer[outer$design == chosen$design[i] & outer$fold == chosen$fold[i], ], chosen$lambda[i])
  })), data)
}

# ------------------------------------------------------------------------------
# Intervals that include refitting
# ------------------------------------------------------------------------------

# Each draw resamples municipalities, keeps every municipality or development
# in one fold, refits both arms and values the held-out lots again. EV_S is
# taken as given, so uncertainty in the property model is not included.
refit_draw <- function(draw, data, design, k_without, k_with, n_folds = 5) {
  cached(sprintf("matched_refit_%s_%03d", design, draw), {
    set.seed(1000 + draw)
    towns <- unlist(lapply(split(data$municipality, data$m), function(x) { u <- unique(x); u[sample.int(length(u), replace = TRUE)] }))
    rows <- split(data$row, data$municipality)
    copies <- lapply(seq_along(towns), function(i) data[rows[[towns[i]]], ])
    sample_data <- do.call(rbind, copies)
    fold <- group_folds(sample_data, design_groups(sample_data, design), n_folds, 2000 + draw)
    hit <- matrix(NA_real_, nrow(sample_data), 2)
    for (i in seq_len(n_folds)) {
      training <- sample_data[fold != i, ]; test <- sample_data[fold == i, ]
      if (nrow(test) == 0) next
      training$m <- factor(training$m); keep <- test$m %in% levels(training$m)
      for (arm in 1:2) {
        p <- predict_matched(training, test[keep, ], c(k_without, k_with)[arm], arm == 2)
        hit[which(fold == i)[keep], arm] <- 100 * (abs(p / test$price[keep] - 1) <= 0.2)
      }
    }
    data.frame(draw = draw, without = mean(hit[, 1], na.rm = TRUE), with = mean(hit[, 2], na.rm = TRUE))
  })
}

refit_interval <- function(data, design, k_without, k_with, draws, workers = matched_workers) {
  if (.Platform$OS.type == "windows") workers <- 1
  out <- do.call(rbind, parallel::mclapply(seq_len(draws), refit_draw, data = data, design = design, k_without = k_without,
                                           k_with = k_with, mc.cores = workers, mc.preschedule = FALSE))
  gain <- out$with - out$without
  data.frame(design = design, k_without = k_without, k_with = k_with, draws = nrow(out), gain_mean = mean(gain),
             lower = quantile(gain, 0.025, names = FALSE), upper = quantile(gain, 0.975, names = FALSE))
}

# ------------------------------------------------------------------------------
# Residual method with an assumed building value
# ------------------------------------------------------------------------------

# Land value = EV_S minus an assumed value of the standard house in 2024 prices,
# deflated by `inflation` a year to the sale date. Nothing is estimated.
residual_sensitivity <- function(data, building_values = seq(0.5e6, 2e6, 0.25e6), inflation = 0.02) {
  do.call(rbind, lapply(building_values, function(b) {
    p <- data.frame(row = data$row, prediction = exp(data$x) - b * (1 + inflation)^(-(T_ref - data$t)))
    cbind(building_value = b, accuracy(add_outcome(p, data)))
  }))
}
