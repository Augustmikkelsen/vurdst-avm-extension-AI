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
  stopifnot(!is.null(lots$transaction_key), !anyDuplicated(lots$transaction_key))
  out <- data.frame(row = seq_len(nrow(lots)), obs_id = lots$obs_id, transaction_key = lots$transaction_key,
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
                 loglinear_levels = "Log-linear, regional levels",
                 loglinear_regional = "Log-linear, regional levels and elasticities", smooth = "Smooth",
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
         loglinear_regional = loglink("m", "m:x"),
         smooth = loglink("s(x, k = 10)"),
         smooth_levels = loglink("m", "s(xc, k = 10)"),
         regional = loglink("m", "s(xc, by = m, k = 10)"),
         regional_spatial = loglink("m", "s(xc, by = m, k = 10)", spatial_term(25, training)))
}

# ------------------------------------------------------------------------------
# Cache fingerprints
# ------------------------------------------------------------------------------

# Every cached result of the matched experiment is stored under a name that
# ends in a fingerprint of its inputs: the rows and columns of the data that
# the fit uses, its arguments, and the code of the functions that fit it. A
# change to any of them gives a new file name, so an old cache file is never
# read for new inputs. (Changes to mgcv itself are not covered; the freeze
# manifest records the package versions.)
matched_columns <- c("row", "obs_id", "transaction_key", "price", "t", "m", "municipality", "east", "north",
                     "floor_area", "rest_area", "coverage_missing", amenity_variables, "x")
matched_code <- c("fit_gamma", "predict_response", "clamp_areas", "amenity_terms", "spatial_term",
                  "matched_formula", "predict_matched", "predict_curve", "nearest_distance",
                  "predict_draw", "resample_municipalities", "resample_folds", "group_folds", "design_groups")

# Deparsed without source references, so that the same code gives the same
# fingerprint whether it was sourced, purled or typed in
code_text <- function(names) {
  lapply(names, function(f) deparse(get(f, mode = "function"), control = c("keepNA", "keepInteger", "niceNames", "showAttributes")))
}

input_fingerprint <- function(..., code = matched_code) {
  substr(rlang::hash(list(..., code = code_text(code), lot_terms = lot_terms)), 1, 12)
}

matched_data <- function(data, rows = seq_len(nrow(data))) {
  data[rows, intersect(matched_columns, names(data)), drop = FALSE]
}

# ------------------------------------------------------------------------------
# Running training sets
# ------------------------------------------------------------------------------

# A split is a list with `key`, `training` and `test` (row numbers), `info`
# (columns added to the result) and, if EV_S is not the main one, `x`. Set
# `spatial_grid` to NULL to run only the curves named in `curves`.
run_split <- function(split, data, spatial_grid = matched_spatial_grid, curves = NULL) {
  out <- run_split_cached(split, data, spatial_grid, curves)
  if (is.null(out$obs_id) || (!is.null(data$transaction_key) && is.null(out$transaction_key))) {
    stop("Cached predictions for ", split$key, " carry no sale identifiers. Delete the stale matched_*.rds cache files.")
  }
  check_sales(out, data, paste("predictions for", split$key))
  out
}

# Cached predictions carry the obs_id and the transaction key (kind of row,
# property id and sale date) of every row. Both must match the current data.
# Predictions computed in memory from the current data (such as the residual
# method) may carry neither.
check_sales <- function(predictions, data, what = "predictions") {
  stopifnot(all(predictions$row >= 1 & predictions$row <= nrow(data)))
  ok <- TRUE
  if (!is.null(predictions$obs_id)) ok <- identical(as.numeric(predictions$obs_id), as.numeric(data$obs_id[predictions$row]))
  if (!is.null(predictions$transaction_key)) ok <- ok && identical(predictions$transaction_key, data$transaction_key[predictions$row])
  if (!ok) stop("Cached ", what, " do not match the current lot data. Delete the stale matched_*.rds cache files.")
  invisible(TRUE)
}

run_split_cached <- function(split, data, spatial_grid, curves) {
  if (!is.null(split$x)) data$x <- split$x
  fingerprint <- input_fingerprint(matched_data(data, split$training), matched_data(data, split$test),
                                   as.numeric(spatial_grid), curves, split$time_cap, split$info)
  cached(paste0("matched_", split$key, "__", fingerprint), {
    training <- data[split$training, ]
    test <- data[split$test, ]
    if (!is.null(split$time_cap)) test$t <- pmin(test$t, max(training$t))
    grid <- expand.grid(with_ev = c(FALSE, TRUE), k = as.numeric(spatial_grid))
    out <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
      data.frame(row = test$row, model = "matched", k = grid$k[i], with_ev = grid$with_ev[i],
                 prediction = predict_matched(training, test, grid$k[i], grid$with_ev[i]))
    }))
    if (length(curves) > 0) out <- rbind(out, do.call(rbind, lapply(curves, function(f) {
      data.frame(row = test$row, model = f, k = NA, with_ev = TRUE, prediction = predict_curve(training, test, f))
    })))
    out$distance <- nearest_distance(training, test)[match(out$row, test$row)]
    out$obs_id <- data$obs_id[out$row]  # checked against the data when the cache is read
    out$transaction_key <- data$transaction_key[out$row]
    cbind(out, as.data.frame(split$info))
  })
}

# Stop if a parallel worker failed. A worker killed by the system (for example
# out of memory) returns NULL, which rbind() would drop without a message.
stop_if_failed <- function(results, labels) {
  failed <- which(vapply(results, function(r) is.null(r) || inherits(r, "try-error"), logical(1)))
  if (length(failed) == 0) return(invisible(results))
  first <- results[[failed[1]]]
  stop("Failed: ", paste(labels[failed], collapse = ", "), "\n", if (is.null(first)) "no result (worker killed?)" else first)
}

# Splits are independent, so they can run in parallel. Forking shares the data;
# on Windows the splits run one at a time.
run_splits <- function(splits, data, ..., workers = matched_workers) {
  if (.Platform$OS.type == "windows") workers <- 1
  out <- parallel::mclapply(splits, run_split, data = data, ..., mc.cores = workers, mc.preschedule = FALSE)
  stop_if_failed(out, vapply(splits, `[[`, "", "key"))
  add_outcome(do.call(rbind, out), data)
}

# Outcomes are attached by row number, after checking that the obs_id and the
# transaction key of every row match the current data, so that a reordered or
# filtered dataset cannot be scored against old predictions.
add_outcome <- function(predictions, data) {
  check_sales(predictions, data)
  predictions$price <- data$price[predictions$row]
  predictions$municipality <- data$municipality[predictions$row]
  predictions$hit <- 100 * (abs(predictions$prediction / predictions$price - 1) <= 0.2)
  predictions$log_error <- ifelse(predictions$prediction > 0, abs(log(pmax(predictions$prediction, 1) / predictions$price)), NA)
  predictions
}

outer_splits <- function(data, design, n_folds = 5, seed = 2026, label = "outer") {
  group <- design_groups(data, design)
  fold <- group_folds(data, group, n_folds, seed)
  # Every lot is in a fold, and no development or municipality is split between
  # folds (folds are assigned within municipality type, so a group that spanned
  # two types could otherwise be split)
  stopifnot(all(fold %in% seq_len(n_folds)), all(tapply(fold, group, function(f) length(unique(f))) == 1))
  lapply(seq_len(n_folds), function(i) list(key = sprintf("%s_%s_%d", label, design, i), training = which(fold != i),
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

# The control for the buffers: the same test lots, but the lots removed from
# training are drawn at random. Their number is the same as in the buffer split.
random_removal_splits <- function(splits, data, seed = 78) {
  splits <- Filter(function(s) s$info$radius > 0, splits)
  lapply(splits, function(s) {
    set.seed(seed + 100 * s$info$fold + round(2 * s$info$radius))
    s$training <- sort(sample(setdiff(seq_len(nrow(data)), s$test), length(s$training)))
    s$key <- sub("buffer", "buffer_random", s$key)
    s$info$design <- "random_removal"
    s
  })
}

# How much larger the gain from EV_S is when nearby lots are removed than when
# as many lots are removed at random (paired by test lot, municipalities resampled)
gain_contrast <- function(near, random, by = c("radius", "k"), draws = 999, seed = 6) {
  id <- c(by, "fold", "row")
  gains <- function(p) {
    p <- p[p$model == "matched", ]
    a <- p[p$with_ev, c(id, "municipality", "hit")]; b <- p[!p$with_ev, c(id, "hit")]
    m <- merge(a, b, by = id, suffixes = c("_a", "_b"))
    # Both arms must predict the same sales, once each
    stopifnot(!anyDuplicated(a[id]), !anyDuplicated(b[id]), nrow(m) == nrow(a), nrow(m) == nrow(b))
    m$gain <- m$hit_a - m$hit_b
    m[c(id, "municipality", "gain")]
  }
  near <- gains(near); random <- gains(random)
  both <- merge(near, random, by = c(id, "municipality"), suffixes = c("_near", "_random"))
  # Only the undisturbed samples (radius 0) have no counterpart with random removal
  if ("radius" %in% by) near <- near[near$radius > 0, ]
  stopifnot(nrow(both) == nrow(near), nrow(both) == nrow(random))
  do.call(rbind, lapply(split(both, both[by], drop = TRUE), function(p) {
    total <- rowsum(cbind(p$gain_near - p$gain_random, 1), p$municipality)
    set.seed(seed)
    boot <- replicate(draws, { s <- colSums(total[sample(nrow(total), replace = TRUE), ]); s[1] / s[2] })
    cbind(p[1, by, drop = FALSE], gain_near = mean(p$gain_near), gain_random = mean(p$gain_random),
          difference = mean(p$gain_near - p$gain_random), lower = quantile(boot, 0.025, names = FALSE), upper = quantile(boot, 0.975, names = FALSE))
  }))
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

# A formula without the smooth terms of the variables in `drop`
drop_smooths <- function(formula, drop) {
  if (length(drop) == 0) return(formula)
  labels <- attr(terms(formula, keep.order = TRUE), "term.labels")
  dropped <- grepl(paste0("^s\\((", paste(drop, collapse = "|"), "),"), labels)
  stopifnot(sum(dropped) == length(drop))
  out <- reformulate(labels[!dropped], response = formula[[2]])
  environment(out) <- environment(formula)
  out
}

# Paper 1's formula, fitted with discretized covariates so that it runs on an
# ordinary machine: coordinates are rounded to `grid_m` metres and the other
# covariates are binned by mgcv. Section 11.5 of the notebook compares the result
# with the exact fits for the same training data. mgcv's default tolerance
# (1e-7) is never reached for some years, because the last iterations alternate
# between two solutions whose deviance differs by less than 0.01 per cent.
fast_property_x <- function(key, training, lots, ref, time_cap = Inf, grid_m = 500, threads = 1, drop = NULL) {
  formula <- drop_smooths(make_gam2_formula(k_spatial, k_other, ref), drop)
  fingerprint <- input_fingerprint(training, lots, paste(deparse(formula), collapse = " "), time_cap, grid_m, spec_main,
                                   standard_houses[[spec_main$house]], reference_values, T_ref,
                                   code = c("standard_property_value", "standardize", "predict_model"))
  cached(paste0("matched_property_", key, "__", fingerprint), {
    round_coordinates <- function(d) {
      d$coordinate_east <- round(d$coordinate_east / grid_m) * grid_m
      d$coordinate_north <- round(d$coordinate_north / grid_m) * grid_m
      d
    }
    start <- Sys.time()
    model <- mgcv::bam(formula, data = round_coordinates(training),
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
  # The two arms must predict the same held-out sales, each once, at the same
  # prices; otherwise the merge below would silently drop or repeat rows
  key_a <- paste(a$row, a$fold); key_b <- paste(b$row, b$fold)
  if (anyDuplicated(key_a) || anyDuplicated(key_b) || length(key_a) != length(key_b) || !setequal(key_a, key_b)) {
    stop("paired_gain(): the two arms do not hold the same held-out sales once each (", length(key_a), " and ", length(key_b), " rows)")
  }
  if (!is.null(a$price) && !is.null(b$price)) stopifnot(identical(a$price, b$price[match(key_a, key_b)]))
  pair <- merge(a[c("row", "fold", "municipality", "hit", "log_error")], b[c("row", "fold", "hit", "log_error")],
                by = c("row", "fold"), suffixes = c("_a", "_b"))
  both <- !is.na(pair$log_error_a) & !is.na(pair$log_error_b)  # non-positive predictions have no log error
  total <- rowsum(cbind(with = pair$hit_a, without = pair$hit_b, error = ifelse(both, pair$log_error_a - pair$log_error_b, 0), n = 1, n_error = both),
                  pair$municipality)
  set.seed(seed)
  boot <- replicate(draws, { s <- colSums(total[sample(nrow(total), replace = TRUE), ]); s[c("with", "without", "error")] / s[c("n", "n", "n_error")] })
  interval <- function(x) quantile(x, c(0.025, 0.975), names = FALSE)
  gain <- interval(boot["with", ] - boot["without", ]); with <- interval(boot["with", ]); without <- interval(boot["without", ])
  error <- interval(boot["error", ])
  data.frame(n = nrow(pair), without = mean(pair$hit_b), with = mean(pair$hit_a), gain = mean(pair$hit_a - pair$hit_b),
             lower = gain[1], upper = gain[2], without_lower = without[1], without_upper = without[2],
             with_lower = with[1], with_upper = with[2],
             lmape_without = mean(pair$log_error_b[both]), lmape_with = mean(pair$log_error_a[both]),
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
  stopifnot(!anyDuplicated(do.call(paste, near[keys])), !anyDuplicated(do.call(paste, far[keys])))
  far <- far[match(do.call(paste, near[keys]), do.call(paste, far[keys])), ]
  if (anyNA(far$prediction)) stop("blend(): ", sum(is.na(far$prediction)), " predictions of the detailed model have no coarse counterpart")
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

# Each draw resamples municipalities within municipality type. All copies of a
# municipality, and all lots of a development, stay in one fold, so no lot is
# in both training and test. EV_S is taken as given, so uncertainty in the
# property model is not included.
resample_municipalities <- function(draw, data) {
  set.seed(1000 + draw)
  towns <- unlist(lapply(split(data$municipality, data$m), function(x) { u <- unique(x); u[sample.int(length(u), replace = TRUE)] }))
  rows <- split(data$row, data$municipality)
  do.call(rbind, lapply(seq_along(towns), function(i) data[rows[[towns[i]]], ]))
}

resample_folds <- function(sample_data, design, n_folds, seed) {
  fold <- group_folds(sample_data, design_groups(sample_data, design), n_folds, seed)
  stopifnot(all(tapply(fold, sample_data$row, function(f) length(unique(f))) == 1),
            all(tapply(fold, design_groups(sample_data, design), function(f) length(unique(f))) == 1))
  fold
}

# Predictions of one arm for the rows of `test` whose municipality type occurs
# in `training`; the other rows are NA
predict_draw <- function(training, test, k, with_ev) {
  training$m <- factor(training$m)
  keep <- test$m %in% levels(training$m)
  out <- rep(NA_real_, nrow(test))
  if (any(keep)) out[keep] <- predict_matched(training, test[keep, ], k, with_ev)
  out
}

# Refit with the spatial detail of each arm given
refit_draw <- function(draw, data, design, k_without, k_with, n_folds = 5) {
  fingerprint <- input_fingerprint(matched_data(data), design, k_without, k_with, n_folds)
  cached(sprintf("matched_refit_%s_%03d__%s", design, draw, fingerprint), {
    sample_data <- resample_municipalities(draw, data)
    fold <- resample_folds(sample_data, design, n_folds, 2000 + draw)
    hit <- matrix(NA_real_, nrow(sample_data), 2)
    for (i in seq_len(n_folds)) {
      training <- sample_data[fold != i, ]; test <- sample_data[fold == i, ]
      if (nrow(test) == 0) next
      for (arm in 1:2) {
        p <- predict_draw(training, test, c(k_without, k_with)[arm], arm == 2)
        hit[fold == i, arm] <- 100 * (abs(p / test$price - 1) <= 0.2)
      }
    }
    data.frame(draw = draw, without = mean(hit[, 1], na.rm = TRUE), with = mean(hit[, 2], na.rm = TRUE))
  })
}

# Refit and choose the spatial detail of each arm again on inner folds, as in
# Section 11.3
retune_draw <- function(draw, data, design, grid, n_folds = 5, n_inner = 4) {
  fingerprint <- input_fingerprint(matched_data(data), design, as.numeric(grid), n_folds, n_inner)
  cached(sprintf("matched_retune_%s_%03d__%s", design, draw, fingerprint), {
    sample_data <- resample_municipalities(draw, data)
    fold <- resample_folds(sample_data, design, n_folds, 2000 + draw)
    out <- do.call(rbind, lapply(seq_len(n_folds), function(i) {
      training <- sample_data[fold != i, ]; test <- sample_data[fold == i, ]
      inner <- resample_folds(training, design, n_inner, 3000 + 10 * draw + i)
      do.call(rbind, lapply(c(FALSE, TRUE), function(with_ev) {
        error <- vapply(grid, function(k) {
          mean(unlist(lapply(seq_len(n_inner), function(j) {
            test_inner <- training[inner == j, ]
            abs(log(predict_draw(training[inner != j, ], test_inner, k, with_ev) / test_inner$price))
          })), na.rm = TRUE)
        }, numeric(1))
        k <- grid[which.min(error)]
        p <- predict_draw(training, test, k, with_ev)
        data.frame(fold = i, with_ev = with_ev, k = k, hits = sum(100 * (abs(p / test$price - 1) <= 0.2), na.rm = TRUE), n = sum(!is.na(p)))
      }))
    }))
    pm20 <- tapply(out$hits, out$with_ev, sum) / tapply(out$n, out$with_ev, sum)
    data.frame(draw = draw, without = pm20[["FALSE"]], with = pm20[["TRUE"]],
               k_without = paste(out$k[!out$with_ev], collapse = " "), k_with = paste(out$k[out$with_ev], collapse = " "))
  })
}

# Mean and percentile interval of the gain over the draws, next to the
# `estimate` from the original sample for the same pair of models
refit_summary <- function(draws, estimate) {
  gain <- draws$with - draws$without
  data.frame(draws = nrow(draws), estimate = estimate, without_mean = mean(draws$without), with_mean = mean(draws$with), gain_mean = mean(gain),
             lower = quantile(gain, 0.025, names = FALSE), upper = quantile(gain, 0.975, names = FALSE))
}

run_draws <- function(draws, f, ..., workers = matched_workers) {
  if (.Platform$OS.type == "windows") workers <- 1
  out <- parallel::mclapply(seq_len(draws), f, ..., mc.cores = workers, mc.preschedule = FALSE)
  stop_if_failed(out, paste("draw", seq_len(draws)))
  do.call(rbind, out)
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

# ------------------------------------------------------------------------------
# Ratio study
# ------------------------------------------------------------------------------

# Standard measures of the ratio of prediction to price. All predictions count:
# the models compared here are positive by construction.
ratio_measures <- function(prediction, price) {
  stopifnot(all(is.finite(prediction)), all(prediction > 0), all(price > 0))
  r <- prediction / price
  c(pm10 = 100 * mean(abs(r - 1) <= 0.1), pm20 = 100 * mean(abs(r - 1) <= 0.2), median_ratio = median(r),
    cod = 100 * mean(abs(r - median(r))) / median(r), prd = mean(r) / (sum(prediction) / sum(price)))
}

# Measures with (`a`) and without (`b`) EV_S for the same lots, with a paired
# interval for the change. Municipalities are resampled and the fitted models
# are held fixed.
ratio_study <- function(a, b, draws = 999, seed = 6) {
  pair <- merge(a[c("row", "fold", "municipality", "price", "prediction")], b[c("row", "fold", "prediction")], by = c("row", "fold"), suffixes = c("_a", "_b"))
  stopifnot(nrow(pair) == nrow(a), nrow(pair) == nrow(b), !anyDuplicated(pair[c("row", "fold")]))
  with <- ratio_measures(pair$prediction_a, pair$price); without <- ratio_measures(pair$prediction_b, pair$price)
  groups <- split(seq_len(nrow(pair)), factor(pair$municipality, unique(pair$municipality)))
  set.seed(seed)
  change <- replicate(draws, {
    i <- unlist(groups[sample(length(groups), replace = TRUE)])
    ratio_measures(pair$prediction_a[i], pair$price[i]) - ratio_measures(pair$prediction_b[i], pair$price[i])
  })
  data.frame(measure = names(with), n = nrow(pair), without = without, with = with, change = with - without,
             lower = apply(change, 1, quantile, 0.025), upper = apply(change, 1, quantile, 0.975), row.names = NULL)
}

# ------------------------------------------------------------------------------
# Repeated random removal
# ------------------------------------------------------------------------------

# The random removal control at one distance with other random draws
repeated_removal_splits <- function(splits, data, radius, seeds) {
  splits <- Filter(function(s) s$info$radius == radius, splits)
  unlist(lapply(seeds, function(seed) {
    lapply(random_removal_splits(splits, data, seed = seed), function(s) {
      s$key <- sprintf("%s_seed%d", s$key, seed)
      s$info$seed <- seed
      s
    })
  }), recursive = FALSE)
}
