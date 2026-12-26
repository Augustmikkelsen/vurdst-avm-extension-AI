# ------------------------------------------------------------------------------
# Further checks for Paper 2
#
#   Rscript run.R paper2-further
#
# Checks that the paper reports in a sentence or in the appendix. They build on
# the matched experiment (Section 11 of analysis.Rmd) and change none of its
# results. run.R loads the data, the standardized values and `lots_matched`
# first. Every fit is cached, so an interrupted run continues where it stopped.
# Tables go to the output folder of Paper 2.
#
#   stock    further_stock_weighted.csv, further_stock_gain.csv, further_stock_sensitivity.csv,
#            further_distance_bins.csv, further_gain_by_region.csv,
#            further_elasticities.csv
#            accuracy when the held-out lots are weighted so that their distances
#            to other lot sales are those of the housing stock
#   kriged   further_kriged_gain.csv, further_kriged_common.csv,
#            further_kriged_centred.csv, further_kriged_convergence.csv,
#            further_kriged_stock_*.csv, further_covariance.csv (in-sample)
#            the gain from house prices when the residuals of both versions are
#            also interpolated from nearby lot sales
#   pooled   further_pooled.csv
#            one pooled model of house and lot prices instead of two stages
#   halves   further_halves.csv, further_halves_accuracy.csv
#            sampling error in the standard-house price: two property models
#            estimated on separate halves of the house sales (6 GB each)
#   houses   further_house_models.csv
#            the curve with standard-house prices from other house price models,
#            if data/standard_house_on_lots.csv.gz exists
#   learners further_learners.csv, further_learners_stock_*.csv
#            the gain from house prices when lot prices are modelled with a
#            random forest or boosted trees (packages ranger and gbm)
#
# PAPER2_FURTHER_PARTS selects parts, for example "stock,kriged".
# ------------------------------------------------------------------------------

for (f in c("matched_experiment.R", "local_kriging.R", "land_model_extended.R")) source(here::here("R", f), local = globalenv())

further_parts <- strsplit(Sys.getenv("PAPER2_FURTHER_PARTS", "stock,kriged,pooled,halves,houses,learners"), ",")[[1]]
stopifnot(all(further_parts %in% c("stock", "kriged", "pooled", "halves", "houses", "learners")))

designs <- c("random", "development", "municipality")
splits_designs <- unlist(lapply(designs, outer_splits, data = lots_matched), recursive = FALSE)
splits_buffers <- buffer_splits(lots_matched)

# Run `fit` for every split, in parallel, and attach prices and hits
run_further <- function(splits, fit, workers = matched_workers) {
  out <- parallel::mclapply(splits, fit, mc.cores = if (.Platform$OS.type == "windows") 1 else workers, mc.preschedule = FALSE)
  stop_if_failed(out, vapply(splits, `[[`, "", "key"))
  add_outcome(bind_rows(out), lots_matched)
}

# run_splits() for the outer folds and the buffers together (only the buffers have a radius)
run_splits_all <- function(splits) {
  has_radius <- !vapply(splits, function(s) is.null(s$info$radius), logical(1))
  bind_rows(run_splits(splits[!has_radius], lots_matched), run_splits(splits[has_radius], lots_matched))
}

with_identifiers <- function(out, split) {
  cbind(out, obs_id = lots_matched$obs_id[out$row], transaction_key = lots_matched$transaction_key[out$row], as.data.frame(split$info))
}

# ------------------------------------------------------------------------------
# Accuracy weighted to the distances of the housing stock
# ------------------------------------------------------------------------------

# Accuracy at each distance to the nearest lot sale is averaged with the share
# of houses at that distance. Only the distances are weighted: houses may differ
# from the lots that are sold in other ways.
distance_breaks <- c(0, 0.1, 0.2, 0.5, 1, 2, 5, Inf)
distance_bin <- function(d) cut(d, distance_breaks, include.lowest = TRUE)

stock_distance <- nearest_distance(lots_matched, data.frame(east = dataset_properties$coordinate_east / 1000, north = dataset_properties$coordinate_north / 1000))
stock_share <- prop.table(table(distance_bin(stock_distance)))

# Weighted accuracy of several models on the same predictions. `models` is a
# named list of data frames with `id`, `hit`, `log_error` and, in the first of
# them, `distance` and `municipality`. `pairs` gives the models to compare, as
# column numbers. The bootstrap resamples whole municipalities. The weights are
# `share`, one for each level of `bin`, the group of every prediction.
stock_weighted <- function(models, pairs, bin = distance_bin(models[[1]]$distance), share = stock_share, draws = 999, seed = 6) {
  id <- models[[1]]$id
  # Every model must predict exactly the same held-out sales, once each
  for (p in models) stopifnot(!anyDuplicated(p$id), length(p$id) == length(id), setequal(p$id, id))
  hit <- sapply(models, function(p) p$hit[match(id, p$id)])
  error <- sapply(models, function(p) p$log_error[match(id, p$id)])
  town <- factor(models[[1]]$municipality)
  stopifnot(!anyNA(hit), !anyNA(error), !anyNA(bin), identical(levels(bin), names(share)))
  # Sums by distance and municipality, so that a draw is a weighted sum
  count <- table(bin, town)
  weighted <- function(value) {
    sums <- lapply(seq_len(ncol(value)), function(j) xtabs(value[, j] ~ bin + town))
    function(weight) {
      n <- drop(count %*% weight)
      vapply(sums, function(s) sum(share * drop(s %*% weight) / n), numeric(1))
    }
  }
  hit_with <- weighted(hit); error_with <- weighted(error)
  set.seed(seed)
  boot <- replicate(draws, hit_with(tabulate(sample(nlevels(town), replace = TRUE), nlevels(town))))
  # A draw without any municipality that has predictions in some distance band
  # cannot be weighted to the stock. Such draws are left out of the intervals
  # and counted in the column `invalid_draws`.
  invalid <- colSums(!is.finite(boot)) > 0
  boot <- boot[, !invalid, drop = FALSE]
  limits <- function(x) setNames(quantile(x, c(0.025, 0.975), names = FALSE), c("lower", "upper"))
  all_towns <- rep(1, nlevels(town))
  estimate <- hit_with(all_towns)
  list(accuracy = data.frame(model = names(models), pm20 = estimate, lmape = error_with(all_towns), t(apply(boot, 1, limits)),
                             draws = ncol(boot), invalid_draws = sum(invalid)),
       gain = do.call(rbind, lapply(pairs, function(p) {
         data.frame(model = names(models)[p[1]], against = names(models)[p[2]], gain = estimate[p[1]] - estimate[p[2]], t(limits(boot[p[1], ] - boot[p[2], ])),
                    draws = ncol(boot), invalid_draws = sum(invalid))
       })),
       bins = data.frame(distance = levels(bin), stock_share = as.numeric(100 * share), predictions = as.integer(table(bin)),
                         municipalities = rowSums(count > 0), apply(hit, 2, function(h) tapply(h, bin, mean)), check.names = FALSE, row.names = NULL))
}

# All predictions with a distance: the three designs, and the buffers of 0.5 to 5 km
splits_distance <- c(splits_designs, Filter(function(s) s$info$radius > 0, splits_buffers))

if ("stock" %in% further_parts) {

  predictions <- run_splits_all(splits_distance) %>% mutate(id = paste(design, fold, radius, row))
  pick <- function(detail, ev) predictions[predictions$k == detail & predictions$with_ev == ev, ]
  # The range of the blend is the value chosen most often in Section 11.3
  distance_models <- list("Detailed, without house prices" = pick(400, FALSE), "Detailed, with house prices" = pick(400, TRUE),
                          "Medium, without house prices" = pick(100, FALSE), "Medium, with house prices" = pick(100, TRUE),
                          "Coarse, without house prices" = pick(25, FALSE), "Coarse, with house prices" = pick(25, TRUE),
                          "No spatial term, without house prices" = pick(0, FALSE), "No spatial term, with house prices" = pick(0, TRUE),
                          "Combination by distance" = add_outcome(blend(predictions, 0.25), lots_matched))
  further_stock <- stock_weighted(distance_models, pairs = list(c(2, 1), c(4, 3), c(6, 5), c(8, 7), c(9, 1), c(9, 2), c(9, 6), c(6, 1)))
  # The distances of randomly held-out lots, for comparison with the stock
  random_distance <- distance_models[[1]]$distance[distance_models[[1]]$design == "random"]
  further_stock$bins <- cbind(random_lots_share = as.numeric(100 * prop.table(table(distance_bin(random_distance)))), further_stock$bins)
  print(further_stock, digits = 3)
  save_table(further_stock$accuracy, "further_stock_weighted")
  save_table(further_stock$gain, "further_stock_gain")
  save_table(further_stock$bins, "further_distance_bins")

  # Other weights and predictions: without the municipality design, and weights
  # by municipality type and three groups of distance
  chosen <- distance_models[c("Detailed, without house prices", "Coarse, with house prices", "Combination by distance")]
  no_municipality <- lapply(chosen, function(p) p[p$design != "municipality", ])
  by_type <- function(type, d) factor(paste(type, cut(d, c(0, 0.5, 2, Inf), include.lowest = TRUE)))
  type_share <- prop.table(table(by_type(dataset_properties$municipality_type, stock_distance)))
  type_bin <- function(p) by_type(lots_matched$m[p$row], p$distance)
  versions <- list("main" = stock_weighted(chosen, list(c(2, 1), c(3, 1))),
                   "without the municipality design" = stock_weighted(no_municipality, list(c(2, 1), c(3, 1))),
                   "by region and distance" = stock_weighted(chosen, list(c(2, 1), c(3, 1)), type_bin(chosen[[1]]), type_share),
                   "by region and distance, without the municipality design" = stock_weighted(no_municipality, list(c(2, 1), c(3, 1)), type_bin(no_municipality[[1]]), type_share))
  further_stock_sensitivity <- bind_rows(lapply(versions, function(v) {
    cbind(v$gain, without = v$accuracy$pm20[1], with = v$accuracy$pm20[2:3])
  }), .id = "weights")
  # The blend with other ranges
  further_stock_sensitivity <- bind_rows(further_stock_sensitivity, lapply(c(0.1, 0.5, 1, 2), function(range) {
    v <- stock_weighted(c(chosen[1], list("Combination by distance" = add_outcome(blend(predictions, range), lots_matched))), list(c(2, 1)))
    cbind(weights = paste("range", range, "km"), v$gain, without = v$accuracy$pm20[1], with = v$accuracy$pm20[2])
  }))
  print(further_stock_sensitivity, digits = 3)
  save_table(further_stock_sensitivity, "further_stock_sensitivity")

  # The gain by municipality type. The large cities are only three
  # municipalities, too few for a bootstrap interval.
  further_gain_by_region <- bind_rows(lapply(c(0, 25, 100, 400), function(detail) {
    bind_rows(lapply(c("random", "municipality"), function(held_out) {
      w <- pick(detail, TRUE) %>% filter(design == held_out)
      n <- pick(detail, FALSE) %>% filter(design == held_out)
      n <- n[match(w$id, n$id), ]
      stopifnot(!anyNA(n$id))
      bind_rows(lapply(split(seq_len(nrow(w)), as.character(lots_matched$m[w$row])), function(i) {
        sums <- rowsum(cbind(w$hit[i] - n$hit[i], 1), as.character(w$municipality[i]))
        set.seed(6)
        boot <- replicate(999, { draw <- sums[sample(nrow(sums), replace = TRUE), , drop = FALSE]; sum(draw[, 1]) / sum(draw[, 2]) })
        data.frame(k = detail, design = held_out, lots = length(i), municipalities = nrow(sums), without = mean(n$hit[i]), with = mean(w$hit[i]),
                   gain = mean(w$hit[i] - n$hit[i]), lower = quantile(boot, 0.025, names = FALSE), upper = quantile(boot, 0.975, names = FALSE),
                   lmape_without = mean(n$log_error[i]), lmape_with = mean(w$log_error[i]))
      }), .id = "region")
    }))
  }))
  print(further_gain_by_region, digits = 3)
  save_table(further_gain_by_region, "further_gain_by_region")

  # The elasticities of the log-linear curves, estimated on all lots
  elasticity_of <- function(curve, terms) {
    fit <- coef(fit_gamma(paste("price ~", terms, "+", lot_terms), lots_matched))
    fit <- fit[grepl("^x$|:x$", names(fit))]
    data.frame(curve = curve, region = ifelse(names(fit) == "x", "All", gsub("^m|:x$", "", names(fit))), elasticity = unname(fit))
  }
  further_elasticities <- rbind(elasticity_of("national", "x"), elasticity_of("regional levels", "m + x"), elasticity_of("regional levels and elasticities", "m + m:x"))
  print(further_elasticities, digits = 3)
  save_table(further_elasticities, "further_elasticities")
}

# ------------------------------------------------------------------------------
# Residuals interpolated from nearby lot sales, in both versions
# ------------------------------------------------------------------------------

if ("kriged" %in% further_parts) {

  kriged_code <- c(matched_code, "fit_kriged", "predict_kriged", "krige", "kriging_geometry", "nearest_sales",
                   "residual_covariance", "fit_residual_covariance", "predict_residual")

  run_kriged <- function(split, detail = c(25, 400)) {
    training <- lots_matched[split$training, ]; test <- lots_matched[split$test, ]
    cached(paste0("further_kriged_", split$key, "__", input_fingerprint(matched_data(training), matched_data(test), detail, code = kriged_code)), {
      grid <- expand.grid(with_ev = c(FALSE, TRUE), k = detail)
      with_identifiers(do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
        fit <- fit_kriged(matched_formula(training, grid$k[i], grid$with_ev[i]), training)
        p <- predict_kriged(fit, test)
        # "centred": the lot model shifted by the median training residual, without
        # the local correction, to which the kriged prediction reverts far from
        # other lot sales
        data.frame(row = test$row, model = rep(c("matched", "centred"), each = nrow(test)), k = grid$k[i], with_ev = grid$with_ev[i],
                   prediction = c(p$kriged, p$model * exp(fit$centre)),
                   converged = attr(fit$covariance, "fit")[["convergence"]] == 0)
      })), split)
    })
  }

  # Distance from every test lot to the nearest lot used for estimation
  nearest_training <- unlist(lapply(splits_distance, function(s) {
    setNames(nearest_distance(lots_matched[s$training, ], lots_matched[s$test, ]),
             paste(s$info$design, s$info$fold, if (is.null(s$info$radius)) NA else s$info$radius, s$test))
  }))

  kriged <- run_further(splits_distance, run_kriged) %>%
            mutate(id = paste(design, fold, radius, row), distance = nearest_training[id],
                   design = if_else(design == "buffer", sprintf("lots within %s km removed", radius), design))
  further_kriged_gain <- gain_by(kriged, c("design", "k"))
  print(further_kriged_gain[c("design", "k", "n", "without", "with", "gain", "lower", "upper")], digits = 3)
  save_table(further_kriged_gain, "further_kriged_gain")

  # The same comparison without the local correction (the median-centred lot
  # model alone), and how often the covariance fit reached its tolerance
  centred <- kriged %>% filter(model == "centred") %>% mutate(model = "matched")
  further_kriged_centred <- gain_by(centred, c("design", "k"))
  print(further_kriged_centred[c("design", "k", "n", "without", "with", "gain", "lower", "upper")], digits = 3)
  save_table(further_kriged_centred, "further_kriged_centred")
  further_kriged_convergence <- kriged %>% filter(model == "matched") %>% distinct(design, fold, radius, k, with_ev, converged) %>%
                                count(design, k, with_ev, converged)
  print(further_kriged_convergence)
  save_table(further_kriged_convergence, "further_kriged_convergence")
  kriged <- kriged %>% filter(model == "matched")

  pick <- function(detail, ev) kriged[kriged$k == detail & kriged$with_ev == ev, ]
  further_kriged_stock <- stock_weighted(list("Coarse, without house prices" = pick(25, FALSE), "Coarse, with house prices" = pick(25, TRUE),
                                              "Detailed, without house prices" = pick(400, FALSE), "Detailed, with house prices" = pick(400, TRUE)),
                                         pairs = list(c(2, 1), c(4, 3), c(2, 3)))
  print(further_kriged_stock, digits = 3)
  save_table(further_kriged_stock$accuracy, "further_kriged_stock_weighted")
  save_table(further_kriged_stock$gain, "further_kriged_stock_gain")

  # Residual variance by source. The nugget is the variation between lots sold
  # at the same place and time. Estimated on all lots, so this table is an
  # in-sample description; no prediction uses it.
  further_covariance <- cached(paste0("further_covariance__", input_fingerprint(matched_data(lots_matched), code = kriged_code)), {
    do.call(rbind, lapply(c(0, 25, 400), function(k) {
      cbind(k = k, as.data.frame(as.list(fit_kriged(matched_formula(lots_matched, k, TRUE), lots_matched)$covariance)))
    }))
  }) %>% mutate(sd_total = sqrt(s1 + s2 + nugget), sd_nugget = sqrt(nugget))
  print(further_covariance, digits = 3)
  save_table(further_covariance, "further_covariance")

  # The same gain when both versions use one covariance. The covariance is
  # estimated in each split on the training lots only, from the residuals of
  # the version with EV_S, and then used for both versions on that split's test
  # lots. (Until 26 December it was estimated once on all lots, test lots
  # included.)
  run_kriged_common <- function(split, detail = c(25, 400)) {
    training <- lots_matched[split$training, ]; test <- lots_matched[split$test, ]
    cached(paste0("further_kriged_common_training_", split$key, "__", input_fingerprint(matched_data(training), matched_data(test), detail, code = kriged_code)), {
      inside <- clamp_areas(test, training)
      with_identifiers(do.call(rbind, lapply(detail, function(k) {
        models <- lapply(c(FALSE, TRUE), function(ev) fit_gamma(matched_formula(training, k, ev), training))
        residuals <- lapply(models, function(m) log(training$price / predict_response(m, training)))
        common <- fit_residual_covariance(training, residuals[[2]] - median(residuals[[2]]))
        do.call(rbind, lapply(1:2, function(a) {
          centre <- median(residuals[[a]])
          correction <- centre + predict_residual(training, residuals[[a]] - centre, inside, common)$residual
          data.frame(row = test$row, model = "matched", k = k, with_ev = a == 2,
                     prediction = predict_response(models[[a]], inside) * exp(correction),
                     converged = attr(common, "fit")[["convergence"]] == 0)
        }))
      })), split)
    })
  }
  further_kriged_common <- gain_by(run_further(splits_designs, run_kriged_common), c("design", "k"))
  print(further_kriged_common[c("design", "k", "without", "with", "gain", "lower", "upper")], digits = 3)
  save_table(further_kriged_common, "further_kriged_common")
}

# ------------------------------------------------------------------------------
# One pooled model of house and lot prices
# ------------------------------------------------------------------------------

# House and lot prices share the effects of location, and houses have terms for
# the building. The pooled model thus assumes that location changes house prices
# and lot prices by the same percentage. "Pooled, own lot map" adds a coarse map
# of the difference between the two. All houses near the held-out lots stay in.
if ("pooled" %in% further_parts) {

  pooled_houses <- 100000
  building_smooths <- c(living_space = 10, year_built = 10, year_rebuilt = 10)
  building_factors <- c("house_type", "roof_type", "wall_type", "heating_type")

  set.seed(31)
  houses <- dataset_property_sales_cv %>%
            slice_sample(n = min(pooled_houses, nrow(dataset_property_sales_cv))) %>%
            transmute(row = NA_integer_, price = sales_price, t = sales_date_numeric,
                      m = factor(as.character(municipality_type), levels = municipality_type_levels),
                      east = coordinate_east / 1000, north = coordinate_north / 1000, floor_area, rest_area,
                      coverage_missing = factor(coverage_missing, levels = levels(lots_matched$coverage_missing)),
                      across(all_of(c(amenity_variables, names(building_smooths), "number_of_bathrooms")), as.numeric),
                      across(all_of(building_factors), as.factor), kind = "House")
  # Every lot gets the same building
  lots_pooled <- lots_matched %>% mutate(kind = "Lot")
  for (v in c(names(building_smooths), "number_of_bathrooms")) lots_pooled[[v]] <- median(houses[[v]])
  for (v in building_factors) lots_pooled[[v]] <- factor(levels(houses[[v]])[1], levels = levels(houses[[v]]))

  set_kind <- function(data) data %>% mutate(kind = factor(kind, levels = c("House", "Lot")), lot_map = ordered(kind))
  houses <- set_kind(houses); lots_pooled <- set_kind(lots_pooled)

  # The building terms are constant for lots, so they only shift the level of
  # `kind`. An ordered factor makes the second map a difference from the first.
  pooled_formula <- function(training, own_map) {
    paste("price ~ kind * m + kind * coverage_missing + s(t, by = kind, k = 10) + s(floor_area, by = kind, k = 6) + s(rest_area, by = kind, k = 6) +",
          amenity_terms(training), "+ s(east, north, k = 400) +",
          paste0("s(", names(building_smooths), ", k = ", building_smooths, ")", collapse = " + "),
          "+ number_of_bathrooms +", paste(building_factors, collapse = " + "),
          if (own_map) "+ s(east, north, by = lot_map, k = 25)")
  }

  run_pooled <- function(split) {
    lot_rows <- lots_pooled[split$training, names(houses)]; test <- lots_pooled[split$test, ]
    cached(paste0("further_pooled_", split$key, "__", input_fingerprint(lot_rows, test, houses, code = c(matched_code, "pooled_formula"))), {
      training <- rbind(lot_rows, houses)
      inside <- clamp_areas(test, lot_rows)
      pooled <- sapply(c(FALSE, TRUE), function(own) predict_response(fit_gamma(pooled_formula(training, own), training), inside))
      only <- predict_matched(lots_matched[split$training, ], lots_matched[split$test, ], 400, FALSE)
      curve <- predict_curve(lots_matched[split$training, ], lots_matched[split$test, ], "loglinear_levels")
      with_identifiers(data.frame(row = test$row, model = rep(c("lots only", "pooled", "pooled, own lot map", "curve"), each = nrow(test)),
                                  prediction = c(only, pooled, curve)), split)
    })
  }

  pooled <- run_further(splits_designs, run_pooled, workers = min(matched_workers, 3))
  further_pooled <- do.call(rbind, lapply(designs, function(d) {
    p <- pooled[pooled$design == d, ]
    do.call(rbind, lapply(c("pooled", "pooled, own lot map", "curve"), function(v) {
      cbind(design = d, model = v, paired_gain(p[p$model == v, ], p[p$model == "lots only", ]))
    }))
  }))
  print(further_pooled[c("design", "model", "without", "with", "gain", "lower", "upper")], digits = 3)
  save_table(further_pooled, "further_pooled")
}

# ------------------------------------------------------------------------------
# Sampling error in the standard-house price
# ------------------------------------------------------------------------------

# Two property models from separate halves of the properties, so that their
# errors are independent. Half their squared difference is the sampling variance
# of one of them, and a quarter is close to that of the model with all sales.
# The Tweedie power is fixed, because fits that also estimate it do not always
# converge on half of the data.
if ("halves" %in% further_parts) {

  half_property_x <- function(half, power = 1.9) {
    set.seed(12)
    ids <- unique(dataset_property_sales_cv$id)
    first <- dataset_property_sales_cv$id %in% ids[sample(length(ids), floor(length(ids) / 2))]
    training <- dataset_property_sales_cv[if (half == 1) first else !first, ]
    formula <- make_gam2_formula(k_spatial, k_other, reference_values)
    fingerprint <- input_fingerprint(training, dataset_lot_sales_cv, power, paste(deparse(formula), collapse = " "), spec_main, standard_houses,
                                     code = c("standard_property_value", "standardize", "predict_model"))
    cached(sprintf("further_half_%d__%s", half, fingerprint), {
      training <- training %>% mutate(across(c(coordinate_east, coordinate_north), ~ round(.x / 500) * 500))
      model <- mgcv::bam(formula, data = training, family = Tweedie(p = power, link = "log"), method = "fREML", discrete = 1e6,
                         control = mgcv::gam.control(epsilon = 1e-4))
      stopifnot(model$converged)
      predict_model(model, standardize(dataset_lot_sales_cv, spec_main$house, spec_main$lot_size, spec_main$time), type = "link", discrete = FALSE)
    })
  }
  halves <- parallel::mclapply(1:2, half_property_x, mc.cores = if (.Platform$OS.type == "windows") 1 else matched_property_workers, mc.preschedule = FALSE)
  stop_if_failed(halves, c("first half", "second half"))
  a <- halves[[1]]; b <- halves[[2]]; both <- (a + b) / 2

  controls <- model.matrix(~ m + poly(t, 3) + log(floor_area) + log(rest_area) + coverage_missing, lots_matched)
  # Elasticity by least squares on the mean of the two, and with each half as
  # the instrument for the other, which removes the effect of sampling error
  elasticities <- function(rows, columns = seq_len(ncol(controls))) {
    r <- lm.fit(controls[rows, columns, drop = FALSE], cbind(log(lots_matched$price), a, b, both)[rows, ])$residuals
    c(least_squares = sum(r[, 1] * r[, 4]) / sum(r[, 4]^2), instrumented = sum(r[, 1] * (r[, 2] + r[, 3])) / (2 * sum(r[, 2] * r[, 3])))
  }
  rows_by_town <- split(seq_len(nrow(lots_matched)), lots_matched$municipality)
  set.seed(1)
  draws <- replicate(499, elasticities(unlist(rows_by_town[sample(length(rows_by_town), replace = TRUE)])))
  estimate <- elasticities(seq_len(nrow(lots_matched)))
  noise <- sqrt(tapply((a - b)^2, lots_matched$m, mean) / 4)
  row <- function(quantity, value, draws = NA) data.frame(quantity = quantity, value = value, lower = quantile(draws, 0.025, names = FALSE, na.rm = TRUE), upper = quantile(draws, 0.975, names = FALSE, na.rm = TRUE))
  further_halves <- rbind(row("elasticity, least squares", estimate[[1]], draws[1, ]), row("elasticity, instrumented", estimate[[2]], draws[2, ]),
                          row("difference", estimate[[2]] - estimate[[1]], draws[2, ] - draws[1, ]),
                          row("sampling error in log EV_S, all lots", sqrt(mean((a - b)^2) / 4)),
                          do.call(rbind, lapply(names(noise), function(m) row(paste("sampling error in log EV_S,", m), noise[[m]]))),
                          row("correlation of the mean with the main EV_S", cor(both, lots_matched$x)))
  print(further_halves, digits = 3, row.names = FALSE)
  save_table(further_halves, "further_halves")

  halves_accuracy <- bind_rows(lapply(list(main = lots_matched$x, half1 = a, half2 = b), function(x) {
    bind_rows(run_splits(lapply(splits_designs, function(s) c(s, list(x = x))), lots_matched, spatial_grid = c(0, 25)))
  }), .id = "x") %>% filter(with_ev) %>% group_by(design, k, x) %>% summarise(pm20 = mean(hit), lmape = mean(log_error), .groups = "drop")
  print(as.data.frame(halves_accuracy), digits = 3)
  save_table(halves_accuracy, "further_halves_accuracy")
}

# ------------------------------------------------------------------------------
# Standard-house prices from other house price models
# ------------------------------------------------------------------------------

# One column of log standard-house prices per model, one row per lot sale
file_house_models <- file.path(dir_data, "standard_house_on_lots.csv.gz")

# Skipped with a message when the file is missing, unless the part was asked
# for by name in PAPER2_FURTHER_PARTS: then the run stops.
if ("houses" %in% further_parts && !file.exists(file_house_models)) {
  if (nzchar(Sys.getenv("PAPER2_FURTHER_PARTS"))) stop(file_house_models, " not found, and the part 'houses' was asked for")
  message(file_house_models, " not found; the part 'houses' is skipped")
}
if ("houses" %in% further_parts && file.exists(file_house_models)) {

  other_x <- read.csv(file_house_models)
  # One row per lot sale, in the order of lots_matched. If the file carries a
  # transaction key, it must match too.
  stopifnot(nrow(other_x) == nrow(lots_matched), identical(as.numeric(other_x$row), as.numeric(lots_matched$row)),
            is.null(other_x$transaction_key) || identical(other_x$transaction_key, lots_matched$transaction_key),
            all(vapply(other_x[setdiff(names(other_x), c("row", "transaction_key"))], function(v) all(is.finite(v)), logical(1))))
  other_x$transaction_key <- NULL
  other_x <- c(list(main = lots_matched$x), as.list(other_x[setdiff(names(other_x), c("row", "paper1_gam"))]))
  versions <- expand.grid(split = seq_along(splits_designs), x = names(other_x), stringsAsFactors = FALSE)
  house_models <- parallel::mclapply(seq_len(nrow(versions)), function(i) {
    split <- splits_designs[[versions$split[i]]]
    data <- lots_matched; data$x <- other_x[[versions$x[i]]]
    training <- data[split$training, ]; test <- data[split$test, ]
    cached(paste0("further_house_models_", split$key, "_", versions$x[i], "__", input_fingerprint(matched_data(training), matched_data(test))), {
      with_identifiers(data.frame(row = test$row, model = rep(c("curve", "coarse"), each = nrow(test)), x = versions$x[i],
                                  prediction = c(predict_curve(training, test, "loglinear_levels"), predict_matched(training, test, 25, TRUE))), split)
    })
  }, mc.cores = if (.Platform$OS.type == "windows") 1 else matched_workers, mc.preschedule = FALSE)
  stop_if_failed(house_models, paste(versions$split, versions$x))
  house_models <- add_outcome(bind_rows(house_models), lots_matched)
  further_house_models <- do.call(rbind, lapply(split(house_models, house_models[c("design", "model", "x")], drop = TRUE), function(p) {
    reference <- house_models[house_models$design == p$design[1] & house_models$model == p$model[1] & house_models$x == "main", ]
    cbind(p[1, c("design", "model", "x")], paired_gain(p, reference))
  })) %>% rename(main = without, other = with)
  print(further_house_models[c("design", "model", "x", "main", "other", "gain", "lower", "upper")], digits = 3, row.names = FALSE)
  save_table(further_house_models, "further_house_models")
}

# ------------------------------------------------------------------------------
# Lot prices modelled with tree-based learners
# ------------------------------------------------------------------------------

# The matched comparison with other models of lot prices. Both versions know the
# region, the date, the lot, the amenities and the coordinates, and the settings
# are fixed in advance.
learner_packages <- c("ranger", "gbm")
has_learners <- all(vapply(learner_packages, requireNamespace, logical(1), quietly = TRUE))
if ("learners" %in% further_parts && !has_learners) message("Packages ranger and gbm are needed; the part 'learners' is skipped")
if ("learners" %in% further_parts && has_learners) {

  learner_variables <- c("m", "t", "floor_area", "rest_area", "coverage_missing", amenity_variables, "east", "north")
  predict_forest <- function(training, test, variables) {
    fit <- ranger::ranger(y = log(training$price), x = training[variables], num.trees = 500, seed = 1, num.threads = 1,
                          respect.unordered.factors = "order")
    exp(predict(fit, test[variables], num.threads = 1)$predictions)
  }
  predict_boosted <- function(training, test, variables) {
    set.seed(1)
    training$log_price <- log(training$price)
    fit <- gbm::gbm(reformulate(variables, "log_price"), data = training, distribution = "laplace", n.trees = 600,
                    interaction.depth = 6, shrinkage = 0.05, bag.fraction = 0.6, n.minobsinnode = 10, n.cores = 1)
    exp(predict(fit, test, n.trees = 600))
  }
  run_learners <- function(split) {
    training <- lots_matched[split$training, ]; test <- lots_matched[split$test, ]
    cached(paste0("further_learners_", split$key, "__", input_fingerprint(matched_data(training), matched_data(test), learner_variables,
                                                                          code = c("predict_forest", "predict_boosted"))), {
      grid <- expand.grid(with_ev = c(FALSE, TRUE), learner = c("forest", "boosted"), stringsAsFactors = FALSE)
      with_identifiers(do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
        learn <- if (grid$learner[i] == "forest") predict_forest else predict_boosted
        data.frame(row = test$row, model = "matched", learner = grid$learner[i], with_ev = grid$with_ev[i],
                   prediction = learn(training, test, c(learner_variables, if (grid$with_ev[i]) "x")))
      })), split)
    })
  }

  learned <- run_further(splits_distance, run_learners)
  further_learners <- gain_by(learned %>% mutate(design = if_else(design == "buffer", sprintf("lots within %s km removed", radius), design)),
                              c("design", "learner"))
  print(further_learners[c("design", "learner", "n", "without", "with", "gain", "lower", "upper")], digits = 3)
  save_table(further_learners, "further_learners")

  # Weighted to the distances of the housing stock
  learned <- learned %>% mutate(id = paste(design, fold, radius, row))
  learned$distance <- unlist(lapply(splits_distance, function(s) {
    setNames(nearest_distance(lots_matched[s$training, ], lots_matched[s$test, ]),
             paste(s$info$design, s$info$fold, if (is.null(s$info$radius)) NA else s$info$radius, s$test))
  }))[learned$id]
  pick <- function(name, ev) learned[learned$learner == name & learned$with_ev == ev, ]
  further_learners_stock <- stock_weighted(list("Forest, without house prices" = pick("forest", FALSE), "Forest, with house prices" = pick("forest", TRUE),
                                                "Boosted trees, without house prices" = pick("boosted", FALSE), "Boosted trees, with house prices" = pick("boosted", TRUE)),
                                           pairs = list(c(2, 1), c(4, 3)))
  print(further_learners_stock, digits = 3)
  save_table(further_learners_stock$accuracy, "further_learners_stock_weighted")
  save_table(further_learners_stock$gain, "further_learners_stock_gain")
}
