# ------------------------------------------------------------------------------
# Residual, hybrid and vacant-lot models compared (Paper 2)
#
#   Rscript run.R paper2-comparison
#
# run.R loads the data, the standardized values and `lots_matched` first. The
# script builds on the matched experiment (Section 11 of analysis.Rmd) and
# changes none of its results. Every table goes to the output folder of Paper 2.
#
#   builder    comparison_builder.csv, comparison_builder_per_m2.csv
#              an additive model of house sales that separates land from building
#   models     comparison_models.csv, comparison_contrasts.csv, comparison_bins.csv,
#              comparison_chosen_value.csv, comparison_mixture.csv, comparison_sensitivity.csv
#              accuracy of every model on the same held-out lots
#   stock      comparison_stock.csv, comparison_house_by_year.csv, comparison_age.csv
#              land values and implied building values for the housing stock
#   stability  comparison_stability.csv
#              variation when a quarter of the house sales, of the lot sales, or
#              of both is left out
#   windows    comparison_windows.csv, comparison_elasticities.csv
#              recalibration on moving windows of six years of lot sales
#
# PAPER2_COMPARISON_PARTS selects parts. `models` needs `builder`.
# ------------------------------------------------------------------------------

for (f in c("matched_experiment.R", "standard_house.R")) source(here::here("R", f), local = globalenv())

comparison_parts <- strsplit(Sys.getenv("PAPER2_COMPARISON_PARTS", "builder,models,stock,stability,windows"), ",")[[1]]
stopifnot(all(comparison_parts %in% c("builder", "models", "stock", "stability", "windows")))
regions <- municipality_type_levels
blend_range <- 0.25   # km, fixed (not tuned)
draws <- 999

in_parallel <- function(x, f, workers = matched_workers) {
  out <- parallel::mclapply(x, f, mc.cores = if (.Platform$OS.type == "windows") 1 else workers, mc.preschedule = FALSE)
  stop_if_failed(out, as.character(seq_along(x)))
  out
}
# Every land-value model must converge and give finite predictions
fit_checked <- function(formula, data) {
  g <- fit_gamma(formula, data)
  if (!isTRUE(g$converged)) stop("Model did not converge: ", formula)
  g
}
predict_checked <- function(model, data, block = 40000) {
  out <- numeric(nrow(data))
  for (i in split(seq_len(nrow(data)), ceiling(seq_len(nrow(data)) / block))) out[i] <- predict_response(model, data[i, ])
  stopifnot(all(is.finite(out)))
  out
}

# The property model's price index by municipality type, relative to T_ref: the
# ratio of the standard-house price at the sale date to that at T_ref
x_T <- log(ensemble_ev(ev_lots, spec_stock))
price_index <- setNames(lapply(regions, function(r) {
  i <- lots_matched$m == r
  a <- aggregate(y ~ t, data.frame(t = lots_matched$t[i], y = (lots_matched$x - x_T)[i]), mean)
  splinefun(a$t, a$y, "natural")
}), regions)
date_range <- range(lots_matched$t)
log_index <- function(m, t) {
  out <- numeric(length(t)); t <- pmin(pmax(t, date_range[1] + 0.02), date_range[2] - 0.02)
  for (r in regions) { i <- as.character(m) == r; out[i] <- price_index[[r]](t[i]) }
  out
}
stopifnot(max(abs(log_index(lots_matched$m, lots_matched$t) - (lots_matched$x - x_T))) < 0.005)

# ------------------------------------------------------------------------------
# Additive model of house prices: price at 2024 prices = land + living space x
# building value per m2. The land value is the prediction at a living space of
# zero. Weighted least squares with weights 1/X^2, so that errors count roughly
# in per cent. X is the standard-house price, which is known before the fit.
# ------------------------------------------------------------------------------

house_factors <- c("house_type", "roof_type", "wall_type", "heating_type")
builder_data <- function(data) {
  data <- as.data.frame(data)
  data$m <- factor(as.character(data$municipality_type), levels = regions)
  data$east <- data$coordinate_east / 1000; data$north <- data$coordinate_north / 1000
  data
}
set_space <- function(data, space) {
  data$S <- space
  for (r in regions) data[[paste0("S_", make.names(r))]] <- space * (as.character(data$m) == r)
  data
}
builder_formula <- function(by_region) {
  distances <- setdiff(amenity_variables, c(view_variables, "forest_size"))
  building <- if (by_region) paste(sprintf("s(year_built, by = S_%s, k = 8)", make.names(regions)), collapse = " + ") else "s(year_built, by = S, k = 10)"
  as.formula(paste("price_T ~ m + s(east, north, k = 1500) + s(lot_size, by = m, k = 6) +",
                   paste0("s(", distances, ", k = 8)", collapse = " + "),
                   "+ s(ocean_view, k = 5) + s(lake_view, k = 5) + s(forest_size, k = 8) +", building,
                   "+ s(year_rebuilt, by = S, k = 5) + S:number_of_bathrooms +", paste0("S:", house_factors, collapse = " + ")), env = globalenv())
}
if ("builder" %in% comparison_parts) {
  sales <- builder_data(dataset_property_sales_cv)
  stopifnot(identical(ev_property_sales$obs_id, dataset_property_sales_cv$obs_id))
  X_sales <- ensemble_ev(ev_property_sales, spec_stock)
  index_sales <- exp(log_index(sales$m, sales$sales_date_numeric))
  sales$price_T <- sales$sales_price / index_sales
  sales$w <- X_sales^-2 / mean(X_sales^-2)
  sales <- set_space(sales, sales$living_space)
  lots <- builder_data(dataset_lot_sales_cv); stopifnot(identical(lots$obs_id, lots_matched$obs_id))
  reference <- standard_houses$reference
  as_reference <- function(data, year = reference$year_built) {
    for (v in names(reference)) data[[v]] <- if (v %in% house_factors) factor(reference[[v]], levels = levels(sales[[v]])) else reference[[v]]
    data$year_built <- year
    data
  }
  years <- c(1920, 1950, 1970, 1990, 2005, 2020)
  fold <- dataset_property_sales_cv$validation_set
  # Exact fit. With discrete = TRUE, mgcv would round the locations of the houses
  # to a grid of 100 x 100 cells, which are several kilometres wide.
  fit_builder <- function(by_region, rows = seq_len(nrow(sales))) {
    g <- mgcv::bam(builder_formula(by_region), data = sales[rows, ], weights = w, method = "fREML")
    if (!isTRUE(g$converged)) stop("The additive model did not converge")
    g
  }
  builder_key <- input_fingerprint(sales, lots, fold, years, reference, code = c("builder_formula", "fit_builder"))
  builder <- in_parallel(c(national = FALSE, regional = TRUE), function(by_region) cached(paste0("comparison_builder_all_", if (by_region) "regional" else "national", "__", builder_key), {
    g <- fit_builder(by_region)
    zero <- set_space(as_reference(lots), 0)
    land <- as.numeric(predict(g, zero))
    # At a living space of zero the other building characteristics cannot matter
    other <- zero; other$year_built <- 2015; other$number_of_bathrooms <- 3; other$wall_type <- factor(levels(sales$wall_type)[1], levels = levels(sales$wall_type))
    stopifnot(max(abs(as.numeric(predict(g, other)) - land)) < 1e-3)
    per_m2 <- do.call(rbind, lapply(regions, function(r) {
      d <- as_reference(lots[rep(which(lots$m == r)[1], length(years)), ], years)
      value <- predict(g, set_space(d, reference$living_space)) - predict(g, set_space(d, 0))
      data.frame(by_region, region = r, year_built = years, per_m2 = as.numeric(value) / reference$living_space)
    }))
    list(land = land * exp(log_index(lots$m, lots$sales_date_numeric)), per_m2 = per_m2, edf = sum(g$edf))
  }), workers = min(2, matched_workers))
  # Accuracy for house sales that were not used, on the folds of Paper 1
  held_out <- expand.grid(fold = sort(unique(fold)), by_region = c(FALSE, TRUE))
  held_out_hits <- in_parallel(seq_len(nrow(held_out)), function(j) {
    test <- which(fold == held_out$fold[j])
    p <- cached(paste0("comparison_builder_fold_", held_out$fold[j], if (held_out$by_region[j]) "_regional" else "_national", "__", builder_key),
                as.numeric(predict(fit_builder(held_out$by_region[j], which(fold != held_out$fold[j])), sales[test, ], block.size = 5000))) * index_sales[test]
    data.frame(by_region = held_out$by_region[j], hit = 100 * (abs(p / sales$sales_price[test] - 1) <= 0.2), nonpositive = 100 * (p <= 0))
  }, workers = min(2, matched_workers))
  held_out_hits <- do.call(rbind, held_out_hits)
  save_table(do.call(rbind, lapply(c(FALSE, TRUE), function(b) {
    h <- held_out_hits[held_out_hits$by_region == b, ]; stopifnot(nrow(h) == nrow(sales))
    land <- builder[[if (b) "regional" else "national"]]$land
    data.frame(by_region = b, house_pm20_held_out = mean(h$hit), house_nonpositive = mean(h$nonpositive),
               lot_pm20 = 100 * mean(abs(land / lots_matched$price - 1) <= 0.2), lot_nonpositive = 100 * mean(land <= 0), edf = builder[[if (b) "regional" else "national"]]$edf)
  })), "comparison_builder")
  save_table(rbind(builder$national$per_m2, builder$regional$per_m2), "comparison_builder_per_m2")
  saveRDS(lapply(builder, `[[`, "land"), file.path(dir_cache, "comparison_builder_land.rds"))
  rm(sales, builder); gc()
}

# ------------------------------------------------------------------------------
# Accuracy on the same held-out lots
# ------------------------------------------------------------------------------

if ("models" %in% comparison_parts) {
  designs <- c("random", "development", "municipality")
  splits_all <- c(unlist(lapply(designs, outer_splits, data = lots_matched), recursive = FALSE),
                  Filter(function(s) s$info$radius > 0, buffer_splits(lots_matched)))
  forms <- c("unit", "linear", "loglinear", "loglinear_levels", "smooth")
  with_radius <- function(p) { if (is.null(p$radius)) p$radius <- 0; p }
  # Each split carries different columns in `info`, so designs and buffers run separately
  is_buffer <- vapply(splits_all, function(s) !is.null(s$info$radius), logical(1))
  run_both <- function(f) dplyr::bind_rows(with_radius(f(splits_all[!is_buffer])), with_radius(f(splits_all[is_buffer])))
  matched <- run_both(function(s) run_splits(s, lots_matched))
  matched <- matched[matched$model == "matched", ]
  matched$model <- paste0(ifelse(matched$with_ev, "H", "V"), matched$k)
  relabel <- function(s) lapply(s, function(z) { z$key <- paste0("curves_", z$key); z })
  curves <- run_both(function(s) run_splits(relabel(s), lots_matched, spatial_grid = NULL, curves = forms))
  keep <- c("row", "design", "fold", "radius", "distance", "model", "prediction")
  p <- rbind(matched[keep], curves[keep])
  base <- unique(p[c("row", "design", "fold", "radius", "distance")])

  # Residual model with an assumed value K of the standard house, indexed by 2 %
  # a year. K is the same for all lots, or the best value on the training lots.
  K_grid <- seq(0.5, 1.5, 0.05)
  residual <- function(K, rows) exp(lots_matched$x[rows]) - K * 1e6 * 1.02^(lots_matched$t[rows] - T_ref)
  hits_K <- sapply(K_grid, function(K) abs(residual(K, seq_len(nrow(lots_matched))) / lots_matched$price - 1) <= 0.2)
  chosen <- do.call(rbind, lapply(splits_all, function(s) data.frame(design = s$info$design, fold = s$info$fold, radius = if (is.null(s$info$radius)) 0 else s$info$radius,
                                                                    K = K_grid[which.max(colMeans(hits_K[s$training, ]))])))
  K_row <- chosen$K[match(paste(base$design, base$fold, base$radius), paste(chosen$design, chosen$fold, chosen$radius))]
  add <- function(name, value) cbind(base, model = name, prediction = value)[keep]
  for (K in c(0.5, 0.75, 1, 1.25, 1.5)) p <- rbind(p, add(sprintf("residual_%.2f", K), residual(K, base$row)))
  p <- rbind(p, add("residual_trained", residual(K_row, base$row)))
  land <- readRDS(file.path(dir_cache, "comparison_builder_land.rds"))
  for (b in names(land)) p <- rbind(p, add(paste0("additive_", b), land[[b]][base$row]))

  # Every model must predict the same held-out lots, once each
  id <- function(d) paste(d$row, d$design, d$fold, d$radius)
  key <- sort(id(base))
  same_lots <- function(p) for (q in split(p, p$model)) stopifnot(!anyDuplicated(id(q)), identical(sort(id(q)), key), all(is.finite(q$prediction)))
  same_lots(p)
  near <- p[p$model == "V400", ]; far <- p[p$model == "H25", ]
  far <- far$prediction[match(id(near), id(far))]
  weight <- exp(-near$distance / blend_range)
  near$prediction <- exp(weight * log(near$prediction) + (1 - weight) * log(far)); near$model <- "blend"
  p <- rbind(p, near); same_lots(p)

  p$price <- lots_matched$price[p$row]; p$municipality <- lots_matched$municipality[p$row]
  p$ratio <- p$prediction / p$price
  p$hit <- 100 * (abs(p$ratio - 1) <= 0.2)
  p$log_error <- ifelse(p$prediction > 0, abs(log(pmax(p$ratio, 1e-12))), NA)   # undefined for land values of zero or less
  breaks <- c(0, 0.1, 0.2, 0.5, 1, 2, 5, Inf)
  p$bin <- cut(p$distance, breaks, include.lowest = TRUE)
  stock_distance <- nearest_distance(lots_matched, data.frame(east = dataset_properties$coordinate_east / 1000, north = dataset_properties$coordinate_north / 1000))
  share <- prop.table(table(cut(stock_distance, breaks, include.lowest = TRUE)))
  standardized <- function(value, bin) sum(share * tapply(value, bin, mean, na.rm = TRUE))

  accuracy_table <- do.call(rbind, lapply(split(p, p$model), function(q) rbind(
    do.call(rbind, lapply(designs, function(d) {
      z <- q[q$design == d, ]; middle <- median(z$ratio)
      data.frame(model = z$model[1], test = d, pm20 = mean(z$hit), lmape = mean(z$log_error, na.rm = TRUE), cod = 100 * mean(abs(z$ratio - middle)) / middle,
                 prd = mean(z$ratio) / (sum(z$prediction) / sum(z$price)), median = middle, nonpositive = 100 * mean(z$prediction <= 0))
    })),
    data.frame(model = q$model[1], test = "stock", pm20 = standardized(q$hit, q$bin), lmape = standardized(q$log_error, q$bin), cod = NA, prd = NA, median = NA,
               nonpositive = standardized(100 * (q$prediction <= 0), q$bin)))))
  save_table(accuracy_table, "comparison_models")
  save_table(chosen, "comparison_chosen_value")

  # Paired differences; whole municipalities are resampled and the fits held fixed
  towns <- sort(unique(p$municipality)); set.seed(20261229)
  resampled <- sapply(seq_len(draws), function(b) tabulate(sample(length(towns), replace = TRUE), length(towns)))
  sums <- function(q, by_bin) {
    bin <- if (by_bin) q$bin else factor(rep(1, nrow(q)))
    town <- factor(q$municipality, towns)
    list(hit = xtabs(q$hit ~ bin + town), n = table(bin, town))
  }
  difference <- function(a, b, test) {
    pick <- function(m) p[p$model == m & (if (test == "stock") TRUE else if (test %in% levels(p$bin)) p$bin == test else p$design == test), ]
    qa <- pick(a); qb <- pick(b); qb <- qb[match(id(qa), id(qb)), ]; stopifnot(!anyNA(qb$hit))
    s <- if (test == "stock") share else 1
    sa <- sums(qa, test == "stock"); sb <- sums(qb, test == "stock")
    stat <- function(w) sum(s * drop((sa$hit - sb$hit) %*% w) / drop(sa$n %*% w))
    boot <- apply(resampled, 2, stat); ok <- is.finite(boot); q <- quantile(boot[ok], c(0.025, 0.975), names = FALSE)
    data.frame(a = a, b = b, test = test, diff = stat(rep(1, length(towns))), lower = q[1], upper = q[2], lots = length(unique(qa$row)), draws = sum(ok))
  }
  pairs <- list(c("H25", "residual_1.00"), c("H25", "residual_trained"), c("H25", "unit"), c("H25", "V400"), c("H25", "H0"), c("H25", "additive_national"), c("H25", "additive_regional"),
                c("H0", "V0"), c("H0", "residual_1.00"), c("H0", "loglinear_levels"), c("linear", "unit"), c("loglinear_levels", "residual_1.00"), c("loglinear_levels", "unit"),
                c("H400", "V400"), c("blend", "V400"), c("blend", "residual_1.00"), c("blend", "residual_trained"), c("blend", "H25"), c("blend", "additive_regional"), c("residual_1.00", "additive_regional"))
  save_table(do.call(rbind, in_parallel(pairs, function(q) do.call(rbind, lapply(c(designs, "stock"), function(t) difference(q[1], q[2], t))))), "comparison_contrasts")
  bins <- do.call(rbind, in_parallel(list(c("H25", "V400"), c("blend", "V400"), c("blend", "H25")), function(q) do.call(rbind, lapply(levels(p$bin), function(t) difference(q[1], q[2], t)))))
  bins$stock_share <- 100 * as.numeric(share[bins$test])
  save_table(bins, "comparison_bins")

  # Other ways of mixing the validation strategies before the weights by distance
  # are applied: each lot counts once in each distance band, the strategies count
  # equally, or one strategy is left out.
  gain <- function(use = TRUE, value = function(h, q) tapply(h, q$bin, mean)) {
    q <- p[p$model == "V400" & use, ]; b <- p[p$model == "blend" & use, ]; b <- b[match(id(q), id(b)), ]
    stopifnot(!anyNA(b$hit), all(table(q$bin) > 0))
    sum(share * value(b$hit - q$hit, q))
  }
  by_lot <- function(h, q) { m <- aggregate(h, list(bin = q$bin, row = q$row), mean); tapply(m$x, m$bin, mean) }
  by_design <- function(h, q) rowMeans(tapply(h, list(q$bin, q$design), mean), na.rm = TRUE)
  # Only the random lots lie within 100 metres of a training lot, so that
  # strategy cannot be left out
  strategies <- setdiff(unique(p$design), "random")
  save_table(rbind(data.frame(mixture = "main", gain = gain()), data.frame(mixture = "each lot once", gain = gain(value = by_lot)),
                   data.frame(mixture = "strategies equally", gain = gain(value = by_design)),
                   data.frame(mixture = paste("without", strategies), gain = vapply(strategies, function(s) gain(p$design != s), 1))), "comparison_mixture")

  # How a given percentage error in the house price passes to the land value
  X <- exp(lots_matched$x)
  elasticity <- coef(fit_checked(paste("price ~ m + x +", lot_terms), lots_matched))[["x"]]
  save_table(data.frame(elasticity, lots_share_median = median(lots_matched$price / X), lots_share_above = 100 * mean(lots_matched$price / X > 1 / elasticity)), "comparison_sensitivity")
}

# ------------------------------------------------------------------------------
# Housing stock
# ------------------------------------------------------------------------------

stock_all <- stock_data(dataset_properties, ev_stock, spec_stock, lots_matched)
stock_all$region <- as.character(stock_all$m)
stock_all$living_space <- dataset_properties$living_space; stock_all$year_built <- dataset_properties$year_built
curve_formula <- paste("price ~ m + x +", lot_terms)
model_names <- c("unit", "loglinear_levels", "H25", "blend", "V400")

if ("stock" %in% comparison_parts) {
  g <- list(loglinear_levels = fit_checked(curve_formula, lots_matched), H25 = fit_checked(matched_formula(lots_matched, 25, TRUE), lots_matched),
            V400 = fit_checked(matched_formula(lots_matched, 400, FALSE), lots_matched))
  values <- do.call(rbind, in_parallel(split(seq_len(nrow(stock_all)), ceiling(seq_len(nrow(stock_all)) / 170000)), function(i) {
    out <- sapply(g, predict_checked, data = stock_all[i, ])
    cbind(unit = predict_curve(lots_matched, stock_all[i, ], "unit"), out)
  }, workers = 2))
  w <- exp(-stock_all$distance / blend_range)
  values <- cbind(values, blend = exp(w * log(values[, "V400"]) + (1 - w) * log(values[, "H25"])))[, model_names]
  V <- stock_all$value; region <- stock_all$region; old <- stock_all$year_built %in% 1960:1979; new <- stock_all$year_built >= 2010
  save_table(do.call(rbind, lapply(model_names, function(n) {
    L <- values[, n]; B <- V - L; negative <- B < 0; per_m2 <- B / stock_all$living_space
    data.frame(model = n, land_nonpositive = 100 * mean(L <= 0), negative = 100 * mean(negative), negative_count = sum(negative),
               negative_capital = 100 * mean(negative[region == "Capital"]), negative_from_capital = 100 * mean(region[negative] == "Capital"),
               negative_size = 100 * median(-B[negative] / V[negative]), share = 100 * median(L / V), share_capital = 100 * median((L / V)[region == "Capital"]),
               share_rural = 100 * median((L / V)[region == "Rural"]), above_90 = 100 * mean(L / V > 0.9), above_90_capital = 100 * mean((L / V)[region == "Capital"] > 0.9),
               per_m2_1960_79 = median(per_m2[old]), per_m2_2010 = median(per_m2[new]), total_bn = sum(pmax(L, 0)) / 1e9, total_signed_bn = sum(L) / 1e9,
               steeper = 100 * mean(L / exp(stock_all$x) > 1 / coef(g$H25)[["x"]]))
  })), "comparison_stock")
  # The same standard house on every parcel, built in different years and never rebuilt
  years <- c(1920, 1950, 1970, 1990, 2005, 2020)
  by_year <- setNames(lapply(years, function(y) modifyList(standard_houses$reference, list(year_built = y))), paste0("built_", years))
  factors <- building_factors(dataset_properties, ev_stock, c(list(reference = standard_houses$reference), by_year[years != 1970]))
  ratio <- function(r, y) if (y == 1970) 1 else factors$ratio_mean[factors$house == paste0("built_", y) & factors$municipality_type == r]
  save_table(do.call(rbind, lapply(model_names, function(n) do.call(rbind, lapply(regions, function(r) { i <- region == r
    do.call(rbind, lapply(years, function(y) { b <- (exp(stock_all$x[i]) * ratio(r, y) - values[i, n]) / standard_houses$reference$living_space
      data.frame(model = n, region = r, year_built = y, per_m2 = median(b), q25 = quantile(b, 0.25, names = FALSE), q75 = quantile(b, 0.75, names = FALSE), negative = 100 * mean(b < 0)) })) })))), "comparison_house_by_year")
  save_table(do.call(rbind, lapply(model_names, function(n) aggregate(per_m2 ~ region + age, data.frame(model = n, per_m2 = (V - values[, n]) / stock_all$living_space, region,
    age = cut(stock_all$year_built, c(0, 1939, 1959, 1979, 1999, 2009, 2100), labels = c("-1939", "1940-59", "1960-79", "1980-99", "2000-09", "2010-"))), median) |> cbind(model = n))), "comparison_age")
}

# ------------------------------------------------------------------------------
# Stability: four house-price models (each without a quarter of the house sales)
# crossed with four samples of lot sales (each without a quarter of the
# developments), for five divisions of the lots. For every property, the
# variance between two fits is half their mean squared difference in logs:
#   houses  fits that differ only in the house-price model
#   lots    fits that differ only in the lot sales
#   both    fits that differ in both
# ------------------------------------------------------------------------------

set.seed(11); sampled <- sort(sample(nrow(stock_all), 40000))
if ("stability" %in% comparison_parts) {
  x_stock <- log(as.matrix(ev_stock[sampled, vapply(seq_len(N), function(i) ev_column(spec_stock, i), "")]))
  x_lots <- log(as.matrix(ev_lots[, vapply(seq_len(N), function(i) ev_column(spec_main, i), "")]))
  folds <- lapply(1:5, function(r) group_folds(lots_matched, lots_matched$development, 4, 900 + r))
  grid <- expand.grid(lot = 1:4, division = 1:5)
  fits <- in_parallel(seq_len(nrow(grid)), function(j) {
    a <- lots_matched[folds[[grid$division[j]]] != grid$lot[j], ]
    n <- clamp_areas(stock_all[sampled, ], a); w <- exp(-nearest_distance(a, n) / blend_range)
    V400 <- log(predict_checked(fit_checked(matched_formula(a, 400, FALSE), a), n))
    simplify2array(lapply(seq_len(N), function(h) {
      a$x <- x_lots[a$row, h]; n$x <- x_stock[, h]
      H25 <- log(predict_checked(fit_checked(matched_formula(a, 25, TRUE), a), n))
      cbind(loglinear_levels = log(predict_checked(fit_checked(curve_formula, a), n)), H25 = H25, blend = w * V400 + (1 - w) * H25, V400 = V400)
    }))   # property x model x house-price model
  })
  pv <- function(y, along) rowMeans((y - rowMeans(y))^2)   # variance with divisor n
  variances <- lapply(c("loglinear_levels", "H25", "blend", "V400"), function(n) {
    total <- 0
    for (r in 1:5) {
      y <- simplify2array(lapply(which(grid$division == r), function(j) fits[[j]][, n, ]))   # property x house x lot
      all16 <- 256 * pv(matrix(y, dim(y)[1]))
      same_lot <- Reduce(`+`, lapply(1:4, function(l) 16 * pv(y[, , l])))
      same_house <- Reduce(`+`, lapply(1:4, function(h) 16 * pv(y[, h, ])))
      total <- total + cbind(houses = same_lot / 48, lots = same_house / 48, both = (all16 - same_lot - same_house) / 144) / 5
    }
    sqrt(pmax(total, 0))
  })
  names(variances) <- c("loglinear_levels", "H25", "blend", "V400")
  d <- cut(stock_all$distance[sampled], c(0, 0.5, 2, Inf), labels = c("near", "middle", "far"), include.lowest = TRUE)
  house_value <- apply(log(as.matrix(ev_stock[sampled, paste0("ev__Model", seq_len(N))])), 1, sd)
  save_table(do.call(rbind, lapply(names(variances), function(n) { s <- variances[[n]]; both <- s[, "both"]
    data.frame(model = n, both = median(both), houses = median(s[, "houses"]), lots = median(s[, "lots"]), lot_share = 100 * median(s[, "lots"]^2 / both^2),
               t(tapply(both, d, median)), above_20 = 100 * mean(both > 0.2), capital = median(both[stock_all$region[sampled] == "Capital"]),
               rural = median(both[stock_all$region[sampled] == "Rural"]), property_value = median(house_value)) })), "comparison_stability")
}

# ------------------------------------------------------------------------------
# Recalibration every second year on the lot sales of six years. Two successive
# calibrations value the same properties at the same date, in the middle of the
# four years they share, with the same house prices. The median change is taken
# out, so that the result shows how values move relative to each other.
# ------------------------------------------------------------------------------

if ("windows" %in% comparison_parts) {
  ends <- c(2020, 2022, 2024)
  window <- function(data, y) data[data$t >= y - 6 & data$t < y + if (y == max(ends)) 0.1 else 0, ]
  stopifnot(all(vapply(ends, function(y) nrow(window(lots_matched, y)) > 1000, logical(1))))
  at_date <- function(y) { n <- stock_all[sampled, ]; n$t <- y; n$x <- n$x + log_index(n$region, rep(y, nrow(n))); n }
  value_all <- function(a, n) {
    n <- clamp_areas(n, a); w <- exp(-nearest_distance(a, n) / blend_range)
    H25 <- log(predict_checked(fit_checked(matched_formula(a, 25, TRUE), a), n)); V400 <- log(predict_checked(fit_checked(matched_formula(a, 400, FALSE), a), n))
    cbind(loglinear_levels = log(predict_checked(fit_checked(curve_formula, a), n)), H25 = H25, blend = w * V400 + (1 - w) * H25, V400 = V400)
  }
  save_table(do.call(rbind, in_parallel(1:2, function(j) {
    n <- at_date(ends[j] - 2)
    change <- value_all(window(lots_matched, ends[j + 1]), n) - value_all(window(lots_matched, ends[j]), n)
    centred <- abs(sweep(change, 2, apply(change, 2, median)))
    data.frame(from = ends[j], to = ends[j + 1], valued_at = ends[j] - 2, model = colnames(change), median_change = apply(change, 2, median),
               change = apply(centred, 2, median), above_20 = 100 * colMeans(centred > 0.2))
  }, workers = 2)), "comparison_windows")

  # Elasticity in each window; whole municipalities are resampled for all windows
  # together. `common` uses only lots whose standard-house price at 2024 prices
  # lies between the 10th and 90th percentile of all lots.
  slope <- function(data) vapply(ends, function(y) coef(fit_gamma(curve_formula, window(data, y)))[["x"]], numeric(1))
  middle <- x_T >= quantile(x_T, 0.1) & x_T <= quantile(x_T, 0.9)
  rows <- split(seq_len(nrow(lots_matched)), lots_matched$municipality); set.seed(5)
  samples <- lapply(1:200, function(i) unlist(rows[sample(length(rows), replace = TRUE)]))
  boot <- do.call(rbind, in_parallel(samples, function(i) tryCatch(slope(lots_matched[i, ]), error = function(e) rep(NA_real_, 3))))
  boot <- boot[complete.cases(boot), ]
  limits <- function(z) quantile(z, c(0.025, 0.975), names = FALSE)
  estimate <- slope(lots_matched); common <- slope(lots_matched[middle, ])
  save_table(data.frame(window_end = c(ends, NA), lots = c(vapply(ends, function(y) nrow(window(lots_matched, y)), 1), NA),
                        elasticity = c(estimate, estimate[3] - estimate[1]), rbind(t(apply(boot, 2, limits)), limits(boot[, 3] - boot[, 1])),
                        common = c(common, common[3] - common[1]), draws = nrow(boot)), "comparison_elasticities")
}
