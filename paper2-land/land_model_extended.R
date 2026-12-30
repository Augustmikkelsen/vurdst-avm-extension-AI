# ------------------------------------------------------------------------------
# Extended land model and teardown sales
#
#   Rscript run.R paper2-extended
#
# Not part of Paper 2, and changes none of its results. run.R loads the data and
# the property-model functions of analysis.Rmd first. The script fits its own
# property model (the fast version, about 15 minutes, 6 GB) and leaves the
# teardown sales out of it, so that they can be used as a test. Tables go to
# output/paper2/extended/.
#
#   1. extended_designs.csv  accuracy on held-out lots: Paper 2's terms and the
#                            extended model, each with and without kriging
#   2. extended_gains.csv    what house prices add when both versions are kriged
#   3. teardown_counts.csv, teardown_building.csv, teardown_curves.csv
#                            number of teardown sales, whether their price follows
#                            the land or the old house, and which curve predicts them
#   4. extended_intervals.csv  how many prices fall inside the 95% prediction
#                            intervals, before and after calibration by municipality type
# ------------------------------------------------------------------------------

for (f in c("matched_experiment.R", "local_kriging.R", "land_model_extended.R")) source(here::here("R", f), local = globalenv())

# ------------------------------------------------------------------------------
# Property model without the teardown sales
# ------------------------------------------------------------------------------

teardown <- teardown_sales(dataset_property_sales_cv, dataset_properties)
training_houses <- dataset_property_sales_cv[!dataset_property_sales_cv$id %in% dataset_property_sales_cv$id[teardown], ]

# `x` is the log price of the standard house at each lot, `houses` and
# `houses_x` the log prediction for every house sale with its own building and
# with the standard house
property <- cached(paste0("extended_property_exact__", input_fingerprint(training_houses, dataset_lot_sales_cv, spec_main, standard_houses[[spec_main$house]], deparse(make_gam2_formula(k_spatial, k_other, reference_values)))), {
  grid <- function(d) mutate(d, across(c(coordinate_east, coordinate_north), ~ round(.x / 500) * 500))
  model <- mgcv::bam(make_gam2_formula(k_spatial, k_other, reference_values), data = grid(training_houses), family = tw(link = "log"),
                     method = "fREML", discrete = 1e6, nthreads = matched_property_workers, control = mgcv::gam.control(epsilon = 1e-4))
  # Exact predictions: with discrete = TRUE, the default for such a fit, mgcv
  # rounds coordinates and other covariates, which moves single houses by up to 50%
  log_value <- function(data) predict_model(model, data, type = "link", discrete = FALSE)
  standard <- function(data) standardize(data, spec_main$house, spec_main$lot_size, spec_main$time)
  list(x = log_value(standard(dataset_lot_sales_cv)),
       houses = log_value(dataset_property_sales_cv),
       houses_x = log_value(standard(dataset_property_sales_cv)))
})

# matched_lots() takes the value of the standard house from ensemble_ev(). Here
# there is one property model instead of an ensemble of four.
ensemble_ev <- function(data, spec) data$value
lots <- matched_lots(dataset_lot_sales_cv, data.frame(obs_id = dataset_lot_sales_cv$obs_id, value = exp(property$x)), spec_main)
lots$development <- find_developments(lots)
in_training <- dataset_property_sales_cv$obs_id %in% training_houses$obs_id
lots <- add_house_information(lots, house_sales_km(dataset_property_sales_cv[in_training, ], property$houses[in_training]))

# ------------------------------------------------------------------------------
# 1. Accuracy on held-out lots
# ------------------------------------------------------------------------------

formulas <- list(paper_with = function(d) matched_formula(d, 100, TRUE), paper_without = function(d) matched_formula(d, 100, FALSE),
                 extended = extended_formula)
extended_code <- c(matched_code, "extended_formula", "fit_kriged", "predict_kriged", "krige", "kriging_geometry", "nearest_sales",
                   "residual_covariance", "fit_residual_covariance", "predict_residual")

run_extended <- function(split) {
  training <- lots[split$training, ]; test <- lots[split$test, ]
  cached(paste0("extended_", split$key, "__", input_fingerprint(training, test, lapply(formulas, deparse), code = extended_code)), {
    do.call(rbind, lapply(names(formulas), function(name) {
      p <- predict_kriged(fit_kriged(formulas[[name]](training), training), test)
      covered <- test$price >= p$lower & test$price <= p$upper
      do.call(rbind, lapply(c("model", "kriged"), function(step) {
        data.frame(row = test$row, obs_id = test$obs_id, transaction_key = test$transaction_key, version = name, step = step,
                   prediction = p[[step]], covered = if (step == "kriged") covered else NA, as.data.frame(split$info))
      }))
    }))
  })
}

splits <- c(unlist(lapply(c("random", "development", "municipality"), outer_splits, data = lots), recursive = FALSE), buffer_splits(lots))
# Free the property model's memory first: every worker starts as a copy of this process
invisible(gc())
results <- parallel::mclapply(splits, run_extended, mc.cores = if (.Platform$OS.type == "windows") 1 else matched_workers, mc.preschedule = FALSE)
failed <- vapply(results, function(r) is.null(r) || inherits(r, "try-error"), logical(1))
if (any(failed)) stop("Failed splits: ", paste(vapply(splits[failed], `[[`, "", "key"), collapse = ", "))
predictions <- add_outcome(bind_rows(results), lots) %>%
               mutate(design = if_else(design == "buffer", sprintf("lots within %s km removed", radius), design))

extended_designs <- predictions %>%
                    group_by(design, version, step) %>%
                    summarise(n = n(), pm20 = mean(hit), lmape = mean(log_error), covered = 100 * mean(covered), .groups = "drop")
print(as.data.frame(extended_designs), digits = 3)
save_table(extended_designs, "extended_designs")

# ------------------------------------------------------------------------------
# 2. What house prices add when both versions are kriged
# ------------------------------------------------------------------------------

extended_gains <- do.call(rbind, lapply(split(predictions, predictions$design), function(p) {
  arm <- function(version, step) p[p$version == version & p$step == step, ]
  rbind(cbind(design = p$design[1], comparison = "Paper 2's terms, kriged: with against without house prices", paired_gain(arm("paper_with", "kriged"), arm("paper_without", "kriged"))),
        cbind(design = p$design[1], comparison = "Extended and kriged against Paper 2's terms with house prices", paired_gain(arm("extended", "kriged"), arm("paper_with", "model"))))
}))
print(extended_gains[c("design", "comparison", "without", "with", "gain", "lower", "upper")], digits = 3, row.names = FALSE)
save_table(extended_gains, "extended_gains")

# ------------------------------------------------------------------------------
# 3. Teardown sales
# ------------------------------------------------------------------------------

houses <- dataset_property_sales_cv %>%
          transmute(price = sales_price, t = sales_date_numeric, m = factor(as.character(municipality_type), levels = municipality_type_levels),
                    municipality = as.character(municipality), floor_area, rest_area, lot_size, year_built,
                    coverage_missing = factor(coverage_missing, levels = levels(lots$coverage_missing)),
                    x = property$houses_x, building = property$houses - property$houses_x, teardown = teardown)

teardown_counts <- houses %>%
                   group_by(municipality_type = m) %>%
                   summarise(teardown_sales = sum(teardown), price_share_of_x = exp(median((log(price) - x)[teardown])),
                             price_over_predicted = exp(median((log(price) - x - building)[teardown])), .groups = "drop") %>%
                   left_join(count(lots, municipality_type = m, name = "lot_sales"), by = "municipality_type")
print(as.data.frame(teardown_counts), digits = 3)
save_table(teardown_counts, "teardown_counts")

# The price of an ordinary house follows the predicted value of its building one
# to one. The price of land does not depend on it.
teardown_building <- bind_rows(lapply(c(TRUE, FALSE), function(torn) {
  d <- houses %>% filter(m == "Capital", teardown == torn, between(year_built, 1930, 1969))
  b <- summary(lm(log(price) ~ x + building + log(lot_size), d))$coefficients
  data.frame(sales = if (torn) "House replaced" else "House kept", n = nrow(d), term = rownames(b)[-1], estimate = b[-1, 1], std_error = b[-1, 2], row.names = NULL)
}))
print(teardown_building, digits = 2)
save_table(teardown_building, "teardown_building")

# Curves estimated on lot sales only, tested on teardown sales in the capital
capital <- houses %>% filter(m == "Capital", teardown)
teardown_curves <- bind_rows(lapply(c("unit", "linear", "loglinear", "loglinear_levels", "loglinear_regional", "smooth"), function(form) {
  ratio <- predict_curve(lots, capital, form) / capital$price
  within_20 <- function(r) 100 * mean(abs(r - 1) <= 0.2)
  data.frame(curve = unname(curve_forms[form]), n = nrow(capital), median_ratio = median(ratio), pm20 = within_20(ratio),
             pm20_level_removed = within_20(ratio / median(ratio)))
}))
print(teardown_curves, digits = 3)
save_table(teardown_curves, "teardown_curves")

# ------------------------------------------------------------------------------
# 4. Prediction intervals
# ------------------------------------------------------------------------------

interval_code <- c(extended_code, "interval_width", "log_sd", "standardized_error", "calibrate_interval")

run_intervals <- function(split) {
  training <- lots[split$training, ]; test <- lots[split$test, ]
  cached(paste0("intervals_", split$key, "__", input_fingerprint(training, test, deparse(extended_formula), code = interval_code)), {
    plain <- predict_kriged(fit_kriged(extended_formula(training), training), test)
    # Calibrated on lots held out one by one, and in the same way as the test lots
    widths <- list(random = interval_width(extended_formula, training, design_groups(training, "random")),
                   same_design = interval_width(extended_formula, training, design_groups(training, split$info$design)))
    intervals <- c(list(none = plain), lapply(widths, function(w) calibrate_interval(plain, test$m, w)))
    do.call(rbind, lapply(names(intervals), function(name) {
      p <- intervals[[name]]
      data.frame(row = test$row, obs_id = test$obs_id, transaction_key = test$transaction_key, m = test$m, municipality = test$municipality,
                 calibration = name, covered = test$price >= p$lower & test$price <= p$upper, log_width = log(p$upper / p$kriged),
                 as.data.frame(split$info))
    }))
  })
}

main_splits <- Filter(function(s) s$info$design != "buffer", splits)
interval_results <- parallel::mclapply(main_splits, run_intervals, mc.cores = if (.Platform$OS.type == "windows") 1 else matched_workers, mc.preschedule = FALSE)
failed <- vapply(interval_results, function(r) is.null(r) || inherits(r, "try-error"), logical(1))
if (any(failed)) stop("Failed splits: ", paste(vapply(main_splits[failed], `[[`, "", "key"), collapse = ", "))
intervals <- bind_rows(interval_results)

# `width` is the typical distance from the prediction to either end, as a factor
extended_intervals <- bind_rows(intervals, mutate(intervals, m = "All")) %>%
                      group_by(design, municipality_type = m, calibration) %>%
                      summarise(n = n(), covered = 100 * mean(covered), width = exp(mean(log_width)), .groups = "drop")
print(as.data.frame(extended_intervals), digits = 3)
save_table(extended_intervals, "extended_intervals")
