# ------------------------------------------------------------------------------
# Paper 4: how many local sales does a property type need of its own?
#
#   Rscript paper4-property-types/local_sales.R [--target="Apartment"] [--threads=4] [--quick]
#
# Run build_types.R first. The target is Apartment, Summer house or House. All
# its sales in other municipalities are known, but only 0, 25, 100, 400 or all of
# those in the municipality being valued. Three models are compared:
#
#   Own model          trained on the target type alone
#   Own, other values  the same, with the value that a model of the other types
#                      gives the dwelling as one more variable
#   One big model      trained on all three types, with the type as a variable
#
# The test sales are the same however many local sales are known, and are never
# at an address used for training.
#
# Tables are written to output/paper4/real/<target>/ (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))

in_test_part <- sales$fold == 1
test_addresses <- unique(sales$address[is_target & in_test_part])
other_train <- other_rows[!sales$address[other_rows] %in% test_addresses]
log_step("Model of the other types on ", length(other_train), " sales")
other_value <- fit_trees(other_train)(seq_len(nrow(sales)))
X_with_value <- cbind(X, other_value)

# Local sales in random order within each municipality, so that the smaller
# samples are part of the larger ones
set.seed(7)
order_in_municipality <- ave(runif(nrow(sales)), sales$municipality, is_target & !in_test_part, FUN = rank)

predictions <- map_dfr(if (quick) 1 else seq_len(N), function(f) {
  here <- sales$municipality_fold == f
  test <- which(is_target & here & in_test_part)
  away <- which(is_target & !here)
  map_dfr(if (quick) c(0, Inf) else c(0, 25, 100, 400, Inf), function(local) {
    log_step("Municipality fold ", f, ", local sales known: ", local)
    train <- c(away, which(is_target & here & !in_test_part & order_in_municipality <= local))
    tibble(row = test, log_price = y[test], local = local, `Own model` = fit_trees(train)(test),
           `Own, other values` = fit_trees(train, X_with_value)(test), `One big model` = fit_trees(c(other_train, train))(test)) %>%
      pivot_longer(-c(row, log_price, local), names_to = "model", values_to = "log_prediction")
  })
})
write_table(predictions %>% group_by(local, model) %>% reframe(score(log_price, log_prediction)), "local_sales")
write_table(bind_rows(
  predictions %>% group_by(local) %>% group_modify(~ gain(.x)) %>% mutate(model = "One big model"),
  predictions %>% group_by(local) %>% group_modify(~ gain(.x, new = "Own, other values")) %>% mutate(model = "Own, other values")
), "local_sales_gain")
log_step("Done. Tables are in ", dir_out)
