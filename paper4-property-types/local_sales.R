# ------------------------------------------------------------------------------
# Paper 4: how many local sales does a property type need of its own?
#
#   Rscript paper4-property-types/local_sales.R [--target="Apartment"] [--threads=4] [--quick]
#
# Run build_types.R first. The target is Apartment, Summer house or House. All
# its sales in other municipalities are known, but only 0 to 250 of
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

sizes <- if (quick) c(0, Inf) else c(0, 10, 25, 50, 100, 250)
municipalities <- unique(as.character(sales$municipality))

# The result depends on which municipalities are held out together and which
# addresses are tested, so both are drawn twice.
predictions <- map_dfr(if (quick) 1 else 1:2, function(split) {
  in_test_part <- sales$fold == split
  set.seed(200 + split)
  municipality_fold <- setNames(sample(rep(seq_len(N), length.out = length(municipalities))), municipalities)[as.character(sales$municipality)]
  # Local sales in random order within each municipality, so that the smaller
  # samples are part of the larger ones
  order_in_municipality <- ave(runif(nrow(sales)), sales$municipality, is_target & !in_test_part, FUN = rank)
  other_train <- other_rows[!sales$address[other_rows] %in% sales$address[is_target & in_test_part]]
  other_value <- fit_trees(other_train)(seq_len(nrow(sales)))
  X_with_value <- cbind(X, other_value)
  map_dfr(if (quick) 1 else seq_len(N), function(f) {
    here <- municipality_fold == f
    test <- which(is_target & here & in_test_part)
    away <- which(is_target & !here & !in_test_part)
    map_dfr(sizes, function(local) {
      log_step("Split ", split, ", municipality fold ", f, ", local sales known: ", local)
      train <- c(away, which(is_target & here & !in_test_part & order_in_municipality <= local))
      tibble(split = split, row = test, log_price = y[test], local = local, `Own model` = fit_trees(train)(test),
             `Own, other values` = fit_trees(train, X_with_value)(test), `One big model` = fit_trees(c(other_train, train))(test)) %>%
        pivot_longer(-c(split, row, log_price, local), names_to = "model", values_to = "log_prediction")
    })
  })
})
saveRDS(predictions, file.path(dir_out, "local_sales.rds"))
write_table(predictions %>% group_by(local, model) %>% reframe(score(log_price, log_prediction)), "local_sales")
write_table(predictions %>% group_by(split, local, model) %>% reframe(score(log_price, log_prediction)), "local_sales_by_split")
write_table(bind_rows(
  predictions %>% group_by(local) %>% group_modify(~ gain(.x)) %>% mutate(comparison = "One big model over own model"),
  predictions %>% group_by(local) %>% group_modify(~ gain(.x, new = "Own, other values")) %>% mutate(comparison = "Own, other values over own model")
), "local_sales_gain")
# How many local sales is the big model worth? Own model with local sales less one
# big model without any, at the same test sales
big_without <- predictions %>% filter(local == 0, model == "One big model") %>% select(-local)
write_table(map_dfr(sizes, ~ bind_rows(big_without, predictions %>% filter(local == .x, model == "Own model") %>% select(-local)) %>%
                      gain(new = "Own model", base = "One big model") %>% mutate(local = .x, .before = 1)), "local_sales_worth")
log_step("Done. Tables are in ", dir_out)
