# ------------------------------------------------------------------------------
# Paper 4: one big model for houses, apartments and summer houses
#
#   Rscript paper4-property-types/real_types.R [--target="Apartment"] [--threads=4] [--municipalities-only] [--quick]
#
# Run build_types.R first. The target is Apartment, Summer house or House. How
# well are its sales predicted by boosted trees
#
#   Own model              trained on the target type alone
#   Other types, adjusted  trained on the two other types, then given the level
#                          and slope that fit the known target sales
#   One big model          trained on all three, with the type as a variable
#
# when few or many sales of the target type are known, and when none is known in
# the municipality? Test sales are never at an address that is used for training,
# so a flat is not predicted from other flats in its building.
#
# Tables are written to output/paper4/real/<target>/ (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))

compare <- function(train_target, test, train_other, other_trees) {
  own <- fit_trees(train_target)
  joint <- fit_trees(c(train_other, train_target))
  adjust <- lm(y ~ x, tibble(y = y[train_target], x = other_trees(train_target)))
  tibble(row = test, log_price = y[test], `Own model` = own(test),
         `Other types, adjusted` = as.numeric(predict(adjust, tibble(x = other_trees(test)))), `One big model` = joint(test)) %>%
    pivot_longer(-c(row, log_price), names_to = "model", values_to = "log_prediction")
}

# 1. Few or many sales of the target type. Other types' sales at test addresses
#    are left out as well.
test_rows <- target_rows[sales$fold[target_rows] == 1]
train_rows <- target_rows[sales$fold[target_rows] != 1]
train_other <- other_rows[!sales$address[other_rows] %in% sales$address[test_rows]]
log_step("Model of the other types on ", length(train_other), " sales")
other_trees <- fit_trees(train_other)
if (!"--municipalities-only" %in% args) {
  sizes <- if (quick) 500 else c(200, 1000, 5000, 20000)
  sizes <- c(sizes[sizes < 0.9 * length(train_rows)], length(train_rows))
  predictions <- map_dfr(sizes, function(known) {
    map_dfr(seq_len(if (known <= 5000 && !quick) 2 else 1), function(draw) {
      log_step("Target sales known: ", known, ", draw ", draw)
      set.seed(1000 + draw)
      known_rows <- sample(train_rows, known)
      compare(known_rows, test_rows, train_other, other_trees) %>% mutate(known = known, draw = draw, .before = 1)
    })
  })
  write_table(predictions %>% group_by(known, draw, model) %>% reframe(score(log_price, log_prediction)), "learning_curve")
  write_table(predictions %>% group_by(known) %>% group_modify(~ gain(.x)), "gain")
  all_known <- predictions %>% filter(known == length(train_rows)) %>% mutate(municipality_type = sales$municipality_type[row])
  write_table(all_known %>% group_by(municipality_type, model) %>% reframe(score(log_price, log_prediction)), "by_municipality_type")
}

# 2. No sales of the target type in the municipality. The result depends on which
#    municipalities are left out together, so the split is repeated.
municipalities <- unique(as.character(sales$municipality))
spatial <- map_dfr(seq_len(if (quick) 1 else 5), function(split) {
  set.seed(200 + split)
  split_fold <- setNames(sample(rep(seq_len(N), length.out = length(municipalities))), municipalities)[as.character(sales$municipality[target_rows])]
  map_dfr(seq_len(N), function(f) {
    log_step("Split ", split, ", municipality fold ", f)
    here <- split_fold == f
    compare(target_rows[!here], target_rows[here], other_rows, other_trees) %>% mutate(split = split, .before = 1)
  })
})
write_table(spatial %>% group_by(model) %>% reframe(score(log_price, log_prediction)), "municipalities")
write_table(spatial %>% group_by(split, model) %>% reframe(score(log_price, log_prediction)), "municipalities_by_split")
write_table(gain(spatial), "municipalities_gain")
log_step("Done. Tables are in ", dir_out)
