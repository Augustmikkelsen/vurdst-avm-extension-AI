# ------------------------------------------------------------------------------
# Paper 4: how accurate can values be? Resales as a yardstick, by property type
#
#   Rscript paper4-property-types/repeat_sales.R [--threads=4] [--quick]
#
# Run build_types.R first. For dwellings sold twice, one to four years apart, the
# second price is predicted in two ways:
#
#   One big model    boosted trees trained on all three types at other addresses
#   Earlier price    the first price, carried forward with the change in that
#                    model's value between the two dates
#
# The earlier price reflects qualities that the data do not hold. It also holds the
# chance in the first price and misses work done in between, so it is a yardstick
# and not a limit. Each method is also scored after removing its median error by
# type, because homes that are resold have often been improved.
#
# Tables are written to output/paper4/real/repeat_sales/ (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))
dir_out <- paper_output_dir(file.path("paper4", if (quick) "real_quick" else "real", "repeat_sales"))

sales$log_prediction <- NA_real_
for (f in seq_len(N)) {
  log_step("Address fold ", f)
  sales$log_prediction[sales$fold == f] <- fit_trees(which(sales$fold != f))(which(sales$fold == f))
}
pairs <- sales %>%
  arrange(type, id, sales_date_numeric) %>%
  group_by(type, id) %>%
  mutate(years = sales_date_numeric - lag(sales_date_numeric), earlier = lag(log_price) + log_prediction - lag(log_prediction)) %>%
  ungroup() %>%
  filter(years >= 1, years <= 4) %>%
  select(type, municipality, log_price, `One big model` = log_prediction, `Earlier price` = earlier) %>%
  pivot_longer(c(`One big model`, `Earlier price`), names_to = "method", values_to = "log_prediction")
scores <- bind_rows(
  pairs %>% mutate(level = "As it is"),
  pairs %>% group_by(type, method) %>% mutate(log_prediction = log_prediction - median(log_prediction - log_price)) %>% ungroup() %>% mutate(level = "Median error removed")
) %>% group_by(level, type, method) %>% reframe(score(log_price, log_prediction))
write_table(scores, "repeat_sales")
print(as.data.frame(scores), digits = 3)
log_step("Done. Tables are in ", dir_out)
