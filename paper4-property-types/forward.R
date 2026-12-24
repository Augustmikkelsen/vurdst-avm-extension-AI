# ------------------------------------------------------------------------------
# Paper 4: valuing next year's sales with earlier sales only
#
#   Rscript paper4-property-types/forward.R [--target="Apartment"] [--threads=4] [--quick]
#
# Run build_types.R first. For each year from 2019, the models of real_types.R are
# trained on all earlier sales and value the sales of that year:
#
#   Local sales known   every earlier sale, also of the same dwelling or building
#   No local sales      no earlier sale of the type in the municipality (2019, 2021
#                       and 2023 only, to save time)
#
# Trees cannot continue a price trend, so the whole market's move during the year is
# an error that every model makes. The scores are given as they are and after the
# median error of the type in that year is removed.
#
# Tables are written to output/paper4/real/<target>/ (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))
year <- as.integer(format(sales$sales_date, "%Y"))
set.seed(301)
municipalities <- unique(as.character(sales$municipality))
municipality_fold <- setNames(sample(rep(seq_len(N), length.out = length(municipalities))), municipalities)[as.character(sales$municipality)]

both <- function(train_target, other, test) {
  tibble(row = test, log_price = y[test], `Own model` = fit_trees(train_target)(test), `One big model` = fit_trees(c(other, train_target))(test)) %>%
    pivot_longer(-c(row, log_price), names_to = "model", values_to = "log_prediction")
}
predictions <- map_dfr(if (quick) 2022 else 2019:2023, function(t) {
  log_step("Sales of ", t)
  past <- which(is_target & year < t)
  now <- which(is_target & year == t)
  other <- which(!is_target & year < t)
  bind_rows(
    both(past, other, now) %>% mutate(case = "Local sales known"),
    if (t %% 2 == 1 || quick) map_dfr(seq_len(N), function(f) {
      now_here <- now[municipality_fold[now] == f]
      both(past[municipality_fold[past] != f], other, now_here)
    }) %>% mutate(case = "No local sales")
  ) %>% mutate(year = t)
})
adjusted <- predictions %>% group_by(case, year, model) %>% mutate(log_prediction = log_prediction - median(log_prediction - log_price)) %>% ungroup()
all <- bind_rows(predictions %>% mutate(level = "As it is"), adjusted %>% mutate(level = "Median error removed"))
write_table(bind_rows(all %>% group_by(level, case, year = as.character(year), model) %>% reframe(score(log_price, log_prediction)),
                      all %>% group_by(level, case, model) %>% reframe(score(log_price, log_prediction)) %>% mutate(year = "All")), "forward")
write_table(bind_rows(all %>% group_by(level, case, year = as.character(year)) %>% group_modify(~ gain(.x)) %>% ungroup(),
                      all %>% group_by(level, case) %>% group_modify(~ gain(.x)) %>% ungroup() %>% mutate(year = "All")), "forward_gain")
log_step("Done. Tables are in ", dir_out)
