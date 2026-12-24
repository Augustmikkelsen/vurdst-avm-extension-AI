# ------------------------------------------------------------------------------
# Paper 4: does pooling help where a type really is scarce?
#
#   Rscript paper4-property-types/scarce_places.R [--target="Apartment"] [--threads=4] [--quick]
#
# Run build_types.R first. Holding out whole municipalities says most about large
# cities, because they have most of the sales. They never lack sales in practice.
# Here every sale is valued twice, by a model of its own type and by one big model:
#
#   As it is        all sales at other addresses known, local ones included
#   None local      no sales of the type in the municipality known
#   None, tuned     the same, with the number of trees chosen on municipalities left
#                   out of the training data, which is what this case asks of a model
#
# and the scores are given by how many sales of the type the municipality has. The
# mean over municipalities counts every municipality once.
#
# The table is written to output/paper4/real/<target>/ (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))

both <- function(train, other, test, unit = "address") {
  tibble(row = test, log_price = y[test], `Own model` = fit_trees(train, unit = unit)(test),
         `One big model` = fit_trees(c(other, train), unit = unit)(test)) %>%
    pivot_longer(-c(row, log_price), names_to = "model", values_to = "log_prediction")
}
predictions <- map_dfr(if (quick) 1 else seq_len(N), function(f) {
  log_step("Fold ", f)
  here <- target_rows[sales$fold[target_rows] == f]
  there <- target_rows[sales$municipality_fold[target_rows] == f]
  bind_rows(both(setdiff(target_rows, here), other_rows[!sales$address[other_rows] %in% sales$address[here]], here) %>% mutate(case = "As it is"),
            both(setdiff(target_rows, there), other_rows, there) %>% mutate(case = "None local"),
            both(setdiff(target_rows, there), other_rows, there, "municipality") %>% mutate(case = "None, tuned"))
}) %>%
  mutate(municipality = as.character(sales$municipality[row]),
         local = as.integer(table(sales$municipality[target_rows])[municipality]),
         group = cut(local, c(0, 100, 300, 1000, Inf), labels = c("Up to 100", "101 to 300", "301 to 1,000", "Over 1,000")))
scored <- function(d) d %>% group_by(case, group) %>% group_modify(~ {
  hits <- .x %>% mutate(hit = 100 * (abs(exp(log_prediction - log_price) - 1) <= 0.2))
  by_place <- hits %>% group_by(municipality, model) %>% summarise(hit = mean(hit), .groups = "drop") %>% pivot_wider(names_from = model, values_from = hit)
  bind_cols(tibble(municipalities = nrow(by_place), sales = nrow(hits) / 2, own = mean(hits$hit[hits$model == "Own model"]),
                   big = mean(hits$hit[hits$model == "One big model"])), gain(.x),
            tibble(mean_gain_over_municipalities = mean(by_place$`One big model` - by_place$`Own model`),
                   share_of_municipalities_better = 100 * mean(by_place$`One big model` > by_place$`Own model`)))
}) %>% ungroup()
result <- bind_rows(scored(predictions), scored(mutate(predictions, group = "All")))
write_table(result, "scarce_places")
print(as.data.frame(result), digits = 3)
log_step("Done. Tables are in ", dir_out)
