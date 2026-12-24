# ------------------------------------------------------------------------------
# Paper 4: can the land value curve be carried to another kind of lot?
#
#   Rscript paper4-property-types/lot_transfer.R
#
# Run type_transfer.R --target=semi_detached first: the standardised house value
# comes from its model of detached houses.
#
# Three groups of house lots stand in for a kind of lot with few sales (for real
# summer house lots see summer_lots.R): lots within 500 m of the coast, lots
# planned for dense low-rise housing, and lots in the rural zone. For each group
# the lot price is predicted with
#
#   carried        the curve estimated on all other lots
#   carried, level the same curve with a level of its own for the group
#   own            a curve estimated on the group's lots alone
#   no value       a model of the group's lots without the standardised value
#
# Own estimates are cross-validated by development, chains of lots less than
# 100 m apart, so that a lot is never predicted from its neighbours in the group.
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(mgcv)
})

source(here::here("R", "paths.R"))
dir_out <- paper_output_dir(file.path("paper4", "semi_detached"))
lots <- readRDS(file.path(dir_out, "type_transfer.rds"))$lots %>% mutate(row = row_number())

groups <- list(Coastal = lots$coast_distance < 500, Dense = lots$zoning_use_category == "1120", `Rural zone` = lots$zone == "Rural")

full <- log_price ~ s(value, k = 8) + s(floor_area, k = 5) + s(rest_area, k = 5) + s(sales_date_numeric, k = 5)
small <- log_price ~ value + log(lot_size) + sales_date_numeric
no_value <- log_price ~ log(lot_size) + sales_date_numeric + municipality_type
folds <- 10

compare <- function(member, name) {
  group <- lots[member, ]
  carried <- as.numeric(predict(gam(full, data = lots[!member, ], method = "REML"), group))
  set.seed(1)
  developments <- unique(group$development)
  fold <- sample(rep(seq_len(folds), length.out = length(developments)))[match(group$development, developments)]
  level <- own <- without <- numeric(nrow(group))
  for (f in seq_len(folds)) {
    train <- group[fold != f, ]
    test <- group[fold == f, ]
    # Municipality types without training lots in the group get the group mean
    usable <- test$municipality_type %in% unique(train$municipality_type)
    level[fold == f] <- carried[fold == f] + mean(train$log_price - carried[fold != f])
    own[fold == f] <- predict(lm(small, data = train), test)
    w <- rep(mean(train$log_price), nrow(test))
    if (any(usable)) w[usable] <- predict(lm(no_value, data = droplevels(train)), test[usable, ])
    without[fold == f] <- w
  }
  group %>% transmute(group = name, development, log_price, `Carried` = carried, `Carried, level` = level,
                      `Own` = own, `No value` = without) %>%
    pivot_longer(-c(group, development, log_price), names_to = "model", values_to = "log_prediction")
}

predictions <- imap_dfr(groups, compare)
scores <- function(d) d %>% group_by(group, model) %>%
  summarise(lots = n(), developments = n_distinct(development),
            within_20 = 100 * mean(abs(exp(log_prediction - log_price) - 1) <= 0.2),
            mean_abs_log_error = mean(abs(log_prediction - log_price)),
            mean_error = mean(log_prediction - log_price), .groups = "drop")

# Intervals for differences from the group's own curve, resampling developments
set.seed(42)
differences <- predictions %>% mutate(error = abs(log_prediction - log_price)) %>%
  group_by(group, model, development) %>% summarise(total = sum(error), n = n(), .groups = "drop") %>%
  group_by(group) %>% group_modify(function(d, key) {
    total <- xtabs(total ~ development + model, d)
    n <- xtabs(n ~ development + model, d)
    difference <- function(i) { m <- colSums(total[i, ]) / colSums(n[i, ]); m - m["Own"] }
    b <- replicate(2000, difference(sample(nrow(total), replace = TRUE)))
    tibble(model = colnames(total), error_less_own = difference(seq_len(nrow(total))),
           low = apply(b, 1, quantile, 0.025), high = apply(b, 1, quantile, 0.975))
  }) %>% ungroup()

result <- scores(predictions) %>% left_join(differences, by = c("group", "model"))
write.csv(result, file.path(dir_out, "lot_transfer.csv"), row.names = FALSE)
print(as.data.frame(result), digits = 3)
