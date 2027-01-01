# ------------------------------------------------------------------------------
# Paper 4: the two-step model against boosted trees on the same sales
#
#   Rscript paper4-property-types/two_step_versus_trees.R [--target="Apartment"] [--threads=4]
#
# Run nearby_correction.R and local_sales.R first, and nearby_removed.R to include
# the distance test. Each test sale is valued by the two-step model with the price
# of a standard house and by one boosted model for all types, both with the same
# known sales of the type: 0 to 250 in the municipality, all of them, or with nearby
# sales removed. The differences get intervals from resampling whole municipalities.
#
# Tables are written to output/paper4/real/<target>/two_step_versus_trees.csv (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))
read <- function(name) readRDS(file.path(dir_out, paste0(name, ".rds")))
two_step <- read("nearby_correction") %>% filter(version == "House price", step == "Correction") %>% mutate(row = unname(row))

# All sales known: the trees are estimated here (first address fold held out)
test <- target_rows[sales$fold[target_rows] == 1]
train <- target_rows[sales$fold[target_rows] != 1]
others <- other_rows[!sales$address[other_rows] %in% sales$address[test]]
# In the order of real_types.R, so that the model is the same as there
set.seed(1001)
train <- sample(train, length(train))
log_step("Trees with all sales known")
all_known <- tibble(row = test, known = length(train), log_prediction = fit_trees(c(others, train))(test))

paired <- function(a, b, by) {
  d <- inner_join(a %>% select(all_of(by), row, log_price, two_step = log_prediction), b %>% select(all_of(by), row, trees = log_prediction), by = c(by, "row"))
  # The same sales must have been tested, each once
  stopifnot(nrow(d) == nrow(a), nrow(d) == nrow(b))
  d %>% pivot_longer(c(two_step, trees), names_to = "model", values_to = "log_prediction") %>% group_by(across(all_of(by))) %>%
    group_modify(~ bind_cols(tibble(tested = nrow(.x) / 2, two_step = 100 * mean(abs(exp(.x$log_prediction - .x$log_price) - 1)[.x$model == "two_step"] <= 0.2),
                                    trees = 100 * mean(abs(exp(.x$log_prediction - .x$log_price) - 1)[.x$model == "trees"] <= 0.2)),
                             gain(.x, new = "two_step", base = "trees"))) %>% ungroup()
}
result <- bind_rows(
  paired(two_step %>% filter(design == "Number", known == length(train)), all_known, "known") %>% mutate(design = "All sales known"),
  # The two divisions test different addresses, so each sale is tested once
  paired(two_step %>% filter(design == "Local sales"), read("local_sales") %>% filter(model == "One big model") %>% rename(known = local), "known") %>% mutate(design = "Local sales"),
  if (file.exists(file.path(dir_out, "nearby_removed.rds")))
    paired(two_step %>% filter(design == "Distance"), read("nearby_removed") %>% filter(model == "One big model"), c("radius", "removal")) %>% mutate(design = "Distance")
)
write_table(result, "two_step_versus_trees")
print(as.data.frame(result), digits = 3)
