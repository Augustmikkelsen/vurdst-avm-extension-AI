# ------------------------------------------------------------------------------
# Paper 4: is it the level of prices in the area that sharing gets right?
#
#   Rscript paper4-property-types/area_errors.R [--target="Apartment"]
#
# Run nearby_correction.R first, and nearby_removed.R to include the trees. The errors in log price at the
# tested addresses, with all sales of the type within 5 km removed, are split into a
# part common to the area and a part of their own (one-way analysis of variance on
# the 200 areas of nearby_removed.R). The share of the variance that is common to
# the area is what a few local sales can correct.
#
# Tables are written to output/paper4/real/<target>/area_errors.csv (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))
set.seed(1)
places <- sales[target_rows, ] %>% distinct(address, coordinate_east, coordinate_north)
places$area <- suppressWarnings(kmeans(places[c("coordinate_east", "coordinate_north")], 200, iter.max = 50))$cluster
area <- places$area[match(sales$address, places$address)]

with_trees <- file.exists(file.path(dir_out, "nearby_removed.rds"))
trees <- if (with_trees) readRDS(file.path(dir_out, "nearby_removed.rds")) %>% transmute(radius, removal, model = paste("Trees:", model), row, error = log_prediction - log_price)
two_step <- readRDS(file.path(dir_out, "nearby_correction.rds")) %>% filter(design == "Distance") %>%
  transmute(radius, removal, model = paste0("Additive: ", version, ", ", step), row, error = log_prediction - log_price)
components <- function(d) {
  a <- d %>% group_by(area) %>% summarise(n = n(), mean = mean(error), ss = sum((error - mean(error))^2))
  within <- sum(a$ss) / (sum(a$n) - nrow(a))
  n0 <- (sum(a$n) - sum(a$n^2) / sum(a$n)) / (nrow(a) - 1)
  between <- sum(a$n * (a$mean - weighted.mean(a$mean, a$n))^2) / (nrow(a) - 1)
  common <- max(0, (between - within) / n0)
  tibble(areas = nrow(a), sales = sum(a$n), sd_area = sqrt(common), sd_own = sqrt(within), share_area = common / (common + within), sales_for_half = within / common)
}
result <- bind_rows(trees, two_step) %>% mutate(area = area[row]) %>% group_by(model, radius, removal) %>% group_modify(~ components(.x)) %>% ungroup()
write_table(result, "area_errors")
print(result %>% filter(radius %in% c(0, 5)), n = 50)
