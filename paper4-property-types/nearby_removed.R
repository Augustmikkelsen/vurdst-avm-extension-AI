# ------------------------------------------------------------------------------
# Paper 4: when do the other property types make up for missing sales nearby?
#
#   Rscript paper4-property-types/nearby_removed.R [--target="Apartment"] [--threads=4] [--quick]
#
# Run build_types.R first. The target is Apartment, Summer house or House. This is
# Paper 2's distance test for dwellings. The addresses of the target type are
# divided into 200 compact areas, and up to 25 addresses in each are valued, 20
# areas at a time. All sales of the type within 0.5, 1, 2 or 5 km of any address
# being valued are removed from the training data. As a control, equally many
# are removed at random. The sales of the other types stay. Models:
#
#   Own model          trained on the target type alone
#   Own, other values  the same, with the value that a model of the other types
#                      gives the dwelling as one more variable
#   One big model      trained on all three types, with the type as a variable
#
# Tables are written to output/paper4/real/<target>/ (not tracked).
# ------------------------------------------------------------------------------

source(here::here("paper4-property-types", "prepare_real.R"))

sets <- if (quick) 1 else 10
radii <- if (quick) c(0, 5) else c(0, 0.5, 1, 2, 5)
xy <- as.matrix(sales[c("coordinate_east", "coordinate_north")])

set.seed(1)
places <- sales[target_rows, ] %>% distinct(address, coordinate_east, coordinate_north)
places$area <- suppressWarnings(kmeans(places[c("coordinate_east", "coordinate_north")], 200, iter.max = 50))$cluster
area_set <- sample(rep(seq_len(10), length.out = 200))
places <- places %>% group_by(area) %>% slice_sample(n = 25) %>% ungroup() %>% mutate(set = area_set[area])

# Each set is saved when it is done. A run that is stopped goes on from there with
# --resume, which must only be used if neither the data nor the models have changed.
# A second run with --resume --reverse takes the sets from the other end.
dir_sets <- file.path(dir_out, "nearby_removed_sets")
dir.create(dir_sets, showWarnings = FALSE)
if (!"--resume" %in% args) unlink(list.files(dir_sets, full.names = TRUE))
one_set <- function(s) {
  tested <- places %>% filter(set == s)
  test <- target_rows[sales$address[target_rows] %in% tested$address]
  rest <- setdiff(target_rows, test)
  distance <- nabor::knn(as.matrix(tested[c("coordinate_east", "coordinate_north")]), xy[rest, ], k = 1)$nn.dists[, 1]
  others <- other_rows[!sales$address[other_rows] %in% tested$address]
  X_with_value <- cbind(X, other_value = fit_trees(others)(seq_len(nrow(sales))))
  designs <- expand_grid(radius = radii, removal = c("Nearby", "Random")) %>% filter(radius > 0 | removal == "Nearby")
  pmap_dfr(designs, function(radius, removal) {
    near <- distance < 1000 * radius
    set.seed(500 + s)
    train <- if (removal == "Nearby") rest[!near] else sample(rest, sum(!near))
    log_step("Set ", s, ", ", removal, " sales removed within ", radius, " km: ", length(rest) - length(train), " of ", length(rest))
    tibble(set = s, radius, removal, left = length(train), row = test, log_price = y[test], `Own model` = fit_trees(train)(test),
           `Own, other values` = fit_trees(train, X_with_value)(test), `One big model` = fit_trees(c(others, train))(test)) %>%
      pivot_longer(c(`Own model`, `Own, other values`, `One big model`), names_to = "model", values_to = "log_prediction")
  })
}
predictions <- map_dfr(if ("--reverse" %in% args) rev(seq_len(sets)) else seq_len(sets), function(s) {
  file <- file.path(dir_sets, sprintf("set_%02d.rds", s))
  if (!file.exists(file)) {
    saveRDS(one_set(s), paste0(file, ".part"))
    file.rename(paste0(file, ".part"), file)
  }
  readRDS(file)
})
saveRDS(predictions, file.path(dir_out, "nearby_removed.rds"))
write_table(predictions %>% group_by(radius, removal, model) %>% mutate(left = mean(left)) %>% group_by(left, .add = TRUE) %>%
              reframe(score(log_price, log_prediction)), "nearby_removed")

# Gains over the own model, and the difference between the gain when nearby sales
# are removed and when as many are removed at random. Municipalities are resampled.
gains <- predictions %>%
  mutate(hit = 100 * (abs(exp(log_prediction - log_price) - 1) <= 0.2)) %>% select(radius, removal, row, model, hit) %>%
  pivot_wider(names_from = model, values_from = hit) %>%
  pivot_longer(c(`Own, other values`, `One big model`), names_to = "model") %>%
  transmute(radius, removal, row, model, municipality = sales$municipality[row], gain = value - `Own model`)
interval <- function(d) {
  m <- d %>% group_by(municipality) %>% summarise(s = sum(gain), n = n())
  set.seed(42)
  b <- replicate(2000, { i <- sample(nrow(m), replace = TRUE); sum(m$s[i]) / sum(m$n[i]) })
  tibble(gain = sum(m$s) / sum(m$n), low = quantile(b, 0.025), high = quantile(b, 0.975))
}
contrast <- gains %>% filter(radius > 0) %>% pivot_wider(names_from = removal, values_from = gain) %>%
  mutate(gain = Nearby - Random, removal = "Nearby less random")
write_table(bind_rows(gains, contrast) %>% group_by(model, radius, removal) %>% group_modify(~ interval(.x)) %>% ungroup(), "nearby_removed_gain")
log_step("Done. Tables are in ", dir_out)
