# ------------------------------------------------------------------------------
# Paper 2: overlap between lot sales and other sales of the same property
# ------------------------------------------------------------------------------
#
# Two kinds of overlap can make a held-out lot easier to value than a lot on a
# parcel nobody has seen:
#
# - Repeated lot sales. The same property can be sold as a vacant lot more than
#   once. Random folds split such sales, so a test lot can have a sale of the
#   same parcel in its training data. Development and municipality folds keep
#   them together.
# - A later house sale on the same property. The property model is fitted on
#   all house sales, so EV_S at a lot can draw on a sale of the house that was
#   later built on that lot.
#
# The checks reuse the matched experiment (R/matched_experiment.R): its
# folds, fits and gains. Every join here is by `obs_id`, and the rows of the
# matched data are checked against it.

# One row per lot sale (in the order of `lots_cv`): property id, whether the
# property has another lot sale, and whether it has a house sale after this one
lot_links <- function(lots_cv, houses_cv) {
  stopifnot("id" %in% names(lots_cv), "id" %in% names(houses_cv),
            !anyDuplicated(lots_cv$obs_id))
  last_house <- tapply(houses_cv$sales_date_numeric, houses_cv$id, max)
  first_house <- tapply(houses_cv$sales_date_numeric, houses_cv$id, min)
  i <- match(as.character(lots_cv$id), names(last_house))
  data.frame(obs_id = lots_cv$obs_id,
             id = lots_cv$id,
             repeated_lot = duplicated(lots_cv$id) | duplicated(lots_cv$id, fromLast = TRUE),
             house_on_id = !is.na(i),
             house_after = !is.na(i) & last_house[i] > lots_cv$sales_date_numeric,
             house_before = !is.na(i) & first_house[i] < lots_cv$sales_date_numeric)
}

# Counts for the table in the notebook
overlap_counts <- function(links) {
  data.frame(lot_sales = nrow(links),
             properties = length(unique(links$id)),
             repeated_properties = sum(table(links$id) > 1),
             lot_sales_on_repeated = sum(links$repeated_lot),
             lot_sales_with_house_on_id = sum(links$house_on_id),
             lot_sales_with_later_house = sum(links$house_after),
             lot_sales_with_earlier_house = sum(links$house_before))
}

# For each test lot of each split: does its property have another lot sale in
# the training data of that split?
twin_in_training <- function(splits, data) {
  do.call(rbind, lapply(splits, function(s) {
    data.frame(design = s$info$design, fold = s$info$fold, row = s$test,
               twin_in_training = data$id[s$test] %in% data$id[s$training])
  }))
}

# Paired gains by stratum. `strata` has `row` (and `design`, `fold` for
# split-specific strata) and a logical column named in `column`.
gain_by_stratum <- function(predictions, strata, column, by = c("design", "k")) {
  keys <- intersect(c("design", "fold", "row"), names(strata))
  p <- merge(predictions, strata[c(keys, column)], by = keys, all.x = TRUE)
  stopifnot(nrow(p) == nrow(predictions), !anyNA(p[[column]]))
  p$stratum <- ifelse(p[[column]], column, paste("not", column))
  gain_by(p, c(by, "stratum"))
}

# Random folds that keep all lot sales of a property together. The folds are
# assigned within municipality type, as in `outer_splits()`, so a property
# must not span types.
parcel_splits <- function(data, n_folds = 5, seed = 2026, label = "parcel") {
  stopifnot(all(tapply(as.character(data$m), data$id, function(m) length(unique(m))) == 1))
  fold <- group_folds(data, data$id, n_folds, seed)
  stopifnot(all(tapply(fold, data$id, function(f) length(unique(f))) == 1))
  lapply(seq_len(n_folds), function(i) list(key = sprintf("%s_random_%d", label, i), training = which(fold != i),
                                            test = which(fold == i), info = list(design = "random_parcel", fold = i)))
}

# The same outer splits with EV_S from another property model
with_x <- function(splits, x, label) {
  lapply(splits, function(s) {
    s$key <- paste0(label, "_", s$key)
    s$x <- x
    s$info$property_model <- label
    s
  })
}

# The distance experiment of Section 11.2 with EV_S from another property
# model: some of the distances, and the random control at the largest of them
buffer_check_splits <- function(data, x, label, radii = c(0, 1, 5)) {
  near <- Filter(function(s) s$info$radius %in% radii, buffer_splits(data))
  random <- Filter(function(s) s$info$radius == max(radii), random_removal_splits(near, data))
  with_x(c(near, random), x, label)
}

# Gains by distance, and how much larger the gain at the largest distance is
# than when as many lots are removed at random
buffer_check_tables <- function(predictions) {
  by_label <- split(predictions, predictions$property_model)
  list(gains = gain_by(predictions, c("property_model", "design", "radius", "k")),
       contrast = do.call(rbind, lapply(names(by_label), function(label) {
         p <- by_label[[label]]
         random <- p[p$design == "random_removal", ]
         near <- p[p$design == "buffer" & p$radius %in% random$radius, ]
         cbind(property_model = label, gain_contrast(near, random))
       })))
}

# Lot data without the view variables. A constant variable gets no smooth term
# in `amenity_terms()`, so the lot models leave them out.
without_views <- function(data) {
  data[view_variables] <- 0
  stopifnot(!grepl(paste(view_variables, collapse = "|"), amenity_terms(data)))
  data
}
