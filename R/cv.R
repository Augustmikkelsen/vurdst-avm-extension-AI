# ------------------------------------------------------------------------------
# Cross-validation folds
#
# Moved verbatim from Analysis.Rmd (Section 2.4) so that several papers
# can share it. Sourced into the notebook environment with
#   source(here::here("R", "<file>"), local = knitr::knit_global())
# ------------------------------------------------------------------------------


# ------------------------------------------------------------------------------
# Assign cross-validation folds
# ------------------------------------------------------------------------------

assign_cv_folds <- function(data, N, seed = 123) {

  set.seed(seed)

  data %>% 
  group_by(municipality) %>%
  mutate(validation_set = sample(rep(seq_len(N), length.out = n()))) %>%
  ungroup()
  
}


dataset_property_sales_cv <- assign_cv_folds(dataset_property_sales, N = N, seed = 123)
dataset_lot_sales_cv <- assign_cv_folds(dataset_lot_sales, N = N, seed = 123)


# ------------------------------------------------------------------------------
# Check cross-validation folds
# ------------------------------------------------------------------------------

table(dataset_property_sales_cv$validation_set, useNA = "ifany")

table(dataset_lot_sales_cv$validation_set, useNA = "ifany")

stopifnot(all(dataset_property_sales_cv$validation_set %in% seq_len(N)), all(dataset_lot_sales_cv$validation_set %in% seq_len(N)))
