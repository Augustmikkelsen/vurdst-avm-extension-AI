# ------------------------------------------------------------------------------
# Variable transformation, imputation and sample split
#
# Moved verbatim from Analysis.Rmd (Section 2.3) so that several papers
# can share it. Sourced into the notebook environment with
#   source(here::here("R", "<file>"), local = knitr::knit_global())
# ------------------------------------------------------------------------------


# ------------------------------------------------------------------------------
# Reference and imputation values
# ------------------------------------------------------------------------------

variable_spec <- tribble(~variable, ~reference, ~imputation,
                         "coordinate_east", 697000, NA,
                         "coordinate_north", 6150000, NA,
                         "sales_date_numeric", 2024, NA,
                         "year_built", 1970, NA,
                         "year_rebuilt", 1970, 1970,
                         "living_space", 140, NA,
                         "lot_size", 800, NA,
                         "number_of_bathrooms", 1, NA,
                         "coast_distance", 1500, 1500,
                         "lake_distance",  500,  500,
                         "stream_distance", 1000, 1000,
                         "road_distance", 2000, 2000,
                         "highway_distance", 2000, 2000,
                         "train_station_distance", 2000, 2000,
                         "railway_distance", 1000, 1000,
                         "windturbine_distance", 3000, 3000,
                         "ocean_view", 0, NA,
                         "lake_view", 0, NA,
                         "forest_size", 0, NA,
                         "maximum_coverage_percentage", 30, 30,
                         "subdivision_size", 700, 700)

reference_values <- setNames(variable_spec$reference, variable_spec$variable)
imputation_values <- setNames(variable_spec$imputation, variable_spec$variable)


# ------------------------------------------------------------------------------
# Factor reference levels
# ------------------------------------------------------------------------------

factor_references <- c(municipality_type = "Provincial",
                       municipality = "Køge",
                       house_type = "Detached",
                       roof_type = "Fiber cement",
                       wall_type = "Brick",
                       heating_type = "District heating")

for (v in names(factor_references)) {

  dataset[[v]] <- relevel(factor(dataset[[v]]), ref = factor_references[[v]])
  
}


# ------------------------------------------------------------------------------
# Auxiliary date variable
# ------------------------------------------------------------------------------

dataset <- dataset %>% mutate(sales_date = as.Date(sales_date), sales_date_numeric = decimal_date(sales_date))


# ------------------------------------------------------------------------------
# Missing values
# ------------------------------------------------------------------------------

# Missing rebuilding years and rebuilding years before the reference year
# are assigned the reference value.

dataset <- dataset %>% mutate(year_rebuilt = if_else(is.na(year_rebuilt) | year_rebuilt < reference_values[["year_rebuilt"]],
                              reference_values[["year_rebuilt"]],
                              year_rebuilt))

# Impute remaining variables with explicitly defined imputation values.

variables_to_impute <- variable_spec %>%
                       filter(!is.na(imputation), variable != "year_rebuilt") %>%
                       pull(variable)

for (v in variables_to_impute) {

  dataset[[v]] <- replace_na(dataset[[v]], imputation_values[[v]])
  
}


# ------------------------------------------------------------------------------
# Auxiliary variables
# ------------------------------------------------------------------------------

dataset <- dataset %>% mutate(number_of_divisions = pmax(1, floor(lot_size / subdivision_size)))

# ------------------------------------------------------------------------------
# Separate property sales, lot sales and valuation properties
# ------------------------------------------------------------------------------

dataset_property_sales <- dataset %>%
                          filter(type == "Property sale") %>%
                          mutate(type = factor(type, levels = c("Lot sale", "Property sale")),
                                 type_ordered = ordered(type, levels = c("Lot sale", "Property sale")))

dataset_lot_sales <- dataset %>%
                     filter(type == "Lot sale") %>%
                     mutate(type = factor(type, levels = c("Lot sale", "Property sale")),
                            type_ordered = ordered(type, levels = c("Lot sale", "Property sale")))

dataset_properties <- dataset %>%
                      filter(type == "Property") %>%
                      mutate(sales_date_numeric = reference_values[["sales_date_numeric"]])


# ------------------------------------------------------------------------------
# Check preprocessing
# ------------------------------------------------------------------------------

# No missing values should remain in the property-sales modelling data.
stopifnot(!anyNA(dataset_property_sales))
