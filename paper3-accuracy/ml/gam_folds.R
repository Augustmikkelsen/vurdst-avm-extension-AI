# ------------------------------------------------------------------------------
# Paper 1's GAM on any set of folds, as the base of the delta model.
#
#   Rscript paper3-accuracy/ml/gam_folds.R <scheme> <left out> [threads] [extended]
#
# <scheme>    paper1, block5km (columns fold_* of folds.csv) or fwdYYYY (sales
#             before 1 January YYYY)
# <left out>  folds that are not used, for example 1, or 12 for folds 1 and 2.
#             For fwdYYYY: 0 for all earlier sales, 1 or 2 to leave out half of
#             the houses.
#
# extended    adds curves for the surrounding housing stock and open data, and lets
#             the effects of size, age, bathrooms and time differ between
#             municipalities. Needs gam_variables.csv from features.py.
#
# Writes the log prediction for every property sale to gam/<scheme>_<left out>.csv.
# Same formula and basis sizes as Paper 1, fitted with discretised covariates so
# that it runs in a few GB (see fast_property_x() in R/matched_experiment.R).
# ------------------------------------------------------------------------------

suppressMessages(library(mgcv))
arguments <- commandArgs(trailingOnly = TRUE)
scheme <- arguments[1]
left_out <- as.integer(strsplit(arguments[2], "")[[1]])
threads <- if (length(arguments) > 2) as.integer(arguments[3]) else 1
extended <- length(arguments) > 3 && arguments[4] == "extended"

source(here::here("R", "paths.R"))
dir_ml <- file.path(paper_output_dir("paper3"), "ml")
dir.create(file.path(dir_ml, "gam"), showWarnings = FALSE)
target <- file.path(dir_ml, "gam", sprintf("%s%s_%s.csv", if (extended) "extended_" else "", scheme, arguments[2]))
if (file.exists(target)) quit()

sales <- readRDS(file.path(dir_ml, "property_sales.rds"))
year <- as.integer(format(sales$sales_date, "%Y"))
cutoff <- NA
if (startsWith(scheme, "fwd")) {
  cutoff <- as.integer(sub("fwd", "", scheme))
  half <- (sales$id * 7919) %% 2 + 1
  training <- year < cutoff & !half %in% left_out
} else {
  fold <- data.table::fread(file.path(dir_ml, "folds.csv"))[[paste0("fold_", scheme)]]
  training <- !fold %in% left_out
}

# The formula is read from Paper 1's notebook, so the two cannot drift apart
notebook <- readLines(here::here("paper1-gam", "analysis.Rmd"))
first <- grep("^make_gam2_formula <- function", notebook)
last <- first - 1 + grep("^}", notebook[first:length(notebook)])[1]
eval(parse(text = notebook[first:last]))

reference <- list(
  coordinate_east = 697000, coordinate_north = 6150000, sales_date_numeric = 2024,
  year_built = 1970, year_rebuilt = 1970, living_space = 140, lot_size = 800,
  number_of_bathrooms = 1, coast_distance = 1500, lake_distance = 500, stream_distance = 1000,
  road_distance = 2000, highway_distance = 2000, train_station_distance = 2000,
  railway_distance = 1000, windturbine_distance = 3000, ocean_view = 0, lake_view = 0,
  forest_size = 0
)

round_coordinates <- function(data, grid_m = 500) {
  data$coordinate_east <- round(data$coordinate_east / grid_m) * grid_m
  data$coordinate_north <- round(data$coordinate_north / grid_m) * grid_m
  data
}

formula <- make_gam2_formula(1500, 10, reference)

if (extended) {
  # At most 400 distinct values each, which keeps the discretised fit small
  coarse <- function(x) {
    cuts <- unique(quantile(x, seq(0, 1, length.out = 401), names = FALSE))
    if (length(cuts) <= 50) return(x)
    cuts[findInterval(x, (head(cuts, -1) + tail(cuts, -1)) / 2) + 1]
  }
  standardise <- function(x, digits) round(as.numeric(scale(x)), digits)
  extra <- lapply(data.table::fread(file.path(dir_ml, "gam_variables.csv"), data.table = FALSE), coarse)
  sales[names(extra)] <- extra
  sales$place <- factor(as.character(sales$municipality))
  sales$z_space <- standardise(log(sales$living_space), 2)
  sales$z_lot <- standardise(log(pmax(sales$lot_size, 1)), 1)
  sales$z_built <- standardise(pmax(sales$year_built, 1880), 2)
  sales$z_bathrooms <- standardise(pmin(sales$number_of_bathrooms, 4), 6)
  sales$z_time <- standardise(sales$sales_date_numeric, 2)
  curves <- sprintf("s(%s, k = %d)", names(extra), ifelse(names(extra) == "number_of_rooms", 5, 10))
  slopes <- sprintf('s(place, %s, bs = "re")', c("z_space", "z_lot", "z_built", "z_bathrooms", "z_time"))
  formula <- update(formula, as.formula(paste("~ . + factor(number_of_floors) +",
                                              paste(c(curves, 's(place, bs = "re")', slopes), collapse = " + "))))
}

model <- bam(formula, data = round_coordinates(sales[training, ]),
             family = tw(link = "log"), method = "fREML", discrete = 1e6, nthreads = threads,
             control = gam.control(epsilon = 1e-4, maxit = 25))

# After the last training date the time smooths are held constant
if (!is.na(cutoff)) sales$sales_date_numeric <- pmin(sales$sales_date_numeric, cutoff - 0.02)
# discrete = FALSE: otherwise predict() returns to mgcv's coarse default grid
link <- as.numeric(predict(model, sales, block.size = 20000, discrete = FALSE))
data.table::fwrite(data.frame(row = seq_along(link), gam = link), target)
