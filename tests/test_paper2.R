# ------------------------------------------------------------------------------
# Tests of Paper 2's functions on simulated data
#
#   Rscript tests/test_paper2.R
#
# Takes under a minute and needs neither the data nor any fitted model. The
# tests cover what a wrong result in the paper would most likely come from: test
# lots that leak into the training data, a comparison of different lots, and
# land values that depend on the standard house where theory says they cannot.
# ------------------------------------------------------------------------------

suppressMessages({library(dplyr); library(mgcv)})
source(here::here("R", "matched_experiment.R")); source(here::here("R", "standard_house.R")); source(here::here("R", "overlap_checks.R"))

# What the notebook defines before it sources these files
municipality_type_levels <- c("Capital", "Large city", "Commuter", "Provincial", "Rural")
T_ref <- 2024; N <- 4; matched_workers <- 1; matched_lambda_grid <- c(0, 0.25, 1)
matched_spatial_grid <- c(0, 25)
cached <- function(key, expr) force(expr)

passed <- 0
check <- function(what, ok) {
  if (!isTRUE(ok)) stop("FAILED: ", what, call. = FALSE)
  passed <<- passed + 1
  message("ok  ", what)
}
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")

# Simulated lots: 40 municipalities, lots sold in clusters, elasticity 1.3
set.seed(1)
n <- 1500
town <- data.frame(municipality = sprintf("town %02d", 1:40), m = rep(municipality_type_levels, 8), e = runif(40, 450, 850), n = runif(40, 6060, 6390))
i <- sample(40, n, replace = TRUE); site <- sample(12, n, replace = TRUE)
lots <- data.frame(row = seq_len(n), obs_id = seq_len(n) + 1000, transaction_key = paste("Lot sale", seq_len(n)),
                   m = factor(town$m[i], municipality_type_levels), municipality = town$municipality[i],
                   east = town$e[i] + (site %% 4) * 2 + rnorm(n, 0, 0.03), north = town$n[i] + (site %/% 4) * 2 + rnorm(n, 0, 0.03),
                   t = runif(n, 2014, 2024), floor_area = runif(n, 150, 400), rest_area = runif(n, 300, 900), coverage_missing = factor(sample(0:1, n, TRUE)))
for (v in amenity_variables) lots[[v]] <- if (v %in% view_variables) rpois(n, 0.3) * 50 else runif(n, 0, 5000)
lots$x <- log(2e6) + 0.3 * sin(lots$east / 60) + 0.2 * cos(lots$north / 50) + rnorm(40, 0, 0.15)[i]
lots$price <- exp(1.3 * (lots$x - log(2e6)) + log(6e5) + rnorm(n, 0, 0.15))
lots$development <- find_developments(lots)

# ---- Hold-out designs ----------------------------------------------------------

near <- nabor::knn(coordinates_km(lots), k = 50)
pair <- cbind(rep(seq_len(n), 50), as.vector(near$nn.idx))[as.vector(near$nn.dists) <= 0.1, ]
check("lots within 100 m of each other are in one development", all(lots$development[pair[, 1]] == lots$development[pair[, 2]]))
for (design in c("random", "development", "municipality")) {
  s <- outer_splits(lots, design)
  check(paste(design, "folds: every lot is tested once and never used for its own estimation"),
        identical(sort(unlist(lapply(s, `[[`, "test"))), seq_len(n)) && all(vapply(s, function(z) length(intersect(z$training, z$test)) == 0, TRUE)))
  if (design != "random") check(paste("no", design, "is in both parts of a split"),
        all(vapply(s, function(z) length(intersect(lots[[design]][z$training], lots[[design]][z$test])) == 0, TRUE)))
}
buffers <- buffer_splits(lots, rounds = 3)
check("no lot sale within the radius of a test lot is left", all(vapply(buffers, function(s) min(nearest_distance(lots[s$training, ], lots[s$test, ])) > s$info$radius || s$info$radius == 0, TRUE)))
control <- random_removal_splits(buffers, lots)
wide <- Filter(function(s) s$info$radius > 0, buffers)
check("the random control tests the same lots with as many training lots",
      all(mapply(function(a, b) identical(a$test, b$test) && length(a$training) == length(b$training) && length(intersect(b$training, b$test)) == 0, wide, control)))
inner <- inner_splits(outer_splits(lots, "municipality"), lots)
outer <- outer_splits(lots, "municipality")
check("tuning never sees the outer test lots", all(vapply(inner, function(s) length(intersect(c(s$training, s$test), outer[[s$info$fold]]$test)) == 0, TRUE)))

# ---- Comparisons ---------------------------------------------------------------

arm <- function(noise) data.frame(row = lots$row, fold = 1, municipality = lots$municipality, price = lots$price,
                                  hit = 100 * (runif(n) < noise), log_error = runif(n))
a <- arm(0.6); b <- arm(0.4)
check("paired_gain() is the difference in the share of hits", all.equal(paired_gain(a, b, draws = 50)$gain, mean(a$hit) - mean(b$hit)))
check("paired_gain() does not depend on the order of the rows", all.equal(paired_gain(a, b[sample(n), ], draws = 50)$gain, mean(a$hit) - mean(b$hit)))
check("paired_gain() stops when a lot is missing", fails(paired_gain(a, b[-1, ], draws = 5)))
check("a failed parallel worker stops the run", fails(stop_if_failed(list(1, NULL), c("a", "b"))))
p <- run_splits(outer_splits(lots, "random"), lots)
check("reordered data are not scored against old predictions", fails(add_outcome(p, lots[rev(seq_len(n)), ])))
near_arm <- function(gain) rbind(cbind(a, with_ev = TRUE), cbind(b, with_ev = FALSE)) %>% mutate(model = "matched", k = 25, radius = 5)
check("gain_contrast() is zero for equal inputs", gain_contrast(near_arm(), near_arm(), draws = 20)$difference == 0)
check("gain_contrast() stops when an arm lacks lots", fails(gain_contrast(near_arm()[-1, ], near_arm(), draws = 5)))

# ---- Hybrid with local weighting -----------------------------------------------

q <- p; q$k <- ifelse(q$k == 0, 400, 25)
mixed <- blend(q, 0.25)
detailed <- q[!q$with_ev & q$k == 400, ]; coarse <- q[q$with_ev & q$k == 25, ]
coarse <- coarse[match(detailed$row, coarse$row), ]
w <- exp(-detailed$distance / 0.25)
check("the blend is the weighted geometric mean", all.equal(mixed$prediction, exp(w * log(detailed$prediction) + (1 - w) * log(coarse$prediction))))
check("a range of zero gives the coarse hybrid", all.equal(blend(q, 0)$prediction, coarse$prediction))

# ---- The choice of standard house (Proposition 1) --------------------------------

factors <- c(Capital = 1.3, `Large city` = 1.4, Commuter = 1.5, Provincial = 1.5, Rural = 1.8)
rescaling <- data.frame(house = "other", municipality_type = names(factors), ratio_mean = unname(factors))
values <- values_by_house(lots, lots, rescaling, c("reference", "other"))
change <- house_changes(values); change <- setNames(change$max, change$curve)
check("curves with regional levels do not depend on the standard house", all(change[c("loglinear_levels", "loglinear_regional", "smooth_centred", "regional")] < 1e-3))
check("national curves do", all(change[c("unit", "linear", "loglinear", "smooth")] > 1))
elasticity <- function(h) coef(fit_gamma("price ~ m + x", change_house(lots, house_shift(rescaling, h), lots)))[["x"]]
check("the elasticity is the same for both houses", abs(elasticity("reference") - elasticity("other")) < 1e-5)

# The factors between two houses are recovered from the values of the stock
stock <- data.frame(obs_id = 1:3000, municipality_type = sample(municipality_type_levels, 3000, TRUE), year_built = sample(c(1970, 1990, 2020), 3000, TRUE), living_space = sample(c(100, 140), 3000, TRUE))
type_effect <- log(factors)[stock$municipality_type]
ev <- data.frame(obs_id = stock$obs_id)
for (j in 1:4) {
  reference <- exp(rnorm(3000, 14.5, 0.3))
  ev[[paste0("ev_s__reference_actual_T__Model", j)]] <- reference
  ev[[paste0("ev__Model", j)]] <- reference * exp((stock$year_built == 2020) * type_effect + (stock$year_built == 1990) * 0.1 + (stock$living_space == 100) * -0.2)
}
found <- building_factors(stock, ev, list(reference = list(year_built = 1970, living_space = 140), new = list(year_built = 2020, living_space = 140)))
check("building_factors() recovers the factors", max(abs(found$ratio_mean / factors[found$municipality_type] - 1)) < 1e-6)

# ---- Overlap ---------------------------------------------------------------------

check("a constant view variable gets no term", !grepl("ocean_view", amenity_terms(without_views(lots))))
message(passed, " checks passed")
