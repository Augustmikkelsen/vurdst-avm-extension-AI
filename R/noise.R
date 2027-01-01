# ------------------------------------------------------------------------------
# Paper III: noise in sale prices
#
# Notation. The log price of house i sold at time t is y = v + e, where v is the
# log market value and e the transaction noise. For two sales of the same house
#   d = (y2 - y1) - (index change),   Var(d) = 2 sd_e^2 + walk * gap,
# where the walk collects everything that changes the value of the house relative
# to the index. The intercept at gap 0 identifies the noise (Case and Shiller,
# 1987); the walk is not noise in the sale.
# ------------------------------------------------------------------------------

house_attributes <- c("living_space", "lot_size", "number_of_rooms", "number_of_floors",
                      "number_of_bathrooms", "year_built", "house_type", "roof_type",
                      "wall_type", "heating_type")

# Consecutive sales of the same house, one row per pair. `row1`, `row2` are row
# numbers in `data`.
repeat_sale_pairs <- function(data) {

  o <- order(data$id, data$sales_date)
  i <- o[-length(o)]
  j <- o[-1]
  same <- data$id[i] == data$id[j]
  i <- i[same]
  j <- j[same]

  changed <- Reduce(`|`, lapply(house_attributes, function(v) as.character(data[[v]][i]) != as.character(data[[v]][j])))
  works <- pmax(data$year_built[j], data$year_rebuilt[j])

  data.frame(id = data$id[i], row1 = i, row2 = j,
             gap = as.numeric(data$sales_date[j] - data$sales_date[i]) / 365.25,
             dlog = log(data$sales_price[j]) - log(data$sales_price[i]),
             same_price = data$sales_price[i] == data$sales_price[j],
             changed = changed,
             # built or rebuilt from the year of the first sale onwards
             rebuilt = works >= as.integer(format(data$sales_date[i], "%Y")),
             municipality_type = data$municipality_type[i])
}

# Weighted least squares of the squared index-adjusted change on the gap, with
# weights that follow the fitted variance (the third stage of Case and Shiller).
# Returns the noise SD per sale and the walk SD per square root of a year.
fit_variance_line <- function(d, gap, iterations = 20) {

  w <- rep(1, length(d))
  for (k in seq_len(iterations)) {
    b <- coef(lm(d^2 ~ gap, weights = w))
    w <- 1 / pmax(b[1] + b[2] * gap, 1e-4)^2
  }
  c(sd_noise = sqrt(max(b[[1]], 0) / 2), sd_walk = sqrt(max(b[[2]], 0)))
}

# Noise SD from the median instead of the mean of the squared change, which is
# insensitive to the few very large changes: quantile regression of |d| on the
# gap in the variance scale is replaced by the binned scaled MAD.
fit_mad_line <- function(d, gap, bins = 20) {

  b <- cut(gap, unique(quantile(gap, seq(0, 1, length.out = bins + 1))), include.lowest = TRUE)
  v <- tapply(d, b, function(x) mad(x)^2)
  g <- tapply(gap, b, mean)
  n <- table(b)
  f <- coef(lm(v ~ g, weights = as.vector(n) / v^2))
  c(sd_noise = sqrt(max(f[[1]], 0) / 2), sd_walk = sqrt(max(f[[2]], 0)))
}

# Independent draws of the noise make e2 - e1 symmetric, whatever the shape of e.
# Improvements that are not registered only raise the price, so they show up as an
# excess of large increases. This keeps the changes below the typical change for
# the holding period and mirrors them. Owners who avoid selling at a loss would
# thin out this side, so the result can be somewhat low.
typical_change <- function(pairs, bins = 30) {
  b <- cut(pairs$gap, unique(quantile(pairs$gap, seq(0, 1, length.out = bins + 1))), include.lowest = TRUE)
  approx(tapply(pairs$gap, b, mean), tapply(pairs$d, b, median), pairs$gap, rule = 2)$y
}

mirror_lower_side <- function(pairs) {
  pairs$d <- pairs$d - typical_change(pairs)
  lower <- pairs[pairs$d < 0, ]
  upper <- lower
  upper$d <- -upper$d
  rbind(lower, upper)
}


# ------------------------------------------------------------------------------
# Distribution of the noise
# ------------------------------------------------------------------------------

# Maximum likelihood for d = e1 - e2 + w, with e1, e2 independent draws from a
# mixture of three centred normals and w normal with variance growing linearly in
# the gap, itself a mixture of two (most houses change little, some a lot).
# d must be centred. The mixture gives the whole distribution of e, from which
# any accuracy measure of a perfect valuation can be computed.
unpack_noise <- function(p) {
  # capped at 3 log points, so that a component without weight cannot run away
  sd_noise <- pmin(exp(cumsum(c(p[1], exp(p[2]), exp(p[3])))), 3)
  q <- exp(c(0, p[4], p[5]))
  walk <- exp(cumsum(c(p[6], exp(p[7]))))
  list(sd = sd_noise, prob = q / sum(q), walk = walk, prob_walk = c(plogis(p[8]), 1 - plogis(p[8])))
}

noise_loglik <- function(p, d, gap) {
  m <- unpack_noise(p)
  f <- 0
  for (j in 1:3) for (k in j:3) for (l in 1:2) {
    f <- f + (1 + (k > j)) * m$prob[j] * m$prob[k] * m$prob_walk[l] *
      dnorm(d, 0, sqrt(m$sd[j]^2 + m$sd[k]^2 + m$walk[l]^2 * gap))
  }
  sum(log(pmax(f, 1e-300)))
}

fit_noise_mixture <- function(d, gap, start = c(log(0.04), log(0.8), log(1), -0.5, -2.5, log(0.03), log(1), 1.5)) {
  o <- optim(start, function(p) -noise_loglik(p, d, gap), method = "BFGS",
             control = list(maxit = 500, reltol = 1e-10))
  c(unpack_noise(o$par), list(par = o$par, loglik = -o$value, convergence = o$convergence))
}

# Accuracy of a perfect valuation when the price is value * exp(e): the smallest
# attainable LMAPE and RMSLE and the largest attainable shares within 10% and 20%.
perfect_accuracy <- function(m) {
  within <- function(tau) sum(m$prob * (pnorm(-log(1 - tau) / m$sd) - pnorm(-log(1 + tau) / m$sd)))
  c(LMAPE = sum(m$prob * m$sd) * sqrt(2 / pi), RMSLE = sqrt(sum(m$prob * m$sd^2)),
    PM10 = within(0.10), PM20 = within(0.20))
}

# Bounds that need no assumption on the shape of e, only that the two draws are
# independent with the same distribution and that d holds nothing but e2 - e1:
#   E|d| / 2 <= E|e - median(e)| <= E|d|, and
#   P(|e| > delta) >= P(|d| > 2 delta) / 2  (a union bound).
# The tolerance of 20% is asymmetric in logs, so its full width is used.
distribution_free_bounds <- function(d) {
  width <- function(tau) log(1 + tau) - log(1 - tau)
  c(LMAPE_low = mean(abs(d)) / 2, LMAPE_high = mean(abs(d)),
    PM10_max = 1 - mean(abs(d) > width(0.10)) / 2, PM20_max = 1 - mean(abs(d) > width(0.20)) / 2)
}


# ------------------------------------------------------------------------------
# Near-identical neighbours
# ------------------------------------------------------------------------------

# Pairs of sales of different houses among each sale's k nearest sales, within
# `max_years` of each other. `alike` marks pairs with the same type, materials,
# heating and bathrooms, and nearly the same size, lot and building year.
neighbour_pairs <- function(data, k = 60, max_years = 1) {

  xy <- as.matrix(data[, c("coordinate_east", "coordinate_north")])
  nn <- FNN::get.knn(xy, k = k)
  i <- rep(seq_len(nrow(data)), k)
  j <- as.vector(nn$nn.index)
  distance <- as.vector(nn$nn.dist)

  # each unordered pair once
  key <- pmin(i, j) * (nrow(data) + 1) + pmax(i, j)
  keep <- !duplicated(key) & data$id[i] != data$id[j] &
    abs(data$sales_date_numeric[i] - data$sales_date_numeric[j]) <= max_years
  i <- i[keep]
  j <- j[keep]

  equal <- function(v) as.character(data[[v]][i]) == as.character(data[[v]][j])
  close <- function(v, tolerance) abs(data[[v]][i] - data[[v]][j]) <= tolerance
  relative <- function(v, tolerance) abs(log(data[[v]][i] / data[[v]][j])) <= tolerance

  alike <- equal("house_type") & equal("wall_type") & equal("roof_type") & equal("heating_type") &
    equal("number_of_bathrooms") & relative("living_space", 0.05) & relative("lot_size", 0.10) &
    close("year_built", 3) & close("year_rebuilt", 3)

  data.frame(row1 = i, row2 = j, distance = distance[keep], alike = alike)
}


# ------------------------------------------------------------------------------
# Houses sold three times
# ------------------------------------------------------------------------------

# For consecutive changes d1 = e2 - e1 + w1 and d2 = e3 - e2 + w2, the noise of
# the middle sale enters with opposite signs, so Var(e2) = -Cov(d1, d2) as long
# as the true changes w1 and w2 are uncorrelated. Unregistered improvements
# between two sales end up in w and do not count as noise, unlike in the
# intercept of fit_variance_line(). Trends that a house keeps over both periods
# make the covariance less negative and the estimate too low.
middle_sale_pairs <- function(pairs) {
  k <- match(pairs$row2, pairs$row1)
  has <- !is.na(k)
  data.frame(id = pairs$id[has], d1 = pairs$d[has], d2 = pairs$d[k[has]],
             gap1 = pairs$gap[has], gap2 = pairs$gap[k[has]],
             municipality_type = pairs$municipality_type[has])
}

middle_sale_noise <- function(triples) sqrt(max(0, -cov(triples$d1, triples$d2)))


# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------

# Accuracy of log errors e = log(price) - log(prediction)
error_measures <- function(e, w = rep(1, length(e))) {
  mean_w <- function(x) sum(w * x) / sum(w)
  c(LMAPE = mean_w(abs(e)), RMSLE = sqrt(mean_w(e^2)),
    PM10 = mean_w(abs(exp(-e) - 1) <= 0.10), PM20 = mean_w(abs(exp(-e) - 1) <= 0.20))
}

# Percentile interval from resampling whole houses (or other clusters)
# `cores` above 1 needs Linux or macOS and gives the same result
cluster_bootstrap <- function(data, cluster, statistic, B = 200, seed = 1, cores = 1) {
  set.seed(seed)
  groups <- split(seq_len(nrow(data)), cluster)
  samples <- replicate(B, sample.int(length(groups), replace = TRUE), simplify = FALSE)
  draws <- parallel::mclapply(samples, function(s) {
    statistic(data[unlist(groups[s], use.names = FALSE), , drop = FALSE])
  }, mc.cores = cores)
  draws <- do.call(cbind, draws)
  cbind(estimate = statistic(data), low = apply(draws, 1, quantile, 0.025), high = apply(draws, 1, quantile, 0.975))
}
