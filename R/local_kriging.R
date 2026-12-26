# ------------------------------------------------------------------------------
# Local kriging of residuals in space and time
#
# A fitted model leaves residuals that are alike for sales close to each other
# in space and time. These functions estimate how alike they are and predict the
# residual at a new place and date from the nearest sales, with a variance. Far
# from any sale the predicted residual goes to zero, so the prediction goes back
# to the fitted model without a separate rule for blending.
#
# The covariance of two residuals at distance d (km) and time apart u (years) is
#   s1 exp(-d / r1 - u / t1) + s2 exp(-d / r2 - u / t2),
# plus the variance `nugget` for a single sale. Each prediction uses the nearest
# sales only, so the cost grows linearly with the number of predictions.
#
# Data need the columns `east` and `north` (km) and `t` (decimal year).
# ------------------------------------------------------------------------------

kriging_names <- c("s1", "r1", "t1", "s2", "r2", "t2", "nugget")
kriging_start <- c(s1 = 0.05, r1 = 0.3, t1 = 8, s2 = 0.04, r2 = 3, t2 = 20, nugget = 0.012)

# Kilometres that count as much as one year when neighbours are chosen
km_per_year <- 0.1

residual_covariance <- function(d, u, p) {
  p[["s1"]] * exp(-d / p[["r1"]] - u / p[["t1"]]) + p[["s2"]] * exp(-d / p[["r2"]] - u / p[["t2"]])
}

nearest_sales <- function(from, to, k) {
  scaled <- function(data) cbind(data$east, data$north, data$t * km_per_year)
  nabor::knn(scaled(from), scaled(to), k = min(k, nrow(from)))$nn.idx
}

# Distances in space and time between the neighbours of every target. They do
# not depend on the covariance parameters, so they are computed once. Targets
# with the same number of neighbours are handled together: element [i, a, b]
# belongs to target i and its neighbours a and b. `neighbours` has a zero where a
# target has fewer neighbours than columns; the zeros must come last.
kriging_geometry <- function(from, to, neighbours) {
  count <- rowSums(neighbours > 0)
  lapply(split(seq_len(nrow(neighbours)), count), function(target) {
    k <- count[target[1]]
    if (k == 0) return(list(target = target, k = 0))
    index <- neighbours[target, seq_len(k), drop = FALSE]
    e <- matrix(from$east[index], ncol = k); n <- matrix(from$north[index], ncol = k); t <- matrix(from$t[index], ncol = k)
    list(target = target, k = k, index = index,
         d = sqrt((e - to$east[target])^2 + (n - to$north[target])^2), u = abs(t - to$t[target]),
         dd = lapply(seq_len(k), function(b) sqrt((e - e[, b])^2 + (n - n[, b])^2)),
         uu = lapply(seq_len(k), function(b) abs(t - t[, b])))
  })
}

# Mean and variance of a new sale given its neighbours. The Cholesky factor of
# the neighbours' covariance is computed for all targets at once, column by
# column, which avoids a loop over targets.
krige <- function(geometry, residual, p, n_targets) {
  out <- matrix(NA_real_, n_targets, 2, dimnames = list(NULL, c("mean", "variance")))
  total <- p[["s1"]] + p[["s2"]] + p[["nugget"]]
  for (g in geometry) {
    if (g$k == 0) { out[g$target, ] <- rep(c(0, total), each = length(g$target)); next }
    k <- g$k; n <- length(g$target)
    z <- matrix(residual[g$index], ncol = k)
    cross <- residual_covariance(g$d, g$u, p)
    factor <- vector("list", k)  # factor[[b]][, a] is element (a, b), a >= b
    a_z <- matrix(0, n, k); a_c <- matrix(0, n, k)
    for (b in seq_len(k)) {
      column <- residual_covariance(g$dd[[b]], g$uu[[b]], p)
      column[, b] <- column[, b] + p[["nugget"]]
      right_z <- z[, b]; right_c <- cross[, b]
      for (j in seq_len(b - 1)) {
        column <- column - factor[[j]] * factor[[j]][, b]
        right_z <- right_z - factor[[j]][, b] * a_z[, j]
        right_c <- right_c - factor[[j]][, b] * a_c[, j]
      }
      root <- sqrt(column[, b])
      factor[[b]] <- column / root
      a_z[, b] <- right_z / root; a_c[, b] <- right_c / root
    }
    out[g$target, 1] <- rowSums(a_c * a_z)
    out[g$target, 2] <- total - rowSums(a_c^2)
  }
  out
}

# Covariance parameters by (approximate) maximum likelihood: the sales are put
# in random order and each is predicted from its nearest predecessors (Vecchia,
# 1988). `n_evaluate` sales enter the likelihood, which is enough for seven
# parameters. The search runs until Nelder-Mead reaches its tolerance; at
# the earlier limit of 180 iterations almost every fit stopped short.
fit_residual_covariance <- function(data, residual, neighbours = 12, n_evaluate = 2500, candidates = 80,
                                    start = kriging_start, maxit = 4000, seed = 1) {
  stopifnot(length(residual) == nrow(data), all(is.finite(residual)))
  set.seed(seed)
  o <- sample(nrow(data))
  from <- data[o, c("east", "north", "t")]; residual <- residual[o]
  evaluate <- seq(nrow(from) - min(nrow(from), n_evaluate) + 1, nrow(from))
  near <- nearest_sales(from, from[evaluate, ], candidates)
  earlier <- t(vapply(seq_along(evaluate), function(i) {
    j <- near[i, near[i, ] < evaluate[i]]
    c(j, integer(neighbours))[seq_len(neighbours)]
  }, integer(neighbours)))
  geometry <- kriging_geometry(from, from[evaluate, ], earlier)
  minus_log_likelihood <- function(log_p) {
    p <- as.list(setNames(exp(log_p), kriging_names))
    if (max(p$r1, p$r2, p$t1, p$t2) > 200 || p$r1 > p$r2) return(1e9)
    k <- krige(geometry, residual, p, length(evaluate))
    value <- sum(log(k[, 2]) + (residual[evaluate] - k[, 1])^2 / k[, 2]) / 2
    if (is.finite(value)) value else 1e9
  }
  best <- optim(log(start[kriging_names]), minus_log_likelihood, method = "Nelder-Mead", control = list(maxit = maxit, reltol = 1e-6))
  # The parameters carry a record of the fit: optim's convergence code (0 when
  # the tolerance was reached, 1 when maxit was), the minimised value and the
  # number of evaluations and of sales in the likelihood
  structure(setNames(exp(best$par), kriging_names),
            fit = c(convergence = best$convergence, value = best$value, evaluations = unname(best$counts[1]), n = length(evaluate)))
}

# Predicted residual at the rows of `to`, with the variance of a new sale there.
# Leave out the nugget to get the variance of the price level instead.
predict_residual <- function(data, residual, to, p, neighbours = 50, block = 5000) {
  p <- as.list(p)
  blocks <- split(seq_len(nrow(to)), ceiling(seq_len(nrow(to)) / block))
  out <- do.call(rbind, lapply(blocks, function(i) {
    target <- to[i, c("east", "north", "t")]
    krige(kriging_geometry(data, target, nearest_sales(data, target, neighbours)), residual, p, length(i))
  }))
  data.frame(residual = out[, 1], variance = out[, 2], row.names = NULL)
}
