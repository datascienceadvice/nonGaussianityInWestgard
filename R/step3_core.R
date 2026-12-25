# Stage 3 engine: vectorised common-random-numbers simulation and union
# calibration for the Westgard multirule.
#
# Stage 3 architecture (from plan_step3.txt):
#   N = 1: 1_3s, 2_2s, 4_1s and (if active) m-xbar; no R_4s rule.
#   N = 2: the same rules on each level plus cross-level R_4s
#          (|z1 - z2| > 4*lambda) within a run.
# The rejection union excludes the 1_2s warning rule.

source("R/distributions.R")
source("R/step2_core.R")

step3_RNGkind <- function() {
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
}

step3_generate <- function(n, N, B, M, dist = NULL, seed = 1L) {
  step3_RNGkind()
  set.seed(seed)
  if (is.null(dist)) dist <- make_normal()
  mu <- matrix(NA_real_, nrow = B, ncol = N)
  sdv <- matrix(NA_real_, nrow = B, ncol = N)
  eps <- vector("list", N)
  for (l in seq_len(N)) {
    x <- matrix(dist$r(B * n), nrow = B, ncol = n)
    mu[, l] <- rowMeans(x)
    sdv[, l] <- sqrt(rowSums((x - mu[, l])^2) / (n - 1))
    eps[[l]] <- matrix(dist$r(B * M), nrow = B, ncol = M)
  }
  list(n = n, N = N, B = B, M = M, dist = dist$label, seed = seed,
       mu = mu, sd = sdv, eps = eps)
}

step3_z <- function(dat, delta = 0, scale = 1) {
  lapply(seq_len(dat$N), function(l) {
    (delta + scale * dat$eps[[l]] - dat$mu[, l]) / dat$sd[, l]
  })
}

step3_rolling_all_mat <- function(cond, width) {
  B <- nrow(cond); M <- ncol(cond)
  out <- matrix(FALSE, nrow = B, ncol = M)
  if (width < 1L || width > M) return(out)
  if (width == 1L) return(cond)
  cs <- matrixStats::rowCumsums(cond + 0L)
  end <- cs[, width:M, drop = FALSE]
  before <- cbind(0, cs[, 1:(M - width), drop = FALSE])
  out[, width:M] <- (end - before) == width
  out
}

step3_xbar_flags <- function(z_list, xbar_m) {
  B <- nrow(z_list[[1L]]); M <- ncol(z_list[[1L]])
  out <- matrix(FALSE, nrow = B, ncol = M)
  if (xbar_m <= 0L) return(out)
  for (l in seq_along(z_list)) {
    z <- z_list[[l]]
    out <- out | step3_rolling_all_mat(z > 0, xbar_m) |
      step3_rolling_all_mat(z < 0, xbar_m)
  }
  out
}

step3_union_flags <- function(z_list, lambda, xbar_m = 0L, xbar_fixed = NULL) {
  B <- nrow(z_list[[1L]]); M <- ncol(z_list[[1L]])
  N <- length(z_list)
  union <- matrix(FALSE, nrow = B, ncol = M)
  # 1_3s
  for (l in seq_len(N)) union <- union | (abs(z_list[[l]]) > 3 * lambda)
  # 2_2s
  for (l in seq_len(N)) {
    z <- z_list[[l]]
    if (M >= 2L) {
      f <- matrix(FALSE, B, M)
      f[, 2:M] <- (z[, 2:M] > 2 * lambda & z[, 1:(M - 1L)] > 2 * lambda) |
        (z[, 2:M] < -2 * lambda & z[, 1:(M - 1L)] < -2 * lambda)
      union <- union | f
    }
  }
  # R_4s: cross-level only, and only when N=2 (stage 3 architecture)
  if (N == 2L) {
    union <- union | (abs(z_list[[1L]] - z_list[[2L]]) > 4 * lambda)
  }
  # 4_1s
  for (l in seq_len(N)) {
    z <- z_list[[l]]
    union <- union | step3_rolling_all_mat(z > lambda, 4L) |
      step3_rolling_all_mat(z < -lambda, 4L)
  }
  # m_xbar
  if (!is.null(xbar_fixed)) {
    union <- union | xbar_fixed
  } else if (xbar_m > 0L) {
    for (l in seq_len(N)) {
      z <- z_list[[l]]
      union <- union | step3_rolling_all_mat(z > 0, xbar_m) |
        step3_rolling_all_mat(z < 0, xbar_m)
    }
  }
  union
}

step3_rule_flags <- function(z_list, lambda, xbar_m = 0L) {
  B <- nrow(z_list[[1L]]); M <- ncol(z_list[[1L]]); N <- length(z_list)
  f13 <- matrix(FALSE, B, M); f22 <- matrix(FALSE, B, M)
  f41 <- matrix(FALSE, B, M); f10 <- matrix(FALSE, B, M)
  fr4 <- matrix(FALSE, B, M)
  for (l in seq_len(N)) {
    z <- z_list[[l]]
    f13 <- f13 | abs(z) > 3 * lambda
    if (M >= 2L) {
      f22[, 2:M] <- f22[, 2:M] |
        ((z[, 2:M] > 2 * lambda & z[, 1:(M - 1L)] > 2 * lambda) |
           (z[, 2:M] < -2 * lambda & z[, 1:(M - 1L)] < -2 * lambda))
    }
    f41 <- f41 | step3_rolling_all_mat(z > lambda, 4L) |
      step3_rolling_all_mat(z < -lambda, 4L)
    if (xbar_m > 0L) {
      f10 <- f10 | step3_rolling_all_mat(z > 0, xbar_m) |
        step3_rolling_all_mat(z < 0, xbar_m)
    }
  }
  if (N == 2L) fr4 <- abs(z_list[[1L]] - z_list[[2L]]) > 4 * lambda
  list(flags = list(`1_3s` = f13, `2_2s` = f22, `R_4s` = fr4,
                    `4_1s` = f41, `10_xbar` = f10),
       union = f13 | f22 | fr4 | f41 | f10)
}

step3_first_times <- function(union, M) {
  B <- nrow(union)
  out <- rep(as.integer(M) + 1L, B)
  has <- rowSums(union) > 0
  if (any(has)) {
    out[has] <- max.col(union[has, , drop = FALSE], ties.method = "first")
  }
  as.integer(out)
}

step3_metrics <- function(z_list, lambda, xbar_m = 0L, xbar_fixed = NULL) {
  u <- step3_union_flags(z_list, lambda, xbar_m, xbar_fixed)
  r <- rowMeans(u)
  list(q95 = unname(quantile(r, 0.95)), mean = mean(r), rates = r)
}

# Minimal lambda such that the chosen calibration metric is at most target.
step3_find_lambda <- function(z_list, xbar_m, metric = c("q95", "mean"),
                              alpha, lower = 0.1, upper = 5,
                              iterations = 18L, xbar_fixed = NULL) {
  metric <- match.arg(metric)
  val <- function(lam) {
    m <- step3_metrics(z_list, lam, xbar_m, xbar_fixed)
    m[[metric]]
  }
  hi_val <- val(upper)
  lo_val <- val(lower)
  if (lo_val <= alpha) {
    return(list(lambda = lower, feasible = TRUE,
                cal = step3_metrics(z_list, lower, xbar_m, xbar_fixed),
                upper_value = hi_val))
  }
  if (hi_val > alpha) {
    return(list(lambda = NA_real_, feasible = FALSE,
                cal = step3_metrics(z_list, upper, xbar_m, xbar_fixed),
                upper_value = hi_val))
  }
  lo <- lower; hi <- upper
  for (i in seq_len(iterations)) {
    mid <- (lo + hi) / 2
    if (val(mid) <= alpha) hi <- mid else lo <- mid
  }
  lam <- hi
  list(lambda = lam, feasible = TRUE,
       cal = step3_metrics(z_list, lam, xbar_m), upper_value = hi_val)
}

# attribution of union alarms to individual rules for a fixed threshold set.
step3_attribute <- function(z_list, lambda, xbar_m = 0L) {
  rf <- step3_rule_flags(z_list, lambda, xbar_m)
  union <- rf$union
  n_rules <- Reduce(`+`, lapply(rf$flags, function(f) f + 0L))
  only_one <- n_rules == 1L
  counts <- vapply(rf$flags, function(f) sum(f & only_one), numeric(1))
  total_union <- sum(union)
  c(total_union = total_union,
    exclusive = counts,
    exclusive_share = counts / total_union)
}
