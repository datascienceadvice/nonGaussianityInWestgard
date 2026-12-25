# Step 2 simulation engine: threshold policies, N control levels and ARL diagnostics.
# Works with the physical R installation at D:/R/R-4.3.1 and existing packages only.

source("R/distributions.R")
source("R/westgard.R")

step2_rng_kind <- function() {
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
}

# Two-sided candidates for one policy.
#   Classic       (1, 2, 3, 4)
#   Tol_only3     (1, 2, L, 4)          only 1_3s is calibrated
#   Tol_scale2    (1, 2L/3, L, 4)       1_2s/2_2s threshold is scaled
#   Tol_scale_all (L/3, 2L/3, L, 4L/3) all amplitude thresholds are scaled
# 10_xbar has no amplitude parameter and is unchanged by these policies.
step2_policy_table <- function(n, target_pfr, confidence, tol_factors,
                               include = c("Classic", "Tol_only3",
                                           "Tol_scale2", "Tol_scale_all")) {
  idx <- which(tol_factors$n == n &
                 abs(tol_factors$target_pfr - target_pfr) < 1e-12 &
                 abs(tol_factors$confidence - confidence) < 1e-12)
  if (length(idx) != 1L) stop("tolerance factor row not found")
  L <- tol_factors$k_tolerance[idx]
  c_scale <- L / 3
  p <- data.frame(
    policy = c("Classic", "Tol_only3", "Tol_scale2", "Tol_scale_all"),
    target_pfr = c(NA_real_, target_pfr, target_pfr, target_pfr),
    confidence = c(NA_real_, confidence, confidence, confidence),
    k_ti = c(NA_real_, L, L, L),
    k1 = c(1, 1, 1, c_scale),
    k2 = c(2, 2, 2 * c_scale, 2 * c_scale),
    k3 = c(3, L, L, L),
    k4 = c(4, 4, 4, 4 * c_scale),
    stringsAsFactors = FALSE
  )
  p[match(include, p$policy), , drop = FALSE]
}

all_rule_flags_step2 <- function(z, k1, k2, k3, k4) {
  f12 <- abs(z) > k2
  f13 <- abs(z) > k3
  m <- length(z)
  f22 <- rep(FALSE, m)
  if (m >= 2L) {
    f22[2:m] <- (z[2:m] > k2 & z[1:(m - 1L)] > k2) |
      (z[2:m] < -k2 & z[1:(m - 1L)] < -k2)
  }
  fr4 <- rep(FALSE, m)
  if (m >= 2L) fr4[2:m] <- abs(z[2:m] - z[1:(m - 1L)]) > k4
  f41 <- rolling_all(z > k1, 4L) | rolling_all(z < -k1, 4L)
  f10 <- rolling_all(z > 0, 10L) | rolling_all(z < 0, 10L)
  multi <- f13 | f22 | fr4 | f41 | f10
  cbind(`1_2s` = f12, `1_3s` = f13, `2_2s` = f22, `R_4s` = fr4,
        `4_1s` = f41, `10_xbar` = f10, multi = multi)
}

first_trigger_step2 <- function(flags) {
  # flags is M x R; append a guaranteed TRUE so that "no trigger" gives M+1.
  max.col(t(rbind(flags, TRUE)), ties.method = "first")
}

lag1_prob_step2 <- function(flags) {
  m <- nrow(flags)
  if (m < 2L) return(rep(NA_real_, ncol(flags)))
  prev <- flags[1:(m - 1L), , drop = FALSE]
  nxt <- flags[2:m, , drop = FALSE]
  num <- colSums(prev & nxt)
  den <- colSums(prev)
  ifelse(den > 0, num / den, NA_real_)
}

# ARL summary from first-trigger times. A value > M is right-censored at M.
arl_stats_step2 <- function(first, M) {
  first <- as.integer(first)
  ok <- is.finite(first)
  first <- first[ok]
  if (!length(first)) {
    return(list(arl_mean_trunc = NA_real_, arl_median_km = NA_real_,
                arl_rmst_M = NA_real_, arl_censor_share = NA_real_,
                arl_q25 = NA_real_, arl_q75 = NA_real_, n = 0L))
  }
  event <- first <= M
  time <- pmin(first, M)
  # Kaplan-Meier survival, median and restricted mean survival to M.
  surv <- 1
  prev <- 0
  median_km <- NA_real_
  rmst <- 0
  for (tt in sort(unique(time))) {
    at_risk <- sum(time >= tt)
    d <- sum(time == tt & event)
    rmst <- rmst + surv * (tt - prev)
    if (d > 0) surv <- surv * (1 - d / at_risk)
    if (is.na(median_km) && surv <= 0.5) median_km <- tt
    prev <- tt
  }
  if (prev < M) rmst <- rmst + surv * (M - prev)
  list(
    arl_mean_trunc = mean(time),
    arl_median_km = median_km,
    arl_rmst_M = rmst,
    arl_censor_share = mean(!event),
    arl_q25 = unname(quantile(time, 0.25)),
    arl_q75 = unname(quantile(time, 0.75)),
    n = length(time)
  )
}

# Run one group: fixed n, distribution, N, threshold policies and conditions.
# All Phase II streams are paired across policies/conditions for a given lab.
step2_run_group <- function(spec, verbose = FALSE) {
  suppressPackageStartupMessages(library(PearsonDS))
  step2_rng_kind()
  n <- as.integer(spec$n); N <- as.integer(spec$N)
  B <- as.integer(spec$B); M <- as.integer(spec$M)
  stopifnot(N %in% c(1L, 2L), B > 0L, M >= 2L)
  dist <- spec$dist
  policies <- spec$policies
  conditions <- spec$conditions
  P <- nrow(policies); C <- nrow(conditions)
  level_rules <- c("1_2s", "1_3s", "2_2s", "R_4s", "4_1s", "10_xbar", "multi")
  run_rules <- c(level_rules, "R_4s_cross", "multi_cross")
  Rlev <- length(level_rules); Rrun <- length(run_rules)

  est_mu <- matrix(NA_real_, nrow = B, ncol = N)
  est_sd <- matrix(NA_real_, nrow = B, ncol = N)
  level_rate <- array(NA_real_, dim = c(B, N, P, C, Rlev),
                      dimnames = list(NULL, NULL, policies$policy,
                                      conditions$condition, level_rules))
  level_first <- array(NA_integer_, dim = c(B, N, P, C, Rlev),
                       dimnames = list(NULL, NULL, policies$policy,
                                       conditions$condition, level_rules))
  run_rate <- array(NA_real_, dim = c(B, P, C, Rrun),
                    dimnames = list(NULL, policies$policy,
                                    conditions$condition, run_rules))
  run_first <- array(NA_integer_, dim = c(B, P, C, Rrun),
                     dimnames = list(NULL, policies$policy,
                                     conditions$condition, run_rules))
  run_lag1 <- array(NA_real_, dim = c(B, P, C, Rrun),
                    dimnames = list(NULL, policies$policy,
                                    conditions$condition, run_rules))
  seed0 <- as.integer(spec$seed)
  for (b in seq_len(B)) {
    set.seed(seed0 + b)
    mu_hat <- numeric(N); sd_hat <- numeric(N)
    eps <- vector("list", N)
    for (l in seq_len(N)) {
      x <- dist$r(n)
      mu_hat[l] <- mean(x); sd_hat[l] <- sd(x)
      eps[[l]] <- dist$r(M)
    }
    est_mu[b, ] <- mu_hat
    est_sd[b, ] <- sd_hat
    for (pi in seq_len(P)) {
      th <- policies[pi, ]
      for (ci in seq_len(C)) {
        delta <- conditions$delta[ci]
        lambda <- conditions$lambda[ci]
        zs <- vector("list", N)
        lfl <- vector("list", N)
        for (l in seq_len(N)) {
          z <- (delta + lambda * eps[[l]] - mu_hat[l]) / sd_hat[l]
          zs[[l]] <- z
          fl <- all_rule_flags_step2(z, th$k1, th$k2, th$k3, th$k4)
          lfl[[l]] <- fl
          level_rate[b, l, pi, ci, ] <- colMeans(fl)
          level_first[b, l, pi, ci, ] <- first_trigger_step2(fl)
        }
        if (N == 1L) {
          run_flags <- cbind(lfl[[1L]],
                             R_4s_cross = FALSE,
                             multi_cross = lfl[[1L]][, "multi"])
        } else {
          base <- lfl[[1L]]
          for (l in 2:N) base <- base | lfl[[l]]
          cross <- abs(zs[[1L]] - zs[[2L]]) > th$k4
          run_flags <- cbind(base, R_4s_cross = cross,
                             multi_cross = base[, "multi"] | cross)
        }
        run_rate[b, pi, ci, ] <- colMeans(run_flags)
        run_first[b, pi, ci, ] <- first_trigger_step2(run_flags)
        run_lag1[b, pi, ci, ] <- lag1_prob_step2(run_flags)
      }
    }
    if (verbose && b %% 100L == 0L) {
      cat(sprintf("  [%s] lab %d/%d\n", spec$group_id, b, B))
    }
  }
  list(
    meta = list(
      group_id = spec$group_id, suite = spec$suite,
      n = n, N = N, dist = dist$label, skew = dist$skew,
      excess = dist$excess, B = B, M = M, batch = spec$batch,
      seed = seed0, policies = policies, conditions = conditions,
      level_rules = level_rules, run_rules = run_rules,
      R_version = R.version.string
    ),
    est_mu = est_mu,
    est_sd = est_sd,
    level_rate = level_rate,
    level_first = level_first,
    run_rate = run_rate,
    run_first = run_first,
    run_lag1 = run_lag1
  )
}

# Concatenate arrays along their first dimension.
step2_pool_array <- function(arrs) {
  if (length(arrs) == 1L) return(arrs[[1L]])
  abind::abind(arrs, along = 1L)
}

# Fallback generic pool (kept for environments without abind).
step2_pool_array_generic <- function(arrs) {
  if (length(arrs) == 1L) return(arrs[[1L]])
  dims <- dim(arrs[[1L]])
  Btot <- sum(vapply(arrs, function(x) dim(x)[1L], integer(1)))
  newdim <- c(Btot, dims[-1L])
  out <- array(NA, dim = newdim)
  dn <- dimnames(arrs[[1L]])
  if (!is.null(dn)) dn[[1L]] <- NULL
  if (!is.null(dn)) dimnames(out) <- dn
  pos <- 0L
  for (a in arrs) {
    b <- dim(a)[1L]
    idx <- c(list((pos + 1L):(pos + b)), rep(list(TRUE), length(dims) - 1L))
    out <- do.call(`[<-`, c(list(out), idx, list(value = a)))
    pos <- pos + b
  }
  out
}
