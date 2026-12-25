# Phase II stream study: multirule union, P_ed and truncated ARL.

source("R/distributions.R")
source("R/estimators.R")
source("R/westgard.R")
library(robustbase)

bridge_conditions <- function() {
  data.frame(
    condition = c("null", "SE1", "SE2", "SE3", "RE1.5"),
    delta = c(0, 1, 2, 3, 0),
    lambda = c(1, 1, 1, 1, 1.5),
    stringsAsFactors = FALSE
  )
}

bridge_methods <- function() c("Classic", "GOST_Trim", "Robust_Qn")
bridge_rules <- function() c("1_2s", "1_3s", "2_2s", "R_4s", "4_1s", "10_xbar", "multi")

run_bridge_one <- function(B = 1000L, M = 2000L, n, dist, dist_index,
                           conditions = bridge_conditions(),
                           methods = bridge_methods(),
                           rules = bridge_rules(),
                           base_seed = 20261224L, keep_arrays = TRUE) {
  set.seed(base_seed + as.integer(n) * 100L + as.integer(dist_index))
  # One stream of the standardised Phase II distribution is reused across
  # conditions and methods, so that comparisons are paired. Seeds per lab
  # make the run reproducible.
  seed0 <- base_seed * 10L + as.integer(n) * 1000L + as.integer(dist_index) * 10L
  nm <- length(methods); nc <- nrow(conditions); nr <- length(rules)
  rate <- array(NA_real_, dim = c(B, nm, nc, nr),
                dimnames = list(NULL, methods, conditions$condition, rules))
  first <- array(NA_integer_, dim = c(B, nm, nc, nr),
                 dimnames = list(NULL, methods, conditions$condition, rules))
  gost_ok <- logical(B)
  t0 <- proc.time()[["elapsed"]]

  for (b in seq_len(B)) {
    set.seed(seed0 + b)
    x <- dist$r(n)
    est <- list(
      Classic = estimate_classic(x)[c("mu", "scale")],
      GOST_Trim = estimate_gost_one(x, dist$r)[c("mu", "scale")],
      Robust_Qn = list(mu = median(x), scale = robustbase::Qn(x))
    )
    gost_ok[b] <- is.finite(est$GOST_Trim$mu) &&
      is.finite(est$GOST_Trim$scale) && est$GOST_Trim$scale > 0

    eps <- dist$r(M)
    for (ci in seq_len(nc)) {
      y <- conditions$delta[ci] + conditions$lambda[ci] * eps
      for (mi in seq_len(nm)) {
        e <- est[[mi]]
        if (!is.finite(e$mu) || !is.finite(e$scale) || e$scale <= 0) next
        z <- (y - e$mu) / e$scale
        fl <- all_rule_flags(z)
        rate[b, mi, ci, ] <- colMeans(fl)
        # Append a guaranteed TRUE at M+1; max.col then returns the first
        # trigger or M+1 when the rule never triggered.
        first[b, mi, ci, ] <- max.col(t(rbind(fl, TRUE)), ties.method = "first")
      }
    }
  }

  rows <- list(); idx <- 1L
  for (mi in seq_len(nm)) for (ci in seq_len(nc)) for (ri in seq_len(nr)) {
    r <- rate[, mi, ci, ri]
    f <- first[, mi, ci, ri]
    ok <- is.finite(r)
    if (!any(ok)) next
    tt <- pmin(f[ok], M)
    rows[[idx]] <- data.frame(
      n = n, distribution = dist$label, kind = dist$kind,
      skew = dist$skew, excess = dist$excess,
      method = methods[mi], condition = conditions$condition[ci],
      delta = conditions$delta[ci], lambda = conditions$lambda[ci],
      rule = rules[ri], n_ok = sum(ok),
      mean_rate = mean(r[ok]),
      median_rate = median(r[ok]),
      p95_rate = unname(quantile(r[ok], 0.95)),
      arl_trunc_M = mean(tt),
      arl_censor_share = mean(f[ok] > M),
      gost_fail_share = mean(!gost_ok),
      elapsed_sec = proc.time()[["elapsed"]] - t0,
      stringsAsFactors = FALSE
    )
    idx <- idx + 1L
  }
  out <- list(summary = do.call(rbind, rows))
  if (keep_arrays) {
    out$rate <- rate
    out$first <- first
    out$gost_ok <- gost_ok
  }
  out
}

run_bridge <- function(B = 1000L, M = 2000L, n_values = c(20L, 50L),
                       dists = NULL, base_seed = 20261224L, workers = 1L,
                       keep_arrays = TRUE) {
  if (is.null(dists)) {
    dists <- list(make_normal(), make_pearson(1, 3), make_mixture())
  }
  grid <- do.call(rbind, lapply(seq_along(dists), function(i) {
    data.frame(dist_index = i, n = n_values)
  }))
  one <- function(i) {
    run_bridge_one(B = B, M = M, n = grid$n[i], dist = dists[[grid$dist_index[i]]],
                   dist_index = grid$dist_index[i], base_seed = base_seed,
                   keep_arrays = keep_arrays)
  }
  if (workers > 1L) {
    old_plan <- future::plan()
    on.exit(future::plan(old_plan), add = TRUE)
    future::plan(future::multisession, workers = workers)
    res <- future.apply::future_lapply(seq_len(nrow(grid)), one,
                                       future.seed = TRUE)
  } else {
    res <- lapply(seq_len(nrow(grid)), one)
  }
  list(grid = grid, results = res)
}
