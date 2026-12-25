# Monte Carlo null grid: unconditional distribution of the conditional P_fr.

source("R/distributions.R")
source("R/estimators.R")
source("R/westgard.R")
source("R/probabilities.R")
source("R/tables.R")
library(robustbase)

make_dist_grid <- function(include_normal = TRUE, include_mixture = TRUE) {
  out <- list()
  if (include_normal) out[[length(out) + 1L]] <- make_normal()
  grid <- expand.grid(skew = c(0, 0.5, 1.0, 1.5),
                      excess = c(0, 1.5, 3.0, 6.0))
  # Pearson moment feasibility condition used in the research design.
  grid <- grid[!(grid$skew == 0 & grid$excess == 0) &
                 (grid$excess + 3 >= grid$skew^2 + 1.5), , drop = FALSE]
  for (i in seq_len(nrow(grid))) {
    d <- make_pearson(grid$skew[i], grid$excess[i])
    if (isTRUE(d$feasible)) out[[length(out) + 1L]] <- d
  }
  if (include_mixture) out[[length(out) + 1L]] <- make_mixture()
  out
}

run_null_one <- function(B, n, dist, dist_index, base_seed = 20261224L,
                         include_tol = TRUE, include_r4s = TRUE,
                         r4_nodes = 64L, tol_factors = NULL) {
  seed <- base_seed + as.integer(n) * 100L + as.integer(dist_index)
  set.seed(seed)
  x <- matrix(dist$r(B * n), nrow = B, ncol = n)
  t0 <- proc.time()[["elapsed"]]

  mu_c <- rowMeans(x)
  sd_c <- sqrt(rowSums((x - mu_c)^2) / (n - 1))
  gost <- estimate_gost_matrix(x, dist$r, max_iter = 200L)
  mu_r <- robustbase::rowMedians(x)
  sd_r <- apply(x, 1L, robustbase::Qn)

  ok <- gost$converged & is.finite(gost$mu) & is.finite(gost$scale) & gost$scale > 0
  gost_fail_share <- mean(!ok)

  quad <- if (include_r4s) integration_rule(dist, r4_nodes, type = "gl") else NULL
  qnodes <- quad$q; qweights <- quad$w
  r4_lookup <- if (include_r4s) {
    all_scales <- c(sd_c, sd_r, ifelse(ok, gost$scale, NA_real_))
    make_r4s_lookup(dist, quad, all_scales, n_grid = 300L)
  } else NULL
  meta <- function(method) {
    data.frame(n = n, distribution = dist$label, kind = dist$kind,
               skew = dist$skew, excess = dist$excess,
               method = method, stringsAsFactors = FALSE)
  }

  rows <- list()
  add <- function(method, mu, scale, k3 = 3, rules = NULL) {
    rv <- if (include_r4s && is.null(rules)) eval_r4s_lookup(r4_lookup, scale) else NULL
    pr <- cond_rule_probs(mu, scale, dist, k3 = k3, qnodes = qnodes,
                          qweights = qweights, r4_values = rv,
                          include_r4s = include_r4s && is.null(rules))
    if (!is.null(rules)) pr <- pr[, rules, drop = FALSE]
    out <- summarise_pfr(pr, meta(method))
    out$elapsed_sec <- proc.time()[["elapsed"]] - t0
    rows[[length(rows) + 1L]] <<- out
  }

  add("Classic", mu_c, sd_c)
  add("GOST_Trim", ifelse(ok, gost$mu, NA_real_), ifelse(ok, gost$scale, NA_real_))
  add("Robust_Qn", mu_r, sd_r)

  if (include_tol) {
    for (target in c(0.01, 0.0027)) {
      k_ti <- if (!is.null(tol_factors)) {
        sel <- tol_factors$n == n & abs(tol_factors$target_pfr - target) < 1e-12 &
          abs(tol_factors$confidence - 0.95) < 1e-12
        stopifnot(sum(sel) == 1L)
        tol_factors$k_tolerance[sel]
      } else {
        k_tolerance_normal(n, P = 1 - target, alpha = 0.05)
      }
      add(sprintf("Tol_TI_target_%g", target), mu_c, sd_c, k3 = k_ti,
          rules = "1_3s")
    }
  }
  res <- do.call(rbind, rows)
  res$gost_fail_share <- gost_fail_share
  res
}

run_null_grid <- function(B = 10000L, n_values = c(20, 25, 30, 40, 50, 100),
                          base_seed = 20261224L, workers = 1L,
                          include_r4s = TRUE, include_tol = TRUE,
                          tol_factors = NULL) {
  dists <- make_dist_grid()
  grid <- do.call(rbind, lapply(seq_along(dists), function(i) {
    d <- dists[[i]]
    data.frame(dist_index = i, n = n_values, stringsAsFactors = FALSE)
  }))
  # n varies fastest only for bookkeeping; ordering is irrelevant for seeds.
  one <- function(i) {
    d <- dists[[grid$dist_index[i]]]
    run_null_one(B = B, n = grid$n[i], dist = d, dist_index = grid$dist_index[i],
                 base_seed = base_seed, include_tol = include_tol,
                 include_r4s = include_r4s, tol_factors = tol_factors)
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
  do.call(rbind, res)
}
