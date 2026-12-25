# ARL diagnostics with bootstrap intervals for key multirule cases.
# Run after the step 2 raw files are complete.

source("R/step2_core.R")
M <- 2000L
Rboot <- 999L
specs <- readRDS("results/step2/config/groups.rds")
raw_dir <- "results/step2/raw"
rows <- list(); idx <- 1L

boot_median <- function(f, M, seed, R = Rboot) {
  set.seed(seed)
  n <- length(f)
  out <- numeric(R)
  for (r in seq_len(R)) {
    out[r] <- arl_stats_step2(f[sample.int(n, n, replace = TRUE)], M)$arl_median_km
  }
  out
}

make_row <- function(source, n, distribution, N, policy, rule, v, f,
                     lag = NULL, seed = 1L) {
  ok <- is.finite(v) & is.finite(f)
  v <- v[ok]; f <- f[ok]
  a <- arl_stats_step2(f, M)
  bm <- boot_median(f, M, seed)
  bm <- bm[is.finite(bm)]
  data.frame(
    source = source, n = n, distribution = distribution, N = N,
    policy = policy, rule = rule, B = length(v),
    mean_rate = mean(v), median_rate = median(v),
    p95_rate = unname(quantile(v, 0.95)),
    share_gt_0.01 = mean(v > 0.01),
    p_any_by_M = 1 - a$arl_censor_share,
    p_first_inv_mean = ifelse(a$arl_mean_trunc > 0, 1 / a$arl_mean_trunc,
                              NA_real_),
    p_first_inv_median = ifelse(is.finite(a$arl_median_km) &&
                                  a$arl_median_km > 0,
                                1 / a$arl_median_km, NA_real_),
    arl_mean_trunc = a$arl_mean_trunc,
    arl_mean_trunc_se = sd(pmin(f, M)) / sqrt(length(f)),
    arl_median_km = a$arl_median_km,
    arl_median_boot_low = if (length(bm)) unname(quantile(bm, 0.025)) else NA_real_,
    arl_median_boot_high = if (length(bm)) unname(quantile(bm, 0.975)) else NA_real_,
    arl_censor_share = a$arl_censor_share,
    lag1_mean = if (is.null(lag)) NA_real_ else mean(lag[is.finite(lag)]),
    inv_mean_rate = ifelse(mean(v) > 0, 1 / mean(v), NA_real_),
    inv_median_rate = ifelse(median(v) > 0, 1 / median(v), NA_real_),
    n_zero_rate = sum(v == 0),
    mean_inv_rate_positive = if (any(v > 0)) mean(1 / v[v > 0]) else NA_real_,
    stringsAsFactors = FALSE
  )
}

# Step 1 bridge: normal n=20, Classic, null; the puzzle rows.
old <- readRDS("results/bridge_arrays.rds")
z <- old$arrays[[which(old$grid$dist_index == 1L & old$grid$n == 20L)[1L]]]
for (rule in c("1_3s", "10_xbar", "multi")) {
  rows[[idx]] <- make_row(
    "step1_bridge", 20L, "normal", 1L, "Classic", rule,
    z$rate[, "Classic", "null", rule],
    z$first[, "Classic", "null", rule],
    lag = NULL, seed = 20261224L + idx
  )
  idx <- idx + 1L
}

# Step 2 main: normal n=20/100, N=1/2, Classic and tolerance policies.
for (n in c(20L, 100L)) for (N in c(1L, 2L)) {
  for (pol in c("Classic", "Tol_only3", "Tol_scale_all")) {
    gs <- Filter(function(s) s$suite == "main" && s$n == n &&
                   s$dist_label == "normal" && s$N == N, specs)
    gs <- gs[order(vapply(gs, function(s) s$batch, integer(1)))]
    raws <- lapply(file.path(raw_dir, paste0(vapply(gs, function(s) s$group_id, character(1)), ".rds")), readRDS)
    rr <- step2_pool_array(lapply(raws, function(x) x$run_rate))
    rf <- step2_pool_array(lapply(raws, function(x) x$run_first))
    rl <- step2_pool_array(lapply(raws, function(x) x$run_lag1))
    for (rule in c("multi", if (N == 2L) "multi_cross" else character(0))) {
      rows[[idx]] <- make_row(
        "step2_main", n, "normal", N, pol, rule,
        rr[, pol, "null", rule], rf[, pol, "null", rule],
        lag = rl[, pol, "null", rule], seed = 20261224L + idx
      )
      idx <- idx + 1L
    }
  }
}

out <- do.call(rbind, rows)
write.csv(out, "results/step2/tables/arl_diagnostics.csv", row.names = FALSE)
print(out[, c("source", "n", "N", "policy", "rule", "mean_rate", "median_rate",
              "arl_mean_trunc", "arl_median_km", "arl_median_boot_low",
              "arl_median_boot_high", "arl_censor_share", "lag1_mean",
              "inv_mean_rate", "inv_median_rate", "n_zero_rate")])
