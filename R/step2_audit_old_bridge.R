# Audit the step 1 stream study: separate P_fr_point, first-trigger metrics,
# ARL summaries and heterogeneity diagnostics. Uses the archived raw arrays.

source("R/step2_core.R")

arr <- readRDS("results/bridge_arrays.rds")
M <- 2000L
dists <- c("normal", "pearson_s1.0_k3.0", "mixture_0.05_n3")
rows <- list(); idx <- 1L

for (di in seq_along(arr$arrays)) {
  z <- arr$arrays[[di]]
  dist <- dists[arr$grid$dist_index[di]]
  n <- arr$grid$n[di]
  for (mi in dimnames(z$rate)[[2L]]) {
    for (ci in dimnames(z$rate)[[3L]]) {
      for (ri in dimnames(z$rate)[[4L]]) {
        r <- z$rate[, mi, ci, ri]
        f <- z$first[, mi, ci, ri]
        ok <- is.finite(r) & is.finite(f)
        if (!any(ok)) next
        a <- arl_stats_step2(f[ok], M)
        p <- r[ok]
        rows[[idx]] <- data.frame(
          n = n, distribution = dist, method = mi, condition = ci, rule = ri,
          B = length(p), n_ok = sum(ok),
          mean_rate = mean(p), median_rate = median(p),
          p95_rate = unname(quantile(p, 0.95)),
          p99_rate = unname(quantile(p, 0.99)),
          share_gt_0.01 = mean(p > 0.01),
          share_gt_0.015 = mean(p > 0.015),
          share_gt_0.02 = mean(p > 0.02),
          p_any_by_M = 1 - a$arl_censor_share,
          arl_mean_trunc = a$arl_mean_trunc,
          arl_median_km = a$arl_median_km,
          arl_rmst_M = a$arl_rmst_M,
          arl_q25 = a$arl_q25, arl_q75 = a$arl_q75,
          arl_censor_share = a$arl_censor_share,
          first_trigger_rate_inv_mean = ifelse(a$arl_mean_trunc > 0,
                                               1 / a$arl_mean_trunc, NA_real_),
          first_trigger_rate_inv_median = ifelse(is.finite(a$arl_median_km) &&
                                                   a$arl_median_km > 0,
                                                 1 / a$arl_median_km, NA_real_),
          inv_mean_rate = 1 / mean(p),
          n_zero_rate = sum(p == 0),
          mean_inv_rate_positive = ifelse(any(p > 0), mean(1 / p[p > 0]),
                                           NA_real_),
          stringsAsFactors = FALSE
        )
        idx <- idx + 1L
      }
    }
  }
}
tbl <- do.call(rbind, rows)
dir.create("results/step2/tables", showWarnings = FALSE, recursive = TRUE)
write.csv(tbl, "results/step2/tables/old_bridge_arl_audit.csv", row.names = FALSE)
key <- tbl[tbl$n == 20 & tbl$distribution == "normal" &
             tbl$method == "Classic" & tbl$rule %in% c("1_3s", "10_xbar", "multi") &
             tbl$condition %in% c("null", "SE1"), ]
write.csv(key, "results/step2/tables/audit_multirule_arl.csv", row.names = FALSE)
print(key[, c("rule", "condition", "mean_rate", "median_rate", "arl_mean_trunc",
              "arl_median_km", "arl_censor_share", "p_any_by_M", "inv_mean_rate",
              "mean_inv_rate_positive", "n_zero_rate")])
