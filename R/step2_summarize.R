# Build step 2 summary tables from raw RDS. No simulations are run here.
# Run from project root: Rscript R/step2_summarize.R

source("R/step2_core.R")

specs <- readRDS("results/step2/config/groups.rds")
raw_dir <- "results/step2/raw"
out_dir <- "results/step2/tables"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
key_of <- function(s) paste(s$suite, s$n, s$dist_label, s$N, sep = "|")
keys <- unique(vapply(specs, key_of, character(1)))
all_rows <- list(); idx <- 1L
missing_groups <- character()

for (key in keys) {
  gs <- Filter(function(s) key_of(s) == key, specs)
  files <- file.path(raw_dir, paste0(vapply(gs, function(s) s$group_id, character(1)), ".rds"))
  exists <- file.exists(files)
  if (!all(exists)) {
    missing_groups <- c(missing_groups, vapply(gs, function(s) s$group_id, character(1))[!exists])
    next
  }
  raws <- lapply(files, readRDS)
  p1 <- gs[[1]]
  Btot <- sum(vapply(raws, function(x) x$meta$B, integer(1)))
  rr <- step2_pool_array(lapply(raws, function(x) x$run_rate))
  rf <- step2_pool_array(lapply(raws, function(x) x$run_first))
  rl <- step2_pool_array(lapply(raws, function(x) x$run_lag1))
  policies <- gs[[1]]$policies
  conditions <- gs[[1]]$conditions
  P <- nrow(policies); C <- nrow(conditions); R <- length(raws[[1]]$meta$run_rules)
  for (pi in seq_len(P)) for (ci in seq_len(C)) for (ri in seq_len(R)) {
    v <- rr[, pi, ci, ri]
    f <- rf[, pi, ci, ri]
    ok <- is.finite(v) & is.finite(f)
    if (!any(ok)) next
    a <- arl_stats_step2(f[ok], gs[[1]]$M)
    lag <- rl[, pi, ci, ri]
    lag_ok <- is.finite(lag)
    mrate <- mean(v[ok]); se_rate <- sd(v[ok]) / sqrt(sum(ok))
    med_rate <- median(v[ok])
    row <- data.frame(
      suite = gs[[1]]$suite, n = gs[[1]]$n,
      distribution = gs[[1]]$dist_label, N = gs[[1]]$N,
      batch_count = length(raws),
      B = Btot, M = gs[[1]]$M,
      policy = policies$policy[pi],
      target_pfr = policies$target_pfr[pi],
      confidence = policies$confidence[pi],
      k_ti = policies$k_ti[pi],
      k1 = policies$k1[pi], k2 = policies$k2[pi],
      k3 = policies$k3[pi], k4 = policies$k4[pi],
      condition = conditions$condition[ci],
      delta = conditions$delta[ci], lambda = conditions$lambda[ci],
      sigma_level = if (conditions$condition[ci] == "null") NA_integer_ else
        as.integer(sub("^S([0-9]+)_.*$", "\\1", conditions$condition[ci])),
      delta_definition = if (grepl("_165$", conditions$condition[ci])) 1.65 else
        if (grepl("_196$", conditions$condition[ci])) 1.96 else NA_real_,
      rule = raws[[1]]$meta$run_rules[ri],
      n_ok = sum(ok),
      mean_rate = mrate,
      se_rate = se_rate,
      ci_low_rate = mrate - 1.96 * se_rate,
      ci_high_rate = mrate + 1.96 * se_rate,
      median_rate = med_rate,
      p95_rate = unname(quantile(v[ok], 0.95)),
      p99_rate = unname(quantile(v[ok], 0.99)),
      share_gt_0.01 = mean(v[ok] > 0.01),
      share_gt_0.015 = mean(v[ok] > 0.015),
      share_gt_0.02 = mean(v[ok] > 0.02),
      p_any_by_M = 1 - a$arl_censor_share,
      p_first_inv_mean = ifelse(a$arl_mean_trunc > 0, 1 / a$arl_mean_trunc,
                                NA_real_),
      p_first_inv_median = ifelse(is.finite(a$arl_median_km) &&
                                    a$arl_median_km > 0,
                                  1 / a$arl_median_km, NA_real_),
      arl_mean_trunc = a$arl_mean_trunc,
      arl_mean_trunc_se = sd(pmin(f[ok], gs[[1]]$M)) / sqrt(sum(ok)),
      arl_median_km = a$arl_median_km,
      arl_rmst_M = a$arl_rmst_M,
      arl_q25 = a$arl_q25,
      arl_q75 = a$arl_q75,
      arl_censor_share = a$arl_censor_share,
      lag1_mean = if (any(lag_ok)) mean(lag[lag_ok]) else NA_real_,
      inv_mean_rate = ifelse(mrate > 0, 1 / mrate, NA_real_),
      inv_median_rate = ifelse(med_rate > 0, 1 / med_rate, NA_real_),
      n_zero_rate = sum(v[ok] == 0),
      mean_inv_rate_positive = ifelse(any(v[ok] > 0),
                                      mean(1 / v[ok][v[ok] > 0]), NA_real_),
      stringsAsFactors = FALSE
    )
    all_rows[[idx]] <- row
    idx <- idx + 1L
  }
  cat("summarized", key, "B=", Btot, "\n")
}
summary <- do.call(rbind, all_rows)
write.csv(summary, file.path(out_dir, "step2_run_summary.csv"), row.names = FALSE)
if (length(missing_groups)) {
  writeLines(missing_groups, file.path("results/step2/logs", "missing_groups.txt"))
  cat("WARNING: missing groups:", length(missing_groups), "\n")
}
cat("rows:", nrow(summary), "\n")
