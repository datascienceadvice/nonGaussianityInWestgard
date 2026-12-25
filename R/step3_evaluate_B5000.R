# Evaluate P_ed/ARL1 for the strict B=5000 recommended protocol.
source("R/step3_core.R")
B <- 5000L; M <- 2000L
w <- read.csv("results/step3/tables/union_recommended_B5000.csv")
conds <- data.frame(
  condition = c("null", paste0("SE", 3:6), "RE1.5", "RE2.0"),
  type = c("null", rep("SE", 4), "RE", "RE"),
  sigma_level = c(NA, 3:6, NA, NA),
  delta = c(0, (3:6) - 1.65, 0, 0),
  scale = c(1, rep(1, 4), 1.5, 2.0),
  stringsAsFactors = FALSE
)
rows <- list(); idx <- 1L
for (i in seq_len(nrow(w))) {
  p <- w[i, ]
  eval_seed <- 20261224L + p$n * 1000L + p$N * 100L + 353L
  dat <- step3_generate(p$n, p$N, B, M, make_normal(), seed = eval_seed)
  for (j in seq_len(nrow(conds))) {
    cc <- conds[j, ]
    zs <- step3_z(dat, delta = cc$delta, scale = cc$scale)
    fx <- step3_xbar_flags(zs, p$xbar_m)
    u <- step3_union_flags(zs, p$lambda, p$xbar_m, xbar_fixed = fx)
    rates <- rowMeans(u); first <- step3_first_times(u, M)
    arl <- arl_stats_step2(first, M)
    rows[[idx]] <- data.frame(
      n = p$n, N = p$N, policy = p$policy, xbar_m = p$xbar_m,
      lambda = p$lambda, target_q95 = p$target_q95,
      condition = cc$condition, type = cc$type,
      sigma_level = cc$sigma_level, delta = cc$delta, scale = cc$scale,
      P_ed_mean = mean(rates), P_ed_q05 = unname(quantile(rates, 0.05)),
      P_ed_q95 = unname(quantile(rates, 0.95)),
      ARL1_mean_trunc = arl$arl_mean_trunc,
      ARL1_median_km = arl$arl_median_km,
      ARL1_censor_share = arl$arl_censor_share,
      B = B, M = M, eval_seed = eval_seed, stringsAsFactors = FALSE
    )
    idx <- idx + 1L
  }
  cat("evaluated", p$n, "N", p$N, p$policy, "\n")
}
out <- do.call(rbind, rows)
write.csv(out, "results/step3/tables/p_ed_grid_B5000.csv", row.names = FALSE)
cat("rows:", nrow(out), "\n")
