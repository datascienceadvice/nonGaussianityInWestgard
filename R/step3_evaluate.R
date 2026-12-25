# Stage 3.3: evaluate detection for the union-calibrated candidate policies.
# Candidates are all feasible primary L95 calibrations (alpha = 1% for N=1,
# 2% for N=2). A new independent evaluation seed is used for all conditions.
source("R/step3_core.R")

B <- 2000L; M <- 2000L
files <- list.files("results/step3/raw", pattern = "^union_calibration_n.*\\.rds$",
                    full.names = TRUE)
cal <- do.call(rbind, lapply(files, function(f) readRDS(f)$rows))
cal$primary_alpha <- ifelse(cal$N == 1, 0.01, 0.02)
cand <- cal[cal$feasible & cal$target_metric == "q95" &
              abs(cal$alpha - cal$primary_alpha) < 1e-12, ]
cand$target_alpha <- cand$alpha
cand$policy <- ifelse(cand$n >= 50 & cand$xbar_m == 10 &
                        cand$architecture %in% c("No10x", "Full_m10"),
                      "No10x/Full_m10", cand$architecture)
cand <- unique(cand[, c("n", "N", "policy", "xbar_m", "lambda",
                        "target_alpha")])
write.csv(cand, "results/step3/tables/union_candidates_primary_L95.csv",
          row.names = FALSE)

conds <- data.frame(
  condition = c("null", paste0("SE", 3:6), "RE1.5", "RE2.0"),
  type = c("null", rep("SE", 4), "RE", "RE"),
  sigma_level = c(NA, 3:6, NA, NA),
  delta = c(0, (3:6) - 1.65, 0, 0),
  scale = c(1, rep(1, 4), 1.5, 2.0),
  stringsAsFactors = FALSE
)

rows <- list(); idx <- 1L
for (n in sort(unique(cand$n))) for (N in sort(unique(cand$N))) {
  cs <- cand[cand$n == n & cand$N == N, ]
  if (!nrow(cs)) next
  eval_seed <- 20261224L + n * 1000L + N * 100L + 59L
  dat <- step3_generate(n, N, B, M, make_normal(), seed = eval_seed)
  ms <- sort(unique(cs$xbar_m))
  for (ci in seq_len(nrow(conds))) {
    cc <- conds[ci, ]
    zs <- step3_z(dat, delta = cc$delta, scale = cc$scale)
    fx <- lapply(ms, function(m) step3_xbar_flags(zs, m))
    names(fx) <- as.character(ms)
    for (j in seq_len(nrow(cs))) {
      r <- cs[j, ]
      union <- step3_union_flags(zs, r$lambda, r$xbar_m,
                                 xbar_fixed = fx[[as.character(r$xbar_m)]])
      rates <- rowMeans(union)
      first <- step3_first_times(union, M)
      arl <- arl_stats_step2(first, M)
      rows[[idx]] <- data.frame(
        n = n, N = N, policy = r$policy, xbar_m = r$xbar_m,
        lambda = r$lambda, target_alpha = r$target_alpha,
        condition = cc$condition, type = cc$type,
        sigma_level = cc$sigma_level, delta = cc$delta, scale = cc$scale,
        P_ed_mean = mean(rates),
        P_ed_q05 = unname(quantile(rates, 0.05)),
        P_ed_q95 = unname(quantile(rates, 0.95)),
        ARL1_mean_trunc = arl$arl_mean_trunc,
        ARL1_median_km = arl$arl_median_km,
        ARL1_rmst_M = arl$arl_rmst_M,
        ARL1_censor_share = arl$arl_censor_share,
        B = B, M = M, eval_seed = eval_seed,
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
  cat("evaluated", n, "N", N, "candidates", nrow(cs), "\n")
}
out <- do.call(rbind, rows)
write.csv(out, "results/step3/tables/p_ed_grid.csv", row.names = FALSE)
saveRDS(list(candidates = cand, conditions = conds, rows = out,
             B = B, M = M),
        "results/step3/raw/p_ed_evaluation.rds", compress = "gzip")
cat("rows:", nrow(out), "\n")
