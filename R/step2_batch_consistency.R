# Independent-batch consistency check for the main (two-batch) grid.
# For each design cell, compare batch 1 and batch 2 means of P_fr/P_ed and ARL.

source("R/step2_core.R")
specs <- readRDS("results/step2/config/groups.rds")
main_specs <- Filter(function(s) s$suite == "main", specs)
rows <- list(); idx <- 1L
for (n in c(20, 30, 50, 100)) for (d in c("normal", "pearson_s1.0_k3.0")) for (N in 1:2) {
  b1 <- Filter(function(s) s$n == n && s$dist_label == d && s$N == N && s$batch == 1, specs)[[1]]
  b2 <- Filter(function(s) s$n == n && s$dist_label == d && s$N == N && s$batch == 2, specs)[[1]]
  r1 <- readRDS(file.path("results/step2/raw", paste0(b1$group_id, ".rds")))
  r2 <- readRDS(file.path("results/step2/raw", paste0(b2$group_id, ".rds")))
  for (pol in b1$policies$policy) for (cond in b1$conditions$condition) {
    for (rule in c("multi", "1_3s")) {
      v1 <- r1$run_rate[, pol, cond, rule]
      v2 <- r2$run_rate[, pol, cond, rule]
      m1 <- mean(v1); m2 <- mean(v2)
      se <- sqrt(var(v1) / length(v1) + var(v2) / length(v2))
      f1 <- r1$run_first[, pol, cond, rule]
      f2 <- r2$run_first[, pol, cond, rule]
      a1 <- mean(pmin(f1, r1$meta$M))
      a2 <- mean(pmin(f2, r2$meta$M))
      sa <- sqrt(var(pmin(f1, r1$meta$M)) / length(f1) +
                   var(pmin(f2, r2$meta$M)) / length(f2))
      rows[[idx]] <- data.frame(
        n = n, distribution = d, N = N, policy = pol, condition = cond,
        rule = rule, mean_b1 = m1, mean_b2 = m2,
        difference = m1 - m2, se_difference = se,
        z_rate = ifelse(se > 0, (m1 - m2) / se, NA_real_),
        arl_b1 = a1, arl_b2 = a2, arl_difference = a1 - a2,
        arl_se_difference = sa,
        z_arl = ifelse(sa > 0, (a1 - a2) / sa, NA_real_),
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
}
out <- do.call(rbind, rows)
write.csv(out, "results/step2/tables/batch_consistency.csv", row.names = FALSE)
cat("batch rows:", nrow(out), "max abs z_rate:", max(abs(out$z_rate), na.rm = TRUE),
    "max abs z_arl:", max(abs(out$z_arl), na.rm = TRUE), "\n")
print(out[out$n == 20 & out$distribution == "normal" & out$N == 1 &
            out$policy == "Classic" & out$condition == "null", ])
