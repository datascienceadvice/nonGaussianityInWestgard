# Combine stage 3 calibration and detection results into article-facing tables.
source("R/step3_core.R")

files <- list.files("results/step3/raw", pattern = "^union_calibration_n.*\\.rds$",
                    full.names = TRUE)
cal <- do.call(rbind, lapply(files, function(f) readRDS(f)$rows))
cal$primary_alpha <- ifelse(cal$N == 1, 0.01, 0.02)
write.csv(cal, "results/step3/tables/union_calibration.csv", row.names = FALSE)

primary <- cal[cal$target_metric %in% c("q95", "mean") &
                 abs(cal$alpha - cal$primary_alpha) < 1e-12, ]
write.csv(primary, "results/step3/tables/union_calibration_primary.csv",
          row.names = FALSE)

# Primary L95 calibration: choose the smallest lambda per (n, N).  For n>=50,
# No10x and Full_m10 are the same rule set, so collapse the duplicated label.
q <- cal[cal$feasible & cal$target_metric == "q95" &
           abs(cal$alpha - cal$primary_alpha) < 1e-12, ]
q$target_alpha <- q$alpha
q$policy <- ifelse(q$n >= 50 & q$xbar_m == 10 &
                     q$architecture %in% c("No10x", "Full_m10"),
                   "No10x/Full_m10", q$architecture)
q <- unique(q[, c("n", "N", "policy", "xbar_m", "lambda", "target_alpha",
                  "cal_q95", "cal_mean", "val_q95", "val_mean")])
win_min <- do.call(rbind, lapply(split(q, list(q$n, q$N)),
                                 function(d) d[which.min(d$lambda), ]))
write.csv(win_min, "results/step3/tables/union_min_lambda_policy.csv",
          row.names = FALSE)

# Working protocol used for the final tables: replace 10_xbar with 12_xbar
# at n<50, keep 10_xbar at n>=50, and use the primary L95 lambda.
rec <- do.call(rbind, lapply(split(q, list(q$n, q$N)), function(d) {
  n <- d$n[1L]
  want <- if (n < 50L) "Full_m12" else "No10x/Full_m10"
  d[d$policy == want, , drop = FALSE]
}))
if (nrow(rec) != 8L) stop("recommended policy selection is not one row per cell")
write.csv(rec, "results/step3/tables/union_winning_policy.csv", row.names = FALSE)
win <- rec

p <- read.csv("results/step3/tables/p_ed_grid.csv")
se <- p[p$type %in% c("SE", "null"), ]
u <- merge(win, se, by = c("n", "N", "policy", "xbar_m", "lambda",
                           "target_alpha"))
u$reliable_ped_mean <- u$P_ed_mean >= 0.90
u$reliable_ped_q05 <- u$P_ed_q05 >= 0.90
write.csv(u, "results/step3/tables/union_decision_matrix.csv", row.names = FALSE)

allp <- merge(win, p, by = c("n", "N", "policy", "xbar_m", "lambda",
                             "target_alpha"))
allp$reliable_ped_mean <- allp$P_ed_mean >= 0.90
allp$reliable_ped_q05 <- allp$P_ed_q05 >= 0.90
write.csv(allp, "results/step3/tables/union_decision_matrix_all.csv",
          row.names = FALSE)
re <- allp[allp$type == "RE", ]
write.csv(re, "results/step3/tables/union_re_detection.csv", row.names = FALSE)

# A compact Sigma-only table for the recommended policy per (n, N).
se6 <- u[u$type == "SE" & u$sigma_level %in% 3:6,
         c("n", "N", "policy", "xbar_m", "lambda", "target_alpha",
           "sigma_level", "P_ed_mean", "P_ed_q05", "P_ed_q95",
           "ARL1_mean_trunc", "ARL1_median_km", "reliable_ped_mean",
           "reliable_ped_q05")]
se6 <- se6[order(se6$N, se6$n, se6$sigma_level), ]
write.csv(se6, "results/step3/tables/union_reliability_matrix.csv",
          row.names = FALSE)
cat("recommended policies:", nrow(win), "min-lambda policies:", nrow(win_min),
    "decision rows:", nrow(u), "\n")
