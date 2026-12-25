# Compact summary of the main numbers used in the report.
ng <- read.csv("results/null_grid.csv")
b <- read.csv("results/bridge_summary.csv")
ss <- read.csv("results/six_sigma_tradeoff.csv")
tt <- read.csv("results/table1.csv")
get <- function(n, dist, method, rule) {
  ng[ng$n == n & ng$distribution == dist & ng$method == method & ng$rule == rule, ]
}
getb <- function(n, dist, method, rule, condition) {
  b[b$n == n & b$distribution == dist & b$method == method &
      b$rule == rule & b$condition == condition, ]
}
lines <- c()
add <- function(...) lines <<- c(lines, sprintf(...))

add("Normal, n=20, Classic, 1_3s: mean=%.5f p95=%.5f share>1%%=%.3f share>1.5%%=%.3f",
    get(20, "normal", "Classic", "1_3s")$mean,
    get(20, "normal", "Classic", "1_3s")$p95,
    get(20, "normal", "Classic", "1_3s")$share_gt_0.01,
    get(20, "normal", "Classic", "1_3s")$share_gt_0.015)
add("Normal, n=20, Classic, 1_3s mean / nominal = %.3f",
    get(20, "normal", "Classic", "1_3s")$mean / 0.0027)
add("Normal, n=20, Classic, 1_2s: mean=%.5f p95=%.5f",
    get(20, "normal", "Classic", "1_2s")$mean,
    get(20, "normal", "Classic", "1_2s")$p95)
add("Normal, n=20, Tolerance target 0.01, 1_3s: p95=%.5f share>1%%=%.3f",
    get(20, "normal", "Tol_TI_target_0.01", "1_3s")$p95,
    get(20, "normal", "Tol_TI_target_0.01", "1_3s")$share_gt_0.01)
add("Normal, n=20, Tolerance target 0.0027, 1_3s: p95=%.5f share>1%%=%.3f",
    get(20, "normal", "Tol_TI_target_0.0027", "1_3s")$p95,
    get(20, "normal", "Tol_TI_target_0.0027", "1_3s")$share_gt_0.01)
add("Pearson skew1.5 excess3, n=20, Classic, 1_3s: mean=%.5f p95=%.5f share>1%%=%.3f",
    get(20, "pearson_s1.5_k3.0", "Classic", "1_3s")$mean,
    get(20, "pearson_s1.5_k3.0", "Classic", "1_3s")$p95,
    get(20, "pearson_s1.5_k3.0", "Classic", "1_3s")$share_gt_0.01)
add("Pearson skew1.5 excess3, n=20, GOST, 1_3s: mean=%.5f p95=%.5f",
    get(20, "pearson_s1.5_k3.0", "GOST_Trim", "1_3s")$mean,
    get(20, "pearson_s1.5_k3.0", "GOST_Trim", "1_3s")$p95)
add("Pearson skew1.5 excess3, n=20, Robust Qn, 1_3s: mean=%.5f p95=%.5f",
    get(20, "pearson_s1.5_k3.0", "Robust_Qn", "1_3s")$mean,
    get(20, "pearson_s1.5_k3.0", "Robust_Qn", "1_3s")$p95)
add("Bridge normal n=20 Classic multi null: P_fr=%.4f ARL0=%.1f censor=%.3f",
    getb(20, "normal", "Classic", "multi", "null")$mean_rate,
    getb(20, "normal", "Classic", "multi", "null")$arl_trunc_M,
    getb(20, "normal", "Classic", "multi", "null")$arl_censor_share)
add("Bridge normal n=20 Classic multi SE1: P_ed=%.4f ARL1=%.1f",
    getb(20, "normal", "Classic", "multi", "SE1")$mean_rate,
    getb(20, "normal", "Classic", "multi", "SE1")$arl_trunc_M)
add("Bridge Pearson(1,3) n=20 Classic multi null: P_fr=%.4f ARL0=%.1f",
    getb(20, "pearson_s1.0_k3.0", "Classic", "multi", "null")$mean_rate,
    getb(20, "pearson_s1.0_k3.0", "Classic", "multi", "null")$arl_trunc_M)
add("Bridge Pearson(1,3) n=20 Classic multi SE1: P_ed=%.4f ARL1=%.1f",
    getb(20, "pearson_s1.0_k3.0", "Classic", "multi", "SE1")$mean_rate,
    getb(20, "pearson_s1.0_k3.0", "Classic", "multi", "SE1")$arl_trunc_M)
for (nn in c(20, 100)) {
  d <- ss[ss$n == nn & ss$threshold == "Classic" & ss$sigma_level == 6, ]
  add("Six Sigma normal n=%d, 6-sigma, Classic 1_3s: P_ed=%.3f P_fr=%.5f",
      nn, d$p_ed, d$mean_pfr)
}
writeLines(lines, "results/key_metrics.txt")
cat(paste(lines, collapse = "\n"), "\n")
