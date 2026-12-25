# Recalibrate the 8 recommended stage 3 points with B=5000, using a margin
# (target q95 0.90% for N=1, 1.80% for N=2), then validate on an independent
# B=5000 sample and report an exact distribution-free 95% CI for q95.
source("R/step3_core.R")

B <- 5000L; M <- 2000L; ITER <- 14L
points <- data.frame(
  n = c(20L, 30L, 50L, 100L, 20L, 30L, 50L, 100L),
  N = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L),
  policy = c("Full_m14", "Full_m12", "No10x/Full_m10", "No10x/Full_m10",
             "Full_m12", "Full_m12", "No10x/Full_m10", "No10x/Full_m10"),
  xbar_m = c(14L, 12L, 10L, 10L, 12L, 12L, 10L, 10L),
  target_q95 = c(0.009, 0.009, 0.009, 0.009, 0.018, 0.018, 0.018, 0.018),
  stringsAsFactors = FALSE
)

# Exact distribution-free 95% CI for a population p-quantile using order
# statistics.  X_(r) <= q_p <= X_(s) with binomial tail probabilities <= 0.025.
quantile_ci_order <- function(x, p = 0.95, conf = 0.95) {
  x <- sort(x); n <- length(x)
  alpha <- (1 - conf) / 2
  r <- qbinom(alpha, n, p) + 1L
  s <- qbinom(1 - alpha, n, p) + 1L
  r <- max(1L, min(n, r)); s <- max(1L, min(n, s))
  c(low = x[r], high = x[s], r = r, s = s)
}

rows <- list(); idx <- 1L
for (i in seq_len(nrow(points))) {
  p <- points[i, ]
  cal_seed <- 20261224L + p$n * 1000L + p$N * 100L + 311L
  val_seed <- 20261224L + p$n * 1000L + p$N * 100L + 331L
  dcal <- step3_generate(p$n, p$N, B, M, make_normal(), seed = cal_seed)
  zs <- step3_z(dcal)
  fx <- step3_xbar_flags(zs, p$xbar_m)
  r <- step3_find_lambda(zs, p$xbar_m, metric = "q95",
                         alpha = p$target_q95, xbar_fixed = fx,
                         iterations = ITER)
  if (r$feasible) {
    dval <- step3_generate(p$n, p$N, B, M, make_normal(), seed = val_seed)
    zv <- step3_z(dval)
    fxv <- step3_xbar_flags(zv, p$xbar_m)
    vm <- step3_metrics(zv, r$lambda, p$xbar_m, xbar_fixed = fxv)
    ci <- quantile_ci_order(vm$rates, p = 0.95, conf = 0.95)
    vq <- vm$q95; vmean <- vm$mean
    lo <- unname(ci["low"]); hi <- unname(ci["high"])
  } else {
    vq <- NA_real_; vmean <- NA_real_; lo <- NA_real_; hi <- NA_real_
  }
  rows[[idx]] <- data.frame(
    n = p$n, N = p$N, policy = p$policy, xbar_m = p$xbar_m,
    target_q95 = p$target_q95, lambda = r$lambda, feasible = r$feasible,
    cal_q95 = r$cal$q95, cal_mean = r$cal$mean,
    val_q95 = vq, val_q95_ci_low = lo, val_q95_ci_high = hi,
    val_mean = vmean,
    budget_q95 = if (p$N == 1L) 0.01 else 0.02,
    ci_ok = if (r$feasible) hi <= if (p$N == 1L) 0.01 else 0.02 else NA,
    ci_method = "exact_order_statistic_binomial",
    B = B, M = M, seed_cal = cal_seed, seed_val = val_seed,
    stringsAsFactors = FALSE
  )
  idx <- idx + 1L
  cat("done", p$n, "N", p$N, p$policy, "lambda", r$lambda,
      "val_q95", vq, "CI", lo, hi, "\n")
  rm(dcal, zs, fx); if (r$feasible) rm(dval, zv, fxv); gc()
}

out <- do.call(rbind, rows)
out <- out[order(out$N, out$n), ]
write.csv(out, "results/step3/tables/union_recommended_B5000.csv",
          row.names = FALSE)
saveRDS(list(rows = out, B = B, M = M, iterations = ITER,
             note = "Target q95: 0.90% (N=1), 1.80% (N=2); independent B=5000 validation; exact order-statistic 95% CI."),
        "results/step3/raw/union_recommended_B5000.rds", compress = "gzip")
cat("rows:", nrow(out), "\n")
print(out[, c("n", "N", "policy", "target_q95", "lambda", "cal_q95",
              "val_q95", "val_q95_ci_low", "val_q95_ci_high", "ci_ok")],
      row.names = FALSE)
