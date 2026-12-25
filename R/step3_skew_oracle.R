# Stage 3 Skew_Fix benchmark (a): direct Monte-Carlo union calibration under
# a known Pearson law. This is an oracle benchmark, not yet a Phase-I-only
# bootstrap estimator. Architecture: Union_No10x (no xbar for n<50, 10-xbar
# for n>=50), cross-level R_4s for N=2.
source("R/step3_core.R")
B <- as.integer(Sys.getenv("WG_STEP3_SKEW_B", "1000"))
M <- as.integer(Sys.getenv("WG_STEP3_SKEW_M", "2000"))
ITER <- as.integer(Sys.getenv("WG_STEP3_SKEW_ITER", "12"))
N <- as.integer(Sys.getenv("WG_STEP3_N", "1"))
raw_dir <- "results/step3/raw"
dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)

specs <- list(
  list(label = "pearson_s1.0_k3.0", dist = make_pearson(1.0, 3.0), offset = 101000L),
  list(label = "pearson_s0.5_k1.5", dist = make_pearson(0.5, 1.5), offset = 102000L)
)
rows <- list(); idx <- 1L
for (si in seq_along(specs)) for (n in c(20L, 30L, 50L, 100L)) {
  m <- if (n < 50L) 0L else 10L
  seed <- 20261224L + specs[[si]]$offset + n * 1000L + N * 100L + 71L
  d <- step3_generate(n, N, B, M, specs[[si]]$dist, seed = seed)
  zs <- step3_z(d)
  fx <- step3_xbar_flags(zs, m)
  alpha <- if (N == 1L) 0.01 else 0.02
  r <- step3_find_lambda(zs, m, metric = "q95", alpha = alpha,
                         xbar_fixed = fx, iterations = ITER)
  rows[[idx]] <- data.frame(
    distribution = specs[[si]]$label, n = n, N = N,
    architecture = "No10x", xbar_m = m, lambda = r$lambda,
    feasible = r$feasible, target_alpha = alpha,
    cal_q95 = r$cal$q95, cal_mean = r$cal$mean,
    B = B, M = M, seed = seed, stringsAsFactors = FALSE
  )
  idx <- idx + 1L
  cat("done", specs[[si]]$label, n, N, "lambda", r$lambda, "feas", r$feasible, "\n")
}
out <- do.call(rbind, rows)
write.csv(out, sprintf("results/step3/tables/skew_oracle_calibration_N%d.csv", N),
          row.names = FALSE)
