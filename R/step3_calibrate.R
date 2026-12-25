# Stage 3 union calibration for the normal model.
# Run separately for N=1 and N=2:
#   WG_STEP3_N=1 Rscript R/step3_calibrate.R
#   WG_STEP3_N=2 Rscript R/step3_calibrate.R
# Optional: WG_STEP3_WORKERS (default 2) for independent parallel jobs,
# WG_STEP3_B / WG_STEP3_M (default 2000 / 2000), WG_STEP3_ITER (default 12),
# WG_STEP3_FORCE=1 to overwrite existing raw files.

source("R/step3_core.R")
B <- as.integer(Sys.getenv("WG_STEP3_B", "2000"))
M <- as.integer(Sys.getenv("WG_STEP3_M", "2000"))
ITER <- as.integer(Sys.getenv("WG_STEP3_ITER", "12"))
N <- as.integer(Sys.getenv("WG_STEP3_N", "1"))
force <- identical(Sys.getenv("WG_STEP3_FORCE"), "1")
raw_dir <- "results/step3/raw"
dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)

targets <- data.frame(
  target_metric = rep(c("q95", "mean"), each = 2),
  alpha = rep(c(0.01, 0.02), times = 2),
  stringsAsFactors = FALSE
)

run_scenario <- function(n, N) {
  cal_seed <- 20261224L + n * 1000L + N * 100L + 31L
  val_seed <- 20261224L + n * 1000L + N * 100L + 47L
  cal <- step3_generate(n, N, B, M, make_normal(), seed = cal_seed)
  zs <- step3_z(cal)
  val <- step3_generate(n, N, B, M, make_normal(), seed = val_seed)
  zs_val <- step3_z(val)

  ms <- sort(unique(c(if (n < 50L) 0L else 10L, 10L, 12L, 14L, 16L)))
  fixed <- lapply(ms, function(m) step3_xbar_flags(zs, m))
  names(fixed) <- as.character(ms)
  fixed_val <- lapply(ms, function(m) step3_xbar_flags(zs_val, m))
  names(fixed_val) <- as.character(ms)

  rows <- list(); idx <- 1L
  for (mi in seq_along(ms)) {
    m <- ms[mi]
    for (ti in seq_len(nrow(targets))) {
      met <- targets$target_metric[ti]; al <- targets$alpha[ti]
      r <- step3_find_lambda(zs, m, met, al, xbar_fixed = fixed[[mi]],
                             iterations = ITER)
      if (r$feasible) {
        v <- step3_metrics(zs_val, r$lambda, m, xbar_fixed = fixed_val[[mi]])
        vq <- v$q95; vm <- v$mean
      } else {
        vq <- NA_real_; vm <- NA_real_
      }
      rows[[idx]] <- data.frame(
        n = n, N = N, target_metric = met, alpha = al,
        xbar_m = m, lambda = r$lambda, feasible = r$feasible,
        cal_q95 = r$cal$q95, cal_mean = r$cal$mean,
        val_q95 = vq, val_mean = vm,
        B = B, M = M, seed_cal = cal_seed, seed_val = val_seed,
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
  rows <- do.call(rbind, rows)

  arch_map <- data.frame(
    architecture = c("No10x", "Full_m10", "Full_m12", "Full_m14", "Full_m16"),
    xbar_m = c(if (n < 50L) 0L else 10L, 10L, 12L, 14L, 16L),
    stringsAsFactors = FALSE
  )
  out <- list(); oi <- 1L
  for (ai in seq_len(nrow(arch_map))) {
    part <- rows[rows$xbar_m == arch_map$xbar_m[ai], ]
    part$architecture <- arch_map$architecture[ai]
    out[[oi]] <- part
    oi <- oi + 1L
  }
  out <- do.call(rbind, out)
  out <- out[, c("n", "N", "architecture", "xbar_m", "target_metric",
                 "alpha", "lambda", "feasible", "cal_q95", "cal_mean",
                 "val_q95", "val_mean", "B", "M", "seed_cal", "seed_val")]
  list(rows = out, seeds = c(cal = cal_seed, val = val_seed),
       calibration_data_generated = TRUE)
}

for (n in c(20L, 30L, 50L, 100L)) {
  f <- file.path(raw_dir, sprintf("union_calibration_n%d_N%d.rds", n, N))
  if (file.exists(f) && !force) {
    cat("skip existing", f, "\n")
    next
  }
  t0 <- Sys.time()
  res <- run_scenario(n, N)
  saveRDS(res, f, compress = "gzip")
  cat("done", n, "N", N, "rows", nrow(res$rows), "elapsed",
      round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2), "min\n")
}
