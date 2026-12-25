# Stage 3 Skew_Fix variant (a): nonparametric empirical-bootstrap calibration
# of the union threshold from Phase I only.
# A training Phase I sample is pooled to form an empirical law; new Phase I
# and Phase II streams are resampled from that empirical law. lambda* is then
# evaluated on an independent sample from the true Pearson law.
source("R/step3_core.R")

B_TRAIN <- as.integer(Sys.getenv("WG_STEP3_BOOT_TRAIN_B", "2000"))
B_BOOT <- as.integer(Sys.getenv("WG_STEP3_BOOT_B", "1000"))
B_VAL <- as.integer(Sys.getenv("WG_STEP3_BOOT_VAL_B", "2000"))
M <- as.integer(Sys.getenv("WG_STEP3_BOOT_M", "2000"))
ITER <- as.integer(Sys.getenv("WG_STEP3_BOOT_ITER", "12"))
N <- as.integer(Sys.getenv("WG_STEP3_N", "1"))
raw_dir <- "results/step3/raw"
dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)

specs <- list(
  list(label = "pearson_s1.0_k3.0", dist = make_pearson(1.0, 3.0), offset = 201000L),
  list(label = "pearson_s0.5_k1.5", dist = make_pearson(0.5, 1.5), offset = 202000L)
)

make_empirical <- function(pool, label) {
  pool <- as.numeric(pool)
  pool <- (pool - mean(pool)) / sd(pool)
  list(label = label, kind = "empirical",
       r = function(k) sample(pool, k, replace = TRUE))
}

rows <- list(); idx <- 1L
for (si in seq_along(specs)) for (n in c(20L, 30L, 50L, 100L)) {
  m <- if (n < 50L) 0L else 10L
  alpha <- if (N == 1L) 0.01 else 0.02
  train_seed <- 20261224L + specs[[si]]$offset + n * 1000L + N * 100L + 83L
  boot_seed <- 20261224L + specs[[si]]$offset + n * 1000L + N * 100L + 97L
  val_seed <- 20261224L + specs[[si]]$offset + n * 1000L + N * 100L + 109L
  set.seed(train_seed)
  x_train <- matrix(specs[[si]]$dist$r(B_TRAIN * n), nrow = B_TRAIN, ncol = n)
  emp <- make_empirical(as.vector(x_train),
                        paste0("bootstrap_", specs[[si]]$label))
  db <- step3_generate(n, N, B_BOOT, M, emp, seed = boot_seed)
  zs <- step3_z(db)
  fx <- step3_xbar_flags(zs, m)
  r <- step3_find_lambda(zs, m, metric = "q95", alpha = alpha,
                         xbar_fixed = fx, iterations = ITER)
  if (r$feasible) {
    dv <- step3_generate(n, N, B_VAL, M, specs[[si]]$dist, seed = val_seed)
    zv <- step3_z(dv)
    fxv <- step3_xbar_flags(zv, m)
    vm <- step3_metrics(zv, r$lambda, m, xbar_fixed = fxv)
    vq <- vm$q95; vmean <- vm$mean
  } else {
    vq <- NA_real_; vmean <- NA_real_
  }
  rows[[idx]] <- data.frame(
    distribution = specs[[si]]$label, n = n, N = N,
    architecture = "No10x", xbar_m = m, lambda = r$lambda,
    feasible = r$feasible, target_alpha = alpha,
    boot_q95 = r$cal$q95, boot_mean = r$cal$mean,
    val_q95 = vq, val_mean = vmean,
    B_train = B_TRAIN, B_boot = B_BOOT, B_val = B_VAL, M = M,
    train_seed = train_seed, boot_seed = boot_seed, val_seed = val_seed,
    stringsAsFactors = FALSE
  )
  idx <- idx + 1L
  cat("done", specs[[si]]$label, n, N, "lambda", r$lambda,
      "feas", r$feasible, "val_q95", vq, "\n")
}
out <- do.call(rbind, rows)
write.csv(out, sprintf("results/step3/tables/skew_bootstrap_calibration_N%d.csv", N),
          row.names = FALSE)
