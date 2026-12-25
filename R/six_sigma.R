source("R/distributions.R")
source("R/tables.R")

# Six-Sigma tradeoff for the 1_3s rule under a normal model.
# The critical systematic shift is delta = sigma_level - z_{1-alpha/2}
# (the conventional minus 1.96). P_ed is the conditional probability of a
# positive 1_3s signal at that shift, averaged over Phase I laboratories.
run_six_sigma <- function(B = 50000L, n_values = c(20L, 100L),
                          sigma_levels = seq(3, 6, by = 0.25),
                          base_seed = 20261224L) {
  tol <- read.csv("results/tolerance_factors.csv")
  k_for <- function(n, target) {
    tol$k_tolerance[tol$n == n & abs(tol$target_pfr - target) < 1e-12 &
                      abs(tol$confidence - 0.95) < 1e-12]
  }
  rows <- list(); idx <- 1L
  for (n in n_values) {
    set.seed(base_seed + n)
    x <- matrix(rnorm(B * n), B, n)
    mu <- rowMeans(x)
    s <- sqrt(rowSums((x - mu)^2) / (n - 1))
    thresholds <- list(
      Classic = list(k = 3, target = NA_real_),
      TI_1pct = list(k = k_for(n, 0.01), target = 0.01),
      TI_0.27pct = list(k = k_for(n, 0.0027), target = 0.0027)
    )
    for (label in names(thresholds)) {
      k <- thresholds[[label]]$k
      up <- mu + k * s
      lo <- mu - k * s
      for (S in sigma_levels) {
        delta <- S - qnorm(0.975)
        p_ed <- mean((1 - pnorm(up - delta)) + pnorm(lo - delta))
        p_fr <- mean((1 - pnorm(up)) + pnorm(lo))
        rows[[idx]] <- data.frame(
          n = n, threshold = label, target_pfr = thresholds[[label]]$target,
          k = k, sigma_level = S, critical_shift = delta,
          p_ed = p_ed, mean_pfr = p_fr, stringsAsFactors = FALSE
        )
        idx <- idx + 1L
      }
    }
  }
  do.call(rbind, rows)
}

if (sys.nframe() == 0L) {
  t0 <- proc.time()[["elapsed"]]
  ss <- run_six_sigma()
  write.csv(ss, "results/six_sigma_tradeoff.csv", row.names = FALSE)
  cat("six-sigma rows:", nrow(ss), "elapsed_sec:",
      round(proc.time()[["elapsed"]] - t0, 1), "\n")
}
