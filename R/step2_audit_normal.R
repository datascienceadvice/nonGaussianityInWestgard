# High-precision audit of the normal finite-sample P_fr against the exact
# Student-t marginal formula. Run from project root.

source("R/distributions.R")
source("R/probabilities.R")
source("R/tables.R")

RNGkind("Mersenne-Twister", "Inversion", "Rejection")
n_values <- c(20L, 30L, 50L, 100L)
B_values <- c("20" = 200000L, "30" = 80000L, "50" = 30000L, "100" = 10000L)
base_seed <- 20261224L
out <- list()
rows <- list()
old <- read.csv("results/null_grid.csv")

for (n in n_values) {
  B <- unname(B_values[[as.character(n)]])
  set.seed(base_seed + n)
  x <- matrix(rnorm(B * n), nrow = B, ncol = n)
  mu <- rowMeans(x)
  s <- sqrt(rowSums((x - mu)^2) / (n - 1))
  p13 <- 1 - pnorm(mu + 3 * s) + pnorm(mu - 3 * s)
  p12 <- 1 - pnorm(mu + 2 * s) + pnorm(mu - 2 * s)
  exact13 <- pfr_marginal_normal(n, 3)
  exact12 <- pfr_marginal_normal(n, 2)
  se13 <- sd(p13) / sqrt(B)
  se12 <- sd(p12) / sqrt(B)
  oldrow <- old[old$n == n & old$distribution == "normal" &
                  old$method == "Classic" & old$rule == "1_3s", ]
  q13 <- quantile(p13, c(0.05, 0.5, 0.95, 0.99))
  q12 <- quantile(p12, c(0.05, 0.5, 0.95, 0.99))
  rows[[length(rows) + 1L]] <- data.frame(
    n = n, B = B, rng_kind = RNGkind()[1L],
    exact_pfr_1_3s = exact13, mean_pfr_1_3s = mean(p13),
    se_pfr_1_3s = se13,
    ci_low_1_3s = mean(p13) - 1.96 * se13,
    ci_high_1_3s = mean(p13) + 1.96 * se13,
    diff_pp_1_3s = 100 * (mean(p13) - exact13),
    z_1_3s = (mean(p13) - exact13) / se13,
    q05_1_3s = q13[1], q50_1_3s = q13[2],
    q95_1_3s = q13[3], q99_1_3s = q13[4],
    exact_pfr_1_2s = exact12, mean_pfr_1_2s = mean(p12),
    se_pfr_1_2s = se12,
    diff_pp_1_2s = 100 * (mean(p12) - exact12),
    old_B10000_mean_1_3s = oldrow$mean,
    old_B10000_se_1_3s = oldrow$sd / 100,
    stringsAsFactors = FALSE
  )
  out[[length(out) + 1L]] <- list(
    n = n, B = B, seed = base_seed + n, rng_kind = RNGkind()[1L],
    p13 = p13, p12 = p12, exact13 = exact13, exact12 = exact12
  )
  cat(sprintf("n=%d B=%d done\n", n, B))
}
tbl <- do.call(rbind, rows)
dir.create("results/step2/raw", showWarnings = FALSE, recursive = TRUE)
dir.create("results/step2/tables", showWarnings = FALSE, recursive = TRUE)
saveRDS(out, "results/step2/raw/normal_precision.rds", compress = "gzip")
write.csv(tbl, "results/step2/tables/normal_precision_audit.csv", row.names = FALSE)
print(tbl)
