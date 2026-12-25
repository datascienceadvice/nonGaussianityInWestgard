# Audit reproducibility of the old step 1 null grid: future::multisession
# switched the worker RNG kind to L'Ecuyer-CMRG. Show the same seeds under the
# old worker kind and under the step 2 fixed kind.

source("R/null_sim.R")
B <- 10000L; n <- 20L
old <- read.csv("results/null_grid.csv")
oldrow <- old[old$n == n & old$distribution == "normal" &
                old$method == "Classic" & old$rule == "1_3s", ]
out <- list(); idx <- 1L
for (kind in c("L'Ecuyer-CMRG", "Mersenne-Twister")) {
  RNGkind(kind, "Inversion", "Rejection")
  set.seed(20261224 + n * 100 + 1)
  x <- matrix(make_normal()$r(B * n), nrow = B, ncol = n)
  mu <- rowMeans(x); s <- sqrt(rowSums((x - mu)^2) / (n - 1))
  p13 <- 1 - pnorm(mu + 3 * s) + pnorm(mu - 3 * s)
  out[[idx]] <- data.frame(
    rng_kind = kind, B = B, n = n, seed = 20261224 + n * 100 + 1,
    mean_p13 = mean(p13),
    old_step1_summary_mean = oldrow$mean,
    absolute_difference = mean(p13) - oldrow$mean,
    stringsAsFactors = FALSE
  )
  idx <- idx + 1L
}
res <- do.call(rbind, out)
write.csv(res, "results/step2/tables/rng_audit_old_null_grid.csv", row.names = FALSE)
print(res)
