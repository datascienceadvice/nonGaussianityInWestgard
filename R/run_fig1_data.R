# Per-laboratory conditional P_fr data for Figure 1.
source("R/distributions.R")
source("R/probabilities.R")

B <- 10000L
base_seed <- 20261224L
n_values <- c(20L, 30L, 50L, 100L)
dists <- list(make_normal(), make_pearson(1, 3))
out <- list(); idx <- 1L
for (di in seq_along(dists)) {
  dist <- dists[[di]]
  quad <- integration_rule(dist, 128L, type = "gl")
  for (n in n_values) {
    set.seed(base_seed + 800000L + di * 1000L + n)
    x <- matrix(dist$r(B * n), nrow = B, ncol = n)
    mu <- rowMeans(x)
    s <- sqrt(rowSums((x - mu)^2) / (n - 1))
    probs <- {
      lookup <- make_r4s_lookup(dist, quad, s, n_grid = 300L)
      cond_rule_probs(mu, s, dist, k3 = 3,
                      r4_values = eval_r4s_lookup(lookup, s))
    }
    out[[idx]] <- list(
      meta = data.frame(n = n, distribution = dist$label,
                        skew = dist$skew, excess = dist$excess),
      probs = probs
    )
    idx <- idx + 1L
  }
}
saveRDS(out, "results/fig1_lab_pfr.rds")
cat("Figure 1 data saved; scenarios:", length(out), "\n")
