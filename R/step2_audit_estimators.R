# Estimator audit for Classic, GOST-style trimming and median + 3*Qn.
# Reuses the same seed formula and n/distribution cells as the step 1 null grid,
# then checks against the saved step 1 summaries. Run from project root.

source("R/null_sim.R")

# The step 1 null grid was run with future::multisession, which switches the
# worker RNG kind to L'Ecuyer-CMRG. Reproduce that kind explicitly so the audit
# can be compared exactly with the archived results.
RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
B <- 10000L
base_seed <- 20261224L
labels <- c("normal", "pearson_s1.0_k3.0", "mixture_0.05_n3")
dists <- make_dist_grid()
dist_index <- setNames(
  vapply(labels, function(l) which(vapply(dists, function(d) d$label == l, logical(1))), integer(1)),
  labels
)
n_values <- c(20L, 50L, 100L)
old <- read.csv("results/null_grid.csv")
raw <- list()
rows <- list()

for (label in labels) {
  dist <- dists[[dist_index[[label]]]]
  for (n in n_values) {
    set.seed(base_seed + n * 100L + dist_index[[label]])
    x <- matrix(dist$r(B * n), nrow = B, ncol = n)
    mu_c <- rowMeans(x)
    sd_c <- sqrt(rowSums((x - mu_c)^2) / (n - 1))
    gost <- estimate_gost_matrix(x, dist$r, max_iter = 200L)
    mu_r <- robustbase::rowMedians(x)
    sd_r <- apply(x, 1L, robustbase::Qn)

    method_list <- list(
      Classic = list(mu = mu_c, scale = sd_c),
      GOST_Trim = list(mu = gost$mu, scale = gost$scale),
      Robust_Qn = list(mu = mu_r, scale = sd_r)
    )
    for (method in names(method_list)) {
      est <- method_list[[method]]
      ok <- is.finite(est$mu) & is.finite(est$scale) & est$scale > 0
      p13 <- 1 - dist$cdf(est$mu + 3 * est$scale) +
        dist$cdf(est$mu - 3 * est$scale)
      old_row <- old[old$n == n & old$distribution == label &
                       old$method == method & old$rule == "1_3s", ]
      iters <- if (method == "GOST_Trim") gost$iterations else rep(NA_integer_, B)
      rows[[length(rows) + 1L]] <- data.frame(
        n = n, distribution = label, method = method, B = B,
        n_ok = sum(ok),
        rng_kind = RNGkind()[1L],
        mean_mu = mean(est$mu[ok]),
        mean_scale = mean(est$scale[ok]),
        sd_scale = sd(est$scale[ok]),
        q05_scale = unname(quantile(est$scale[ok], 0.05)),
        q50_scale = unname(quantile(est$scale[ok], 0.50)),
        q95_scale = unname(quantile(est$scale[ok], 0.95)),
        mean_scale_ratio = mean(est$scale[ok]) / mean(sd_c[ok]),
        var_scale = var(est$scale[ok]),
        gost_mean_iters = if (method == "GOST_Trim") mean(iters[ok]) else NA_real_,
        gost_max_iters = if (method == "GOST_Trim") max(iters[ok]) else NA_integer_,
        gost_trim_share = if (method == "GOST_Trim") mean(iters[ok] > 0L) else NA_real_,
        p13_mean = mean(p13[ok]),
        old_p13_mean = old_row$mean,
        p13_diff_vs_old = mean(p13[ok]) - old_row$mean,
        stringsAsFactors = FALSE
      )
    }
    # Efficiency of Qn relative to S (variance ratio), where finite.
    okc <- is.finite(sd_c) & sd_c > 0
    okq <- is.finite(sd_r) & sd_r > 0
    raw[[length(raw) + 1L]] <- list(
      n = n, distribution = label, seed = base_seed + n * 100L + dist_index[[label]],
      mu_classic = mu_c, sd_classic = sd_c,
      mu_gost = gost$mu, sd_gost = gost$scale,
      gost_iters = gost$iterations, gost_converged = gost$converged,
      mu_robust = mu_r, sd_robust = sd_r,
      qn_efficiency = if (all(okc & okq)) var(sd_c) / var(sd_r) else NA_real_
    )
    cat(sprintf("%s n=%d done\n", label, n))
  }
}
tbl <- do.call(rbind, rows)
dir.create("results/step2/raw", showWarnings = FALSE, recursive = TRUE)
dir.create("results/step2/tables", showWarnings = FALSE, recursive = TRUE)
saveRDS(raw, "results/step2/raw/estimator_audit.rds", compress = "gzip")
write.csv(tbl, "results/step2/tables/estimator_audit.csv", row.names = FALSE)
write.csv(
  data.frame(
    n = vapply(raw, function(z) z$n, numeric(1)),
    distribution = vapply(raw, function(z) z$distribution, character(1)),
    qn_efficiency = vapply(raw, function(z) z$qn_efficiency, numeric(1))
  ),
  "results/step2/tables/qn_efficiency.csv", row.names = FALSE
)
print(tbl[, c("n", "distribution", "method", "mean_scale", "sd_scale",
              "gost_mean_iters", "p13_mean", "p13_diff_vs_old")])
