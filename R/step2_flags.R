# Save full run-level flag matrices for a few representative Classic/null
# scenarios. The engine's RNG order is reproduced so that colMeans and first
# trigger times must match the archived group exactly.

source("R/step2_core.R")
specs <- readRDS("results/step2/config/groups.rds")
sel <- c("main_n20_normal_N1_b1", "main_n20_normal_N2_b1",
         "main_n20_pearson_s1.0_k3.0_N1_b1",
         "main_n20_pearson_s1.0_k3.0_N2_b1")
save_one <- function(id) {
  spec <- Filter(function(s) s$group_id == id, specs)[[1L]]
  raw <- readRDS(file.path("results/step2/raw", paste0(id, ".rds")))
  pol <- spec$policies[spec$policies$policy == "Classic", ]
  cond <- spec$conditions[spec$conditions$condition == "null", ]
  step2_rng_kind()
  B <- spec$B; M <- spec$M; N <- spec$N; n <- spec$n
  rules <- c("1_2s", "1_3s", "2_2s", "R_4s", "4_1s", "10_xbar", "multi",
             "R_4s_cross", "multi_cross")
  flags <- array(FALSE, dim = c(B, M, length(rules)),
                 dimnames = list(NULL, NULL, rules))
  for (b in seq_len(B)) {
    set.seed(spec$seed + b)
    mu <- numeric(N); sdv <- numeric(N); eps <- vector("list", N)
    for (l in seq_len(N)) {
      x <- spec$dist$r(n)
      mu[l] <- mean(x); sdv[l] <- sd(x)
      eps[[l]] <- spec$dist$r(M)
    }
    zs <- lapply(seq_len(N), function(l) (cond$delta + cond$lambda * eps[[l]] - mu[l]) / sdv[l])
    lfl <- lapply(zs, function(z) all_rule_flags_step2(z, pol$k1, pol$k2, pol$k3, pol$k4))
    if (N == 1L) {
      run <- cbind(lfl[[1L]], R_4s_cross = FALSE,
                   multi_cross = lfl[[1L]][, "multi"])
    } else {
      base <- lfl[[1L]]
      for (l in 2:N) base <- base | lfl[[l]]
      cross <- abs(zs[[1L]] - zs[[2L]]) > pol$k4
      run <- cbind(base, R_4s_cross = cross,
                   multi_cross = base[, "multi"] | cross)
    }
    flags[b, , ] <- run
  }
  # Check that the reconstructed flags reproduce the engine's per-lab rate and
  # first-trigger arrays for Classic/null.
  rr <- raw$run_rate[, "Classic", "null", ]
  rf <- raw$run_first[, "Classic", "null", ]
  calc_rate <- apply(flags, c(1L, 3L), mean)
  calc_first <- apply(flags, c(1L, 3L), function(v) first_trigger_step2(matrix(v, ncol = 1L)))
  if (!isTRUE(all.equal(calc_rate, rr, tolerance = 1e-12)))
    stop("rate reconstruction mismatch: ", id)
  if (!identical(calc_first, rf)) stop("first-trigger reconstruction mismatch: ", id)
  saveRDS(list(meta = list(group_id = id, n = n, N = N,
                           dist = spec$dist_label, B = B, M = M,
                           seed = spec$seed, policy = "Classic",
                           condition = "null", rules = rules),
               flags = flags),
          file.path("results/step2/raw", paste0("flags_", id, ".rds")),
          compress = "gzip")
  cat("saved flags:", id, "\n")
}
for (id in sel) if (file.exists(file.path("results/step2/raw", paste0(id, ".rds")))) save_one(id)
