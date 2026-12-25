# Stage 3.1: exclusive rule attribution for Tol_scale_all under the stage 3
# rule architecture (R_4s only for N=2, cross-level).
source("R/step3_core.R")
B <- 2000L; M <- 2000L
tt <- read.csv("results/tolerance_factors.csv")
K <- tt[tt$confidence == 0.95 & tt$target_pfr == 0.01, ]
rows <- list(); idx <- 1L
for (n in c(20L, 30L, 50L, 100L)) for (N in 1:2) {
  seed <- 20261224L + n * 1000L + N * 100L + 31L
  d <- step3_generate(n, N, B, M, make_normal(), seed = seed)
  zs <- step3_z(d)
  L <- K$k_tolerance[K$n == n]
  a <- step3_attribute(zs, lambda = L / 3, xbar_m = 10L)
  rows[[idx]] <- data.frame(
    n = n, N = N, policy = "Tol_scale_all", L = L,
    rule = names(a)[grepl("^exclusive\\.", names(a))],
    exclusive_share = unname(a[grepl("^exclusive_share\\.", names(a))]),
    exclusive_count = unname(a[grepl("^exclusive\\.", names(a))]),
    union_count = unname(a["total_union"]),
    B = B, M = M, seed = seed, stringsAsFactors = FALSE
  )
  idx <- idx + 1L
}
out <- do.call(rbind, rows)
write.csv(out, "results/step3/tables/rule_attribution_tol_scale_all.csv",
          row.names = FALSE)
print(out[, c("n", "N", "rule", "exclusive_share", "union_count")], row.names = FALSE)
