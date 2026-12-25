# Fast unit checks for the step 2 engine. Run from project root.

source("R/step2_core.R")
source("R/westgard.R")

assert_true <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)

# Policy thresholds.
tol <- read.csv("results/tolerance_factors.csv")
p <- step2_policy_table(20, 0.01, 0.95, tol)
assert_true(abs(p$k3[p$policy == "Tol_only3"] -
                 tol$k_tolerance[tol$n == 20 & abs(tol$target_pfr - 0.01) < 1e-12 &
                                   abs(tol$confidence - 0.95) < 1e-12]) < 1e-12,
            "Tol_only3 k3 equals tolerance factor")
assert_true(p$k2[p$policy == "Tol_only3"] == 2 &&
              p$k1[p$policy == "Tol_only3"] == 1 &&
              p$k4[p$policy == "Tol_only3"] == 4,
            "Tol_only3 leaves other thresholds unchanged")
assert_true(p$k2[p$policy == "Tol_scale2"] != 2 &&
              p$k1[p$policy == "Tol_scale2"] == 1 &&
              p$k4[p$policy == "Tol_scale2"] == 4,
            "Tol_scale2 scales only 2s thresholds")
assert_true(p$k1[p$policy == "Tol_scale_all"] != 1 &&
              p$k2[p$policy == "Tol_scale_all"] != 2 &&
              p$k4[p$policy == "Tol_scale_all"] != 4,
            "Tol_scale_all scales all amplitude thresholds")

# Default flags match the step 1 implementation.
set.seed(4242)
z <- rnorm(200)
f_old <- all_rule_flags(z)
f_new <- all_rule_flags_step2(z, 1, 2, 3, 4)
assert_true(identical(unname(f_old), unname(f_new)),
            "default threshold flags match step 1")
# Changing k3 affects 1_3s only among the point rules.
f3 <- all_rule_flags_step2(c(3.2, 0, 0), 1, 2, 4, 4)
assert_true(!f3[1, "1_3s"] && f3[1, "1_2s"], "k3 threshold change")
# Changing k4 affects R4s.
fr <- all_rule_flags_step2(c(0, 4.5), 1, 2, 3, 5)
assert_true(!fr[2, "R_4s"], "k4 threshold change")

# ARL summary edge cases.
a1 <- arl_stats_step2(rep(1L, 10), 100)
assert_true(a1$arl_mean_trunc == 1 && a1$arl_median_km == 1 &&
              a1$arl_censor_share == 0, "ARL all event at 1")
a2 <- arl_stats_step2(rep(101L, 10), 100)
assert_true(a2$arl_mean_trunc == 100 && is.na(a2$arl_median_km) &&
              a2$arl_censor_share == 1 && a2$arl_rmst_M == 100,
            "ARL all censored")

# N=2 aggregation: first trigger of an OR is the minimum level first trigger.
specs <- readRDS("results/step2/config/groups.rds")
s <- Filter(function(x) x$suite == "main" && x$n == 20 &&
              x$dist_label == "normal" && x$N == 2 && x$batch == 1, specs)[[1]]
s$B <- 6L; s$M <- 120L
r <- step2_run_group(s)
for (rule in c("1_2s", "1_3s", "2_2s", "R_4s", "4_1s", "10_xbar", "multi")) {
  l1 <- r$level_first[, 1L, "Classic", "null", rule]
  l2 <- r$level_first[, 2L, "Classic", "null", rule]
  rr <- r$run_first[, "Classic", "null", rule]
  assert_true(identical(rr, pmin(l1, l2)),
              paste("N=2 run-level first trigger for", rule))
}
# Determinism of the same group/seed.
r2 <- step2_run_group(s)
assert_true(identical(r$run_rate, r2$run_rate) &&
              identical(r$run_first, r2$run_first),
            "same group/seed is deterministic")

cat("All step 2 core tests passed.\n")
