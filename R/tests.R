# Fast deterministic checks of the simulation building blocks.
source("R/distributions.R")
source("R/estimators.R")
source("R/westgard.R")
source("R/probabilities.R")
source("R/tables.R")

assert_true <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)

# Rules on hand-built sequences.
z <- c(0, 2.1, 2.2, 0)
assert_true(identical(flags_1_2s(z), c(FALSE, TRUE, TRUE, FALSE)), "1_2s flags")
assert_true(identical(flags_2_2s(z), c(FALSE, FALSE, TRUE, FALSE)), "2_2s flags")
assert_true(identical(flags_4_1s(rep(1.1, 4)), c(FALSE, FALSE, FALSE, TRUE)),
            "4_1s flags")
assert_true(identical(flags_10_xbar(rep(0.01, 10)), c(rep(FALSE, 9), TRUE)),
            "10_xbar flags")
assert_true(identical(flags_R_4s(c(0, 4.5)), c(FALSE, TRUE)), "R_4s flags")
assert_true(!any(all_rule_flags(c(2.1, 0, 0))[, "multi"]),
            "1_2s must not reject as multi")
assert_true(any(all_rule_flags(c(3.1, 0, 0))[, "multi"]),
            "1_3s must reject as multi")

# Affine invariance of standardisation and of all rules.
set.seed(10)
y <- rnorm(50, 2, 1.3)
for (rule in colnames(all_rule_flags(y))) {
  f1 <- westgard_flags((y - 2) / 1.3, rule)
  f2 <- westgard_flags((5 * y + 7 - (5 * 2 + 7)) / (5 * 1.3), rule)
  assert_true(identical(f1, f2), paste("affine invariance", rule))
}

# Conditional probabilities for a normal distribution at known limits.
dn <- make_normal()
quad <- integration_rule(dn, 128L, type = "gl")
pr <- cond_rule_probs(mu = 0, scale = 1, dist = dn,
                      qnodes = quad$q, qweights = quad$w)
assert_true(abs(pr[, "1_2s"] - 2 * pnorm(-2)) < 1e-6, "normal 1_2s")
assert_true(abs(pr[, "1_3s"] - 2 * pnorm(-3)) < 1e-6, "normal 1_3s")
assert_true(abs(pr[, "10_xbar"] - 2 * 0.5^10) < 1e-9, "normal 10_xbar")
assert_true(abs(pr[, "R_4s"] - 2 * pnorm(-4 / sqrt(2))) < 1e-5,
            "normal R_4s quadrature")
lk <- make_r4s_lookup(dn, quad, c(0.5, 1, 2))
direct <- r4s_values(dn, quad, c(0.5, 1, 2))
assert_true(max(abs(eval_r4s_lookup(lk, c(0.5, 1, 2)) - direct)) < 1e-5,
            "R_4s lookup interpolation")

# Marginal normal formula vs conditional probabilities averaged over laboratories.
set.seed(11)
B <- 5000L; n <- 20L
x <- matrix(rnorm(B * n), B, n)
mu <- rowMeans(x)
s <- sqrt(rowSums((x - mu)^2) / (n - 1))
p13 <- 1 - pnorm(mu + 3 * s) + pnorm(mu - 3 * s)
assert_true(abs(mean(p13) - pfr_marginal_normal(n, 3)) < 6e-4,
            "mean conditional P_fr matches marginal t formula")

# The saved tolerance factors must satisfy their frequency guarantee under N(0,1).
tt <- read.csv("results/tolerance_factors.csv")
set.seed(12)
B2 <- 4000L
x2 <- matrix(rnorm(B2 * n), B2, n)
m2 <- rowMeans(x2)
s2 <- sqrt(rowSums((x2 - m2)^2) / (n - 1))
check_tol <- function(target, min_share) {
  k <- tt$k_tolerance[tt$n == n & abs(tt$target_pfr - target) < 1e-12 &
                        abs(tt$confidence - 0.95) < 1e-12]
  assert_true(length(k) == 1L, paste("tolerance factor row", target))
  coverage <- pnorm(m2 + k * s2) - pnorm(m2 - k * s2)
  share <- mean(coverage >= 1 - target)
  assert_true(share >= min_share,
              sprintf("tolerance guarantee target=%g share=%.3f", target, share))
  invisible(share)
}
check_tol(0.01, 0.935)
check_tol(0.0027, 0.935)

# Mixture is standardised: approximate variance and mean.
set.seed(13)
dm <- make_mixture()
xm <- dm$r(200000)
assert_true(abs(mean(xm)) < 0.02, "mixture mean")
assert_true(abs(var(xm) - 1) < 0.03, "mixture variance")

cat("All R core tests passed.\n")
