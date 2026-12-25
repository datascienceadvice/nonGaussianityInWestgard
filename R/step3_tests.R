# Small tests for the stage 3 vectorised engine.
source("R/step3_core.R")

# rolling all-ones window
set.seed(1)
m <- matrix(runif(5 * 50) < 0.4, 5, 50)
got <- step3_rolling_all_mat(m, 4)
exp <- t(apply(m, 1, function(v) {
  out <- rep(FALSE, length(v))
  if (length(v) >= 4) for (j in 4:length(v)) out[j] <- all(v[(j - 3):j])
  out
}))
stopifnot(identical(got, exp))

# union must equal the OR of the individual rule flags
d <- step3_generate(30, 2, 40, 300, make_normal(), seed = 11)
zs <- step3_z(d)
rf <- step3_rule_flags(zs, lambda = 1.2, xbar_m = 10)
u <- step3_union_flags(zs, lambda = 1.2, xbar_m = 10)
stopifnot(identical(rf$union,
                    Reduce(`|`, lapply(rf$flags, identity))))
stopifnot(identical(u, rf$union))
stopifnot(all(!rf$flags$R_4s) == FALSE)  # N=2 must have cross-level R_4s

d1 <- step3_generate(30, 1, 40, 300, make_normal(), seed = 12)
zs1 <- step3_z(d1)
rf1 <- step3_rule_flags(zs1, lambda = 1.2, xbar_m = 10)
stopifnot(all(!rf1$flags$R_4s))

# 10_xbar flags do not change with lambda (they are scale-free)
fx <- step3_xbar_flags(zs, 10)
u1 <- step3_union_flags(zs, lambda = 1, xbar_m = 10, xbar_fixed = fx)
u2 <- step3_union_flags(zs, lambda = 2, xbar_m = 10, xbar_fixed = fx)
stopifnot(all(u2 <= u1))

# deterministic regeneration
d2 <- step3_generate(30, 2, 40, 300, make_normal(), seed = 11)
stopifnot(identical(d$mu, d2$mu), identical(d$eps, d2$eps))

# calibration on a tiny sample: no-xbar target must be reachable
d3 <- step3_generate(20, 1, 100, 500, make_normal(), seed = 13)
zs3 <- step3_z(d3)
r <- step3_find_lambda(zs3, 0, metric = "q95", alpha = 0.20,
                       lower = 0.1, upper = 5, iterations = 12)
stopifnot(r$feasible, abs(r$cal$q95 - 0.20) < 0.01)

cat("All step 3 core tests passed.\n")
