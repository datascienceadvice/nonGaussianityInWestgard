# Analytic threshold tables.

# k such that E[P_fr(1_ks)] = alpha for a normal Phase II with unknown
# mean and SD estimated from n Phase I observations.
k_marginal_normal <- function(n, alpha = 0.0027) {
  sqrt(1 + 1 / n) * qt(1 - alpha / 2, df = n - 1)
}

# Two-sided normal tolerance factor for content P and confidence 1 - alpha.
# The tolerance interval is xbar +/- k*s.
.k_tolerance_cache <- new.env(parent = emptyenv())

k_tolerance_normal <- function(n, P = 0.99, alpha = 0.05, method = "EXACT") {
  key <- paste(n, format(P, digits = 16), format(alpha, digits = 16), method,
               sep = "|")
  if (exists(key, envir = .k_tolerance_cache, inherits = FALSE)) {
    return(get(key, envir = .k_tolerance_cache, inherits = FALSE))
  }
  x <- as.numeric(seq_len(n))
  ti <- tolerance::normtol.int(x, alpha = alpha, P = P, side = 2, method = method)
  val <- (ti[["2-sided.upper"]] - mean(x)) / sd(x)
  assign(key, val, envir = .k_tolerance_cache)
  val
}

# Precompute all tolerance factors needed by the simulation and the report.
make_tolerance_table <- function(n_values = c(20, 25, 30, 40, 50, 100),
                                 targets = c(0.0027, 0.01),
                                 confidences = c(0.90, 0.95)) {
  grid <- expand.grid(n = n_values, target_pfr = targets,
                      confidence = confidences, KEEP.OUT.ATTRS = FALSE)
  grid$k_tolerance <- mapply(function(n, target, conf) {
    k_tolerance_normal(n, P = 1 - target, alpha = 1 - conf)
  }, grid$n, grid$target_pfr, grid$confidence)
  grid
}

make_table1 <- function(n_values = c(20, 25, 30, 40, 50, 100),
                        targets = c(0.0027, 0.01),
                        confidences = c(0.90, 0.95),
                        tol_factors = NULL) {
  if (is.null(tol_factors) && file.exists("results/tolerance_factors.csv")) {
    tol_factors <- read.csv("results/tolerance_factors.csv")
  }
  rows <- list()
  idx <- 1L
  for (n in n_values) {
    for (target in targets) {
      row <- data.frame(
        n = n,
        target_pfr = target,
        k_marginal = k_marginal_normal(n, target)
      )
      for (conf in confidences) {
        if (!is.null(tol_factors)) {
          sel <- tol_factors$n == n &
            abs(tol_factors$target_pfr - target) < 1e-12 &
            abs(tol_factors$confidence - conf) < 1e-12
          if (sum(sel) == 1L) {
            row[[sprintf("k_ti_conf_%d", round(100 * conf))]] <-
              tol_factors$k_tolerance[sel]
            next
          }
        }
        row[[sprintf("k_ti_conf_%d", round(100 * conf))]] <-
          k_tolerance_normal(n, P = 1 - target, alpha = 1 - conf)
      }
      rows[[idx]] <- row
      idx <- idx + 1L
    }
  }
  do.call(rbind, rows)
}

# Theoretical marginal P_fr for 1_ks under normal Phase I and Phase II,
# without any tolerance multiplier.
pfr_marginal_normal <- function(n, k = 3) {
  2 * pt(-k / sqrt(1 + 1 / n), df = n - 1)
}
