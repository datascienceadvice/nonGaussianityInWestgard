# Distribution objects used by the simulation study.
# All distributions are standardised to mean 0 and variance 1.
library(PearsonDS)

mix_sd1 <- 1 / sqrt(0.95 + 0.05 * 3^2)
mix_sd2 <- 3 * mix_sd1

make_normal <- function() {
  list(
    label = "normal",
    kind = "normal",
    skew = 0,
    excess = 0,
    r = function(n) rnorm(n, 0, 1),
    cdf = function(x) pnorm(x),
    pdf = function(x) dnorm(x)
  )
}

make_mixture <- function(weight = 0.05) {
  w <- weight
  s1 <- 1 / sqrt((1 - w) + w * 9)
  s2 <- 3 * s1
  list(
    label = sprintf("mixture_%.2f_n3", w),
    kind = "mixture",
    skew = 0,
    # excess kurtosis of the standardised contaminated normal
    # E[X^4] = 3 * ((1-w)*s1^4 + w*s2^4), with variance 1
    excess = 3 * ((1 - w) * s1^4 + w * s2^4) - 3,
    weight = w,
    s1 = s1,
    s2 = s2,
    r = function(n) {
      u <- runif(n)
      ifelse(u < w, rnorm(n, 0, s2), rnorm(n, 0, s1))
    },
    cdf = function(x) (1 - w) * pnorm(x, 0, s1) + w * pnorm(x, 0, s2),
    pdf = function(x) (1 - w) * dnorm(x, 0, s1) + w * dnorm(x, 0, s2)
  )
}

make_pearson <- function(skew, excess) {
  moments <- c(mean = 0, variance = 1, skewness = skew, kurtosis = excess + 3)
  # A cheap validity check: invalid moment triples throw or produce non-finite draws.
  probe <- tryCatch(PearsonDS::rpearson(32, moments = moments), error = function(e) NULL)
  feasible <- !is.null(probe) && all(is.finite(probe))
  list(
    label = sprintf("pearson_s%.1f_k%.1f", skew, excess),
    kind = "pearson",
    skew = skew,
    excess = excess,
    moments = moments,
    feasible = feasible,
    r = function(n) PearsonDS::rpearson(n, moments = moments),
    cdf = function(x) PearsonDS::ppearson(x, moments = moments),
    pdf = function(x) PearsonDS::dpearson(x, moments = moments)
  )
}

# Quantiles for the mixture, computed by vectorised bisection.
make_mixture_q <- function(w = 0.05, tol = 1e-12, max_iter = 200L) {
  s1 <- 1 / sqrt((1 - w) + w * 9)
  s2 <- 3 * s1
  function(p) {
    p <- pmin(pmax(p, 0), 1)
    lo <- rep(-40, length(p))
    hi <- rep(40, length(p))
    for (i in seq_len(max_iter)) {
      mid <- (lo + hi) / 2
      cdf_mid <- (1 - w) * pnorm(mid, 0, s1) + w * pnorm(mid, 0, s2)
      too_low <- cdf_mid < p
      lo[too_low] <- mid[too_low]
      hi[!too_low] <- mid[!too_low]
      if (max(hi - lo) < tol) break
    }
    (lo + hi) / 2
  }
}

make_quantile <- function(dist, nodes = 128L) {
  if (dist$kind == "normal") {
    qfun <- function(p) qnorm(p)
    qfun
  } else if (dist$kind == "pearson") {
    qfun <- function(p) PearsonDS::qpearson(p, moments = dist$moments)
    qfun
  } else if (dist$kind == "mixture") {
    make_mixture_q(dist$weight)
  } else {
    stop("unsupported distribution kind")
  }
}

# Gauss-Legendre rule on [-1, 1] (Golub-Welsch, base R only).
gauss_legendre <- function(n = 64L) {
  if (n < 2L) stop("n must be at least 2")
  i <- seq_len(n - 1L)
  beta <- i / sqrt(4 * i^2 - 1)
  J <- matrix(0, n, n)
  J[cbind(1:(n - 1L), 2:n)] <- beta
  J[cbind(2:n, 1:(n - 1L))] <- beta
  e <- eigen(J, symmetric = TRUE)
  list(nodes = e$values, weights = 2 * e$vectors[1, ]^2)
}

# Quadrature for E[f(Q(U))] on U in [0,1]. Nodes lie strictly inside (0,1);
# weights sum to 1.
integration_rule <- function(dist, n_nodes = 128L, type = c("gl", "midpoint")) {
  type <- match.arg(type)
  if (type == "gl") {
    gl <- gauss_legendre(n_nodes)
    p <- (gl$nodes + 1) / 2
    w <- gl$weights / 2
  } else {
    p <- (seq_len(n_nodes) - 0.5) / n_nodes
    w <- rep(1 / n_nodes, n_nodes)
  }
  qfun <- make_quantile(dist)
  q <- qfun(p)
  if (any(!is.finite(q))) {
    stop(sprintf("non-finite quantiles for %s", dist$label))
  }
  list(q = q, w = w)
}

integration_nodes <- function(dist, n_nodes = 128L) {
  integration_rule(dist, n_nodes, type = "midpoint")$q
}
