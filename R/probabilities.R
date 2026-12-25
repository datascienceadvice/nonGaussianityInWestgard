# Conditional false-signal probabilities for single rules, given Phase I
# estimates (mu_hat, scale_hat) and a specified Phase II distribution G.

# Conditional P(R_4s) depends on the estimated scale only (the difference of
# two independent Phase II observations is translation invariant). For a grid
# of scales we evaluate the quadrature once and interpolate log(s) -> p.
r4s_values <- function(dist, quadrature, scales) {
  d <- 4 * scales
  mat <- outer(d, quadrature$q, "+")
  pmat <- matrix(dist$cdf(as.vector(mat)), nrow = length(d),
                 ncol = length(quadrature$q))
  2 * as.vector((1 - pmat) %*% quadrature$w)
}

make_r4s_lookup <- function(dist, quadrature, scales, n_grid = 300L) {
  scales <- scales[is.finite(scales) & scales > 0]
  if (length(scales) == 0L) stop("no positive scales for R_4s lookup")
  lo <- log(min(scales)) - 1
  hi <- log(max(scales)) + 1
  s_grid <- exp(seq(lo, hi, length.out = n_grid))
  list(log_s = log(s_grid),
       p = r4s_values(dist, quadrature, s_grid))
}

eval_r4s_lookup <- function(lookup, scales) {
  out <- rep(NA_real_, length(scales))
  ok <- is.finite(scales) & scales > 0
  if (any(ok)) {
    out[ok] <- approx(lookup$log_s, lookup$p, xout = log(scales[ok]),
                      rule = 2, ties = "ordered")$y
  }
  out
}

cond_rule_probs <- function(mu, scale, dist, k3 = 3, qnodes = NULL,
                            qweights = NULL, r4_values = NULL,
                            include_r4s = TRUE) {
  B <- length(mu)
  stopifnot(length(scale) == B)
  p <- matrix(NA_real_, nrow = B, ncol = 6L)
  colnames(p) <- c("1_2s", "1_3s", "2_2s", "R_4s", "4_1s", "10_xbar")
  F <- dist$cdf

  p_hi2 <- 1 - F(mu + 2 * scale)
  p_lo2 <- F(mu - 2 * scale)
  p[, "1_2s"] <- p_hi2 + p_lo2
  p_hi3 <- 1 - F(mu + k3 * scale)
  p_lo3 <- F(mu - k3 * scale)
  p[, "1_3s"] <- p_hi3 + p_lo3

  # Two (four) consecutive independent points beyond the same limit.
  p[, "2_2s"] <- p_hi2^2 + p_lo2^2
  p_hi1 <- 1 - F(mu + scale)
  p_lo1 <- F(mu - scale)
  p[, "4_1s"] <- p_hi1^4 + p_lo1^4

  # Ten consecutive points on one side of the estimated mean.
  p_pos <- 1 - F(mu)
  p_neg <- F(mu)
  p[, "10_xbar"] <- p_pos^10 + p_neg^10

  if (include_r4s) {
    if (!is.null(r4_values)) {
      p[, "R_4s"] <- r4_values
    } else {
      if (is.null(qnodes)) stop("qnodes are required for R_4s")
      d <- 4 * scale
      # P(|Y1-Y2|>d) = 2 E[1-F(Y1+d)], evaluated by quadrature over Y1's
      # distribution. This is conditional on the estimated limits.
      mat <- outer(d, qnodes, "+")
      pmat <- F(as.vector(mat))
      pmat <- matrix(pmat, nrow = length(d), ncol = length(qnodes))
      if (is.null(qweights)) {
        p[, "R_4s"] <- 2 * rowMeans(1 - pmat)
      } else {
        p[, "R_4s"] <- 2 * as.vector((1 - pmat) %*% qweights)
      }
    }
  }
  # Guard tiny numerical excursions.
  p <- pmin(pmax(p, 0), 1)
  p
}

# Analytic summary over laboratories.
summarise_pfr <- function(prob_matrix, metadata, thresholds = c(0.01, 0.015, 0.02)) {
  rules <- colnames(prob_matrix)
  out <- vector("list", length(rules))
  for (j in seq_along(rules)) {
    v <- prob_matrix[, j]
    qs <- quantile(v, probs = c(0.05, 0.5, 0.9, 0.95, 0.99), names = FALSE,
                   na.rm = TRUE)
    row <- cbind(metadata, data.frame(
      rule = rules[j],
      n_missing = sum(!is.finite(v)),
      mean = mean(v, na.rm = TRUE),
      sd = sd(v, na.rm = TRUE),
      p05 = qs[1], p50 = qs[2], p90 = qs[3], p95 = qs[4], p99 = qs[5],
      max = max(v, na.rm = TRUE)
    ))
    for (thr in thresholds) {
      row[[sprintf("share_gt_%s", format(thr, scientific = FALSE))]] <-
        mean(v > thr, na.rm = TRUE)
    }
    out[[j]] <- row
  }
  do.call(rbind, out)
}
