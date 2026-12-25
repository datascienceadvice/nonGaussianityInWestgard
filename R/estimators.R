# Phase I estimators.

estimate_classic <- function(x) {
  list(mu = mean(x), scale = sd(x), iterations = 0L, converged = TRUE, method = "Classic")
}

# Vectorised GOST-style trimming: repeatedly discard points outside xbar +/- 3S
# and draw replacements until no point is outside the limits.
estimate_gost_matrix <- function(x, rgen, max_iter = 200L) {
  x <- as.matrix(x)
  nn <- ncol(x)
  if (nn < 2L) stop("GOST trimming requires at least two observations")
  fail <- rep(FALSE, nrow(x))
  iterations <- integer(nrow(x))
  for (iter in seq_len(max_iter)) {
    m <- rowMeans(x)
    s <- sqrt(rowSums((x - m)^2) / (ncol(x) - 1))
    bad <- abs(x - m) > 3 * s
    any_bad <- rowSums(bad) > 0
    iterations[any_bad] <- iter
    if (!any(any_bad)) break
    # A zero-SD sample would make the trimming criterion degenerate.
    zero_sd <- any_bad & (!is.finite(s) | s == 0)
    fail[zero_sd] <- TRUE
    bad[zero_sd, ] <- FALSE
    n_replace <- sum(bad)
    if (n_replace > 0) {
      x[bad] <- rgen(n_replace)
    }
    if (iter == max_iter) {
      fail[any_bad] <- TRUE
    }
  }
  m <- rowMeans(x)
  s <- sqrt(rowSums((x - m)^2) / (ncol(x) - 1))
  data.frame(
    mu = m, scale = s, iterations = iterations,
    converged = !fail & is.finite(m) & is.finite(s) & s > 0,
    method = "GOST_Trim", stringsAsFactors = FALSE
  )
}

# n is passed explicitly because estimate_gost_matrix uses it for validation.
estimate_gost_one <- function(x, rgen, max_iter = 200L) {
  n <- length(x)
  for (iter in seq_len(max_iter)) {
    m <- mean(x)
    s <- sd(x)
    if (!is.finite(m) || !is.finite(s) || s <= 0) {
      return(list(mu = NA_real_, scale = NA_real_, iterations = iter,
                  converged = FALSE, method = "GOST_Trim"))
    }
    bad <- abs(x - m) > 3 * s
    if (!any(bad)) {
      return(list(mu = m, scale = s, iterations = iter,
                  converged = TRUE, method = "GOST_Trim"))
    }
    x <- c(x[!bad], rgen(sum(bad)))
  }
  m <- mean(x); s <- sd(x)
  list(mu = m, scale = s, iterations = max_iter,
       converged = FALSE, method = "GOST_Trim")
}

estimate_robust <- function(x) {
  list(mu = median(x), scale = robustbase::Qn(x), iterations = 0L,
       converged = is.finite(median(x)) && is.finite(robustbase::Qn(x)),
       method = "Robust_Qn")
}

estimate_all <- function(x, rgen) {
  out <- list(
    Classic = estimate_classic(x),
    GOST_Trim = estimate_gost_one(x, rgen),
    Robust_Qn = estimate_robust(x)
  )
  out
}
