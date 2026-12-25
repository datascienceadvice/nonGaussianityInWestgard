# Westgard rule indicators on a standardised stream z.
# A TRUE at position t means that the rule rejects at t using the information
# available up to and including t.

rolling_all <- function(flag, width) {
  flag <- as.integer(flag)
  m <- length(flag)
  out <- rep(FALSE, m)
  if (m < width) return(out)
  cs <- c(0L, cumsum(flag))
  sums <- cs[(width + 1L):(m + 1L)] - cs[1L:(m - width + 1L)]
  out[width:m] <- sums == width
  out
}

flags_1_2s <- function(z) abs(z) > 2
flags_1_3s <- function(z, k = 3) abs(z) > k

flags_2_2s <- function(z) {
  m <- length(z)
  out <- rep(FALSE, m)
  if (m < 2) return(out)
  out[2:m] <- (z[2:m] > 2 & z[1:(m - 1)] > 2) |
               (z[2:m] < -2 & z[1:(m - 1)] < -2)
  out
}

flags_4_1s <- function(z) {
  rolling_all(z > 1, 4) | rolling_all(z < -1, 4)
}

flags_10_xbar <- function(z) {
  rolling_all(z > 0, 10) | rolling_all(z < 0, 10)
}

flags_R_4s <- function(z) {
  m <- length(z)
  out <- rep(FALSE, m)
  if (m < 2) return(out)
  out[2:m] <- abs(z[2:m] - z[1:(m - 1)]) > 4
  out
}

# The 1_2s rule is a warning rule in Westgard's multirule procedure. For the
# rejection flag 'multi' we therefore use 1_3s, 2_2s, R_4s, 4_1s and 10_xbar.
westgard_flags <- function(z, rule = c("1_2s", "1_3s", "2_2s", "R_4s", "4_1s",
                                       "10_xbar", "multi"), k3 = 3) {
  rule <- match.arg(rule)
  switch(
    rule,
    `1_2s` = flags_1_2s(z),
    `1_3s` = flags_1_3s(z, k = k3),
    `2_2s` = flags_2_2s(z),
    `R_4s` = flags_R_4s(z),
    `4_1s` = flags_4_1s(z),
    `10_xbar` = flags_10_xbar(z),
    multi = flags_1_3s(z, k = k3) | flags_2_2s(z) | flags_R_4s(z) |
      flags_4_1s(z) | flags_10_xbar(z)
  )
}

all_rules <- function() c("1_2s", "1_3s", "2_2s", "R_4s", "4_1s", "10_xbar")

# Matrix of all rule flags, one column per rule. 'multi' is the rejection
# multirule and therefore excludes the 1_2s warning rule.
all_rule_flags <- function(z, k3 = 3) {
  f12 <- flags_1_2s(z)
  f13 <- flags_1_3s(z, k = k3)
  f22 <- flags_2_2s(z)
  fr4 <- flags_R_4s(z)
  f41 <- flags_4_1s(z)
  f10 <- flags_10_xbar(z)
  multi <- f13 | f22 | fr4 | f41 | f10
  cbind(`1_2s` = f12, `1_3s` = f13, `2_2s` = f22, `R_4s` = fr4,
        `4_1s` = f41, `10_xbar` = f10, multi = multi)
}
